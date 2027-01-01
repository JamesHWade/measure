dad_batch <- function(amounts, ..., same = character()) {
  runs <- lapply(names(amounts), function(id) {
    i <- match(id, names(amounts))
    data <- dad_pair(
      first = amounts[[id]],
      second = 1,
      shift = 0.01 * (i %% 3),
      same = id %in% same,
      seed = i
    )
    list(data = data, times = dad_times(), wavelengths = dad_waves())
  })
  measure_dad_batch(
    stats::setNames(runs, names(amounts)),
    measure_dad_settings(
      windows = data.frame(window_id = "pair", start = 2, end = 4.5),
      deconvolve = list(shape = "gaussian", response_wavelength = 268)
    )
  )
}
dad_tracks <- function(observations) {
  measure_correspondence(observations, min_uv_cosine = 0.95, rt_max_diff = 0.1)
}

test_that("components go into correspondence without reshaping", {
  batch <- dad_batch(c(a = 0.5, b = 1, c = 2))
  observations <- measure_dad_observations(batch)
  expect_identical(nrow(observations), 6L)
  expect_identical(unique(observations$record_level), "deconvolved_component")
  expect_identical(
    observations$area,
    unlist(lapply(batch$runs, function(r) r$results$pair$components$area)) |>
      unname()
  )
  expect_identical(
    observations$array_sha256[1],
    batch$runs$a$signal$raw$sha256
  )
  tracks <- dad_tracks(observations)
  expect_identical(tracks$tracks$n_runs, c(3L, 3L))
})

test_that("areas can be read at another wavelength", {
  batch <- dad_batch(c(a = 1))
  at <- measure_dad_observations(batch, response_wavelength = 252)
  fit <- batch$runs$a$results$pair
  expect_identical(at$response_wavelength, c(252, 252))
  expect_equal(
    at$area,
    unname(fit$wavelength_areas[, fit$wavelengths == 252])
  )
  expect_error(
    measure_dad_observations(batch, response_wavelength = 800),
    "outside"
  )
})

test_that("unresolved components never pass as numbers", {
  batch <- dad_batch(c(a = 1, b = 1), same = "b")
  expect_warning(
    held <- measure_dad_observations(batch),
    class = "measure_dad_unresolved"
  )
  bad <- held$run_id == "b"
  expect_true(all(is.na(held$area[bad]), is.na(held$height[bad])))
  expect_false(anyNA(held$area[!bad]))
  expect_false(anyNA(held$location))
  expect_identical(held$status[bad], "ambiguous_count")
  expect_warning(
    left <- measure_dad_observations(batch, unresolved = "exclude"),
    class = "measure_dad_unresolved"
  )
  expect_identical(unique(left$run_id), "a")
  expect_error(
    measure_dad_observations(batch, unresolved = "error"),
    class = "measure_dad_unresolved"
  )
})

test_that("the MS scan at an apex travels with the observation", {
  fit <- measure_dad_deconvolve(
    dad_acquisition(dad_pair(), offsets = c(0, 0)),
    time_range = c(2, 4.5),
    shape = "gaussian"
  )
  x <- measure_dad_observations(fit)
  expect_identical(x$polarity, c("positive", NA))
  expect_identical(x$ms_spectrum[[1]]$mz, c(100, 102))
  expect_null(x$ms_spectrum[[2]])
  expect_identical(x$source_sha256, rep(strrep("b", 64), 2))
})

test_that("refinement shares one spectrum and starts a new revision", {
  batch <- dad_batch(c(a = 0.5, b = 1, c = 2))
  tracks <- dad_tracks(measure_dad_observations(batch))
  refined <- measure_dad_refine(batch, tracks, "r1")
  expect_identical(unique(refined$changes$outcome), "refined")
  fits <- lapply(refined$batch$runs, function(r) r$results$pair)
  expect_equal(fits$a$spectra, fits$b$spectra)
  expect_equal(
    refined$changes$area_after,
    refined$changes$area_before,
    tolerance = 0.03
  )
  expect_identical(refined$correspondence$method$assignment_revision, "r1")
  history <- refined$correspondence$history
  expect_identical(sum(history$revision == "r1"), 6L)
  expect_identical(
    refined$correspondence$assignments$area,
    refined$observations$area[match(
      paste(
        refined$correspondence$assignments$run_id,
        refined$correspondence$assignments$feature_id
      ),
      paste(refined$observations$run_id, refined$observations$feature_id)
    )]
  )
  # The earlier version is untouched and its name cannot be reused.
  expect_false("r1" %in% tracks$history$revision)
  expect_error(
    measure_dad_refine(refined$batch, refined$correspondence, "r1"),
    "already been used"
  )
})

test_that("a refined result stays refined when its counts are inspected", {
  batch <- dad_batch(c(a = 1, b = 0.3, c = 2))
  tracks <- dad_tracks(measure_dad_observations(batch))
  refined <- measure_dad_refine(batch, tracks, "r1")
  expect_identical(unique(refined$changes$outcome), "refined")
  x <- refined$batch$runs$b$results$pair
  again <- measure_dad_candidate(x, 2)
  expect_identical(again$components, x$components)
  expect_identical(again$spectra, x$spectra)
  expect_in("common_spectra", again$conditions$condition)
  expect_equal(
    x$candidates$sse[x$candidates$shown],
    sum(x$residuals^2)
  )
  # The other count was never refitted.
  other <- measure_dad_candidate(x, 1)
  expect_false("common_spectra" %in% other$conditions$condition)
})

test_that("refinement keeps profiles without a shape that way", {
  batch <- dad_batch(c(a = 1, b = 0.3, c = 2))
  tracks <- dad_tracks(measure_dad_observations(batch))
  x <- batch$runs$b$results$pair
  common <- measure_dad_refine(batch, tracks, "r1")$batch$runs$b$results$pair
  x$settings$profile_refinement <- "nonnegative"
  for (engine in c("native", "mocca2")) {
    # No Python is needed for this step.
    x$settings$engine <- engine
    x$settings$max_noise_ratio <- 2
    refit <- .dad_refit(x, common$spectra, "r1")
    expect_null(refit$components$params[[1]])
    expect_identical(unique(refit$components$model_shape), "none")
    expect_equal(
      unname(refit$profiles),
      t(.nnls_matrix(t(unname(common$spectra)), t(x$signal$matrix)))
    )
  }
})

test_that("refinement keeps the wavelength of the observations", {
  batch <- dad_batch(c(s1 = 0.5, s2 = 1, s3 = 2, s4 = 3, u = 1.5))
  observations <- measure_dad_observations(
    batch,
    response_wavelength = 252,
    method_id = "method-1"
  )
  tracks <- dad_tracks(observations)
  # Without the wavelength, two kinds of area would end up in one track.
  expect_error(measure_dad_refine(batch, tracks, "r1"), "do not match")
  # One spectrum contradicts its track, so that window keeps its first areas.
  x <- batch$runs$s2$results$pair
  x$spectra[1, ] <- rev(x$spectra[1, ])
  batch$runs$s2$results$pair <- x
  observations <- measure_dad_observations(batch, response_wavelength = 252)
  hit <- match(
    paste(tracks$assignments$run_id, tracks$assignments$feature_id),
    paste(observations$run_id, observations$feature_id)
  )
  tracks$assignments$area <- observations$area[hit]
  refined <- measure_dad_refine(
    batch,
    tracks,
    "r1",
    response_wavelength = 252
  )
  expect_setequal(
    refined$changes$outcome,
    c(
      "refined",
      "removed from its track",
      "kept: a spectrum contradicts its track"
    )
  )
  after <- refined$observations
  expect_identical(unique(after$response_wavelength), 252)
  expect_identical(unique(after$method_id), "method-1")
  key <- function(x) paste(x$run_id, x$feature_id)
  held <- refined$correspondence$assignments
  expect_equal(held$area, after$area[match(key(held), key(after))])
  expect_equal(
    refined$changes$area_after,
    after$area[match(key(refined$changes), key(after))]
  )
  ids <- held$track_id[held$run_id == "s1"]
  quantified <- measure_dad_quantify(
    refined$correspondence,
    after,
    ids[which.min(held$location[held$run_id == "s1"])],
    data.frame(
      run_id = c("s1", "s3", "s4", "u"),
      sample_type = c(rep("standard", 3), "unknown"),
      nominal_conc = c(0.5, 2, 3, NA)
    )
  )
  expect_equal(quantified$results$reported_conc[4], 1.5, tolerance = 0.03)
})

test_that("refinement keeps one maximum per MCR-ALS profile", {
  D <- dad_pair()
  one_maximum <- function(y) {
    top <- which.max(y)
    all(diff(y[seq_len(top)]) >= 0) && all(diff(y[top:length(y)]) <= 0)
  }
  fit <- .dad_fit_mcr_als(D, dad_times(), 2)
  refit <- function(unimodality) {
    .dad_refit_native(
      D,
      dad_times(),
      fit$S,
      NA_character_,
      fit$C,
      200,
      1e-8,
      unimodality = unimodality
    )
  }
  free <- refit(FALSE)
  kept <- refit(TRUE)
  expect_false(all(apply(free$C, 2, one_maximum)))
  expect_true(all(apply(kept$C, 2, one_maximum)))
  expect_true(kept$converged)
  expect_true(all(kept$C >= 0))
  error <- function(C) sum((D - C %*% fit$S)^2)
  expect_gte(error(kept$C), error(free$C))
  expect_lte(error(kept$C), error(apply(free$C, 2, .unimodal_pava)))

  # The setting of the first fit decides.
  batch <- measure_dad_batch(
    list(
      a = list(data = D, times = dad_times(), wavelengths = dad_waves()),
      b = list(
        data = dad_pair(first = 2, seed = 2),
        times = dad_times(),
        wavelengths = dad_waves()
      )
    ),
    measure_dad_settings(
      windows = data.frame(start = 2, end = 4.5),
      deconvolve = list(method = "mcr_als", n_components = 2)
    )
  )
  x <- batch$runs$a$results[[1]]
  x$settings$max_noise_ratio <- Inf
  for (unimodality in c(TRUE, FALSE)) {
    x$settings$unimodality <- unimodality
    new <- .dad_refit(x, x$spectra, "r1")
    expect_identical(all(apply(new$profiles, 2, one_maximum)), unimodality)
  }
})

test_that("a run without peaks does not stop a refinement", {
  batch <- dad_batch(c(a = 1, b = 0.3))
  empty <- batch$runs$a
  empty$results <- list()
  empty$summary$window_id <- NA_character_
  empty$summary$status <- "no_peaks"
  empty$summary$run_id <- "empty"
  batch$runs$empty <- empty
  batch$summary <- dplyr::bind_rows(batch$summary, empty$summary)
  tracks <- dad_tracks(measure_dad_observations(batch))
  refined <- measure_dad_refine(batch, tracks, "r1")
  expect_identical(unique(refined$changes$outcome), "refined")
  expect_identical(refined$batch$runs$empty, empty)
  expect_identical(refined$batch$summary$status[3], "no_peaks")
})

test_that("an MS spectrum needs declared clock offsets", {
  observe <- function(offsets) {
    data <- dad_acquisition(dad_pair(), offsets = offsets)
    fit <- measure_dad_deconvolve(
      data,
      time_range = c(2, 4.5),
      shape = "gaussian"
    )
    fit$signal$source$run_id <- "run"
    measure_dad_observations(fit)
  }
  known <- observe(c(0, 0))
  expect_false(is.null(known$ms_spectrum[[1]]))
  expect_identical(known$polarity[1], "positive")
  unknown <- observe(NULL)
  expect_true(all(vapply(unknown$ms_spectrum, is.null, TRUE)))
  expect_true(all(is.na(unknown$polarity)))
})

test_that("refinement does not resolve an unresolved window", {
  batch <- dad_batch(c(a = 1, b = 2, c = 1), same = "c")
  observations <- suppressWarnings(
    measure_dad_observations(batch),
    classes = "measure_dad_unresolved"
  )
  refined <- measure_dad_refine(batch, dad_tracks(observations), "r1")
  expect_identical(refined$batch$runs$c, batch$runs$c)
  expect_false("c" %in% refined$changes$run_id)
  expect_true(anyNA(refined$observations$area))
})

test_that("external and internal standards recover known amounts", {
  amounts <- c(s1 = 0.5, s2 = 1, s3 = 2, u = 1.5)
  batch <- dad_batch(amounts)
  observations <- measure_dad_observations(batch)
  tracks <- dad_tracks(observations)
  manifest <- data.frame(
    run_id = names(amounts),
    sample_type = c(rep("standard", 3), "unknown"),
    nominal_conc = c(0.5, 1, 2, NA)
  )
  ids <- tracks$tracks$track_id[order(tracks$tracks$mean_location)]
  external <- measure_dad_quantify(
    tracks,
    observations,
    ids[1],
    manifest,
    conc_unit = "mg/L"
  )
  expect_equal(external$results$reported_conc[4], 1.5, tolerance = 0.02)
  expect_identical(external$results$outcome[4], "ok")
  # Response and concentration are in separate tables.
  expect_false("estimated_conc" %in% names(external$responses))
  expect_false("response" %in% names(external$results))

  internal <- measure_dad_quantify(
    tracks,
    observations,
    ids[1],
    manifest,
    internal_standard = ids[2]
  )
  expect_equal(internal$results$reported_conc[4], 1.5, tolerance = 0.02)
  expect_equal(
    internal$responses$calibration_response,
    internal$responses$response / internal$responses$internal_response
  )
})

test_that("a manifest may select some runs, in any order", {
  amounts <- c(s1 = 0.5, qc = 1.2, s2 = 1, s3 = 2, u = 1.5)
  observations <- measure_dad_observations(dad_batch(amounts))
  tracks <- dad_tracks(observations)
  ids <- tracks$tracks$track_id[order(tracks$tracks$mean_location)]
  manifest <- data.frame(
    run_id = names(amounts),
    sample_type = c("standard", "qc", "standard", "standard", "unknown"),
    nominal_conc = c(0.5, NA, 1, 2, NA)
  )
  quantify <- function(rows) {
    measure_dad_quantify(
      tracks,
      observations,
      ids[1],
      manifest[rows, ],
      internal_standard = ids[2]
    )
  }
  whole <- quantify(1:5)
  some <- quantify(c(5, 4, 1, 3))
  expect_identical(some$results$run_id, c("u", "s3", "s1", "s2"))
  expect_equal(some$results$reported_conc[1], 1.5, tolerance = 0.02)
  expect_equal(
    some$results$estimated_conc,
    whole$results$estimated_conc[c(5, 4, 1, 3)]
  )
  expect_identical(
    some$responses$feature_id,
    whole$responses$feature_id[c(5, 4, 1, 3)]
  )
})

test_that("a removed outlier no longer sets the reporting range", {
  amounts <- c(s1 = 0.5, s2 = 1, s3 = 2, s4 = 3, s5 = 4, u = 3.5)
  observations <- measure_dad_observations(dad_batch(amounts))
  tracks <- dad_tracks(observations)
  ids <- tracks$tracks$track_id[order(tracks$tracks$mean_location)]
  # The top standard is labeled with the wrong concentration.
  manifest <- data.frame(
    run_id = names(amounts),
    sample_type = c(rep("standard", 5), "unknown"),
    nominal_conc = c(0.5, 1, 2, 3, 20, NA)
  )
  quantify <- function(rows) {
    measure_dad_quantify(
      tracks,
      observations,
      ids[1],
      manifest[rows, ],
      outlier_method = "cook",
      outlier_threshold = 4,
      outlier_action = "remove"
    )
  }
  x <- quantify(1:6)
  expect_identical(nrow(x$calibration$data), 4L)
  expect_identical(unique(x$results$uloq), 3)
  expect_identical(x$results$outcome[5:6], rep("above_uloq", 2))
  expect_true(is.na(x$results$reported_conc[6]))
  expect_equal(x$results$estimated_conc[6], 3.5, tolerance = 0.02)
})

test_that("responses at another wavelength do not need the first one", {
  fit <- dad_batch(c(a = 1))$runs$a$results[[1]]
  at <- fit$wavelengths[which.max(fit$spectra[1, ])]
  fit$spectra[1, 1] <- 0
  direct <- measure_dad_observations(fit, response_wavelength = at)
  # The same component, reported where it does not absorb.
  fit$components$response_wavelength <- fit$wavelengths[1]
  fit$components[c("area", "height", "area_low", "area_high")] <- 0
  moved <- measure_dad_observations(fit, response_wavelength = at)
  columns <- c("area", "height", "area_low", "area_high")
  expect_equal(moved[columns], direct[columns])
  expect_true(all(moved$area > 0))
  expect_equal(moved$area[1], max(fit$wavelength_areas[1, ]))
})

test_that("an unresolved unknown or standard gives a reason, not a number", {
  amounts <- c(s1 = 0.5, s2 = 1, s3 = 2, s4 = 3, u = 1.5)
  batch <- dad_batch(amounts, same = c("s2", "u"))
  observations <- suppressWarnings(
    measure_dad_observations(batch),
    classes = "measure_dad_unresolved"
  )
  tracks <- dad_tracks(observations)
  track <- tracks$tracks$track_id[which.max(tracks$tracks$n_runs)]
  manifest <- data.frame(
    run_id = names(amounts),
    sample_type = c(rep("standard", 4), "unknown"),
    nominal_conc = c(0.5, 1, 2, 3, NA)
  )
  expect_warning(
    x <- measure_dad_quantify(tracks, observations, track, manifest),
    class = "measure_dad_standard_excluded"
  )
  expect_true(is.na(x$results$reported_conc[5]))
  expect_true(is.na(x$results$estimated_conc[5]))
  expect_false(x$results$outcome[5] == "ok")
  manifest$nominal_conc[4] <- 2
  expect_error(
    suppressWarnings(
      measure_dad_quantify(tracks, observations, track, manifest)
    ),
    class = "measure_dad_too_few_standards"
  )
})
