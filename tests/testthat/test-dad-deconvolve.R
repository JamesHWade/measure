test_that("an overlapping pair with different spectra is resolved", {
  for (method in c("parametric", "mcr_als")) {
    signal <- dad_prepare(dad_pair())
    x <- if (method == "parametric") {
      dad_fit(signal)
    } else {
      measure_dad_deconvolve(signal, method = method, time_range = c(2, 4.5))
    }
    expect_identical(x$status, "resolved")
    expect_true(x$usable)
    expect_identical(x$supported_counts, 2L)
    truth <- c(sum(dad_band(250)), 0.6 * sum(dad_band(290))) *
      0.1 *
      sqrt(2 * pi)
    expect_equal(unname(x$components$total_area), truth, tolerance = 0.03)
    expect_equal(x$components$apex_time, c(3, 3.3), tolerance = 0.01)
    cosine <- function(s, truth) sum(s * truth) / sqrt(sum(truth^2))
    expect_gt(cosine(x$spectra[1, ], dad_band(250)), 0.999)
    expect_gt(cosine(x$spectra[2, ], dad_band(290)), 0.999)
    expect_equal(x$reconstruction + x$residuals, x$signal$matrix)
  }
})

test_that("a hidden shoulder from another peak model is recovered", {
  times <- seq(2, 10, by = 0.05)
  waves <- seq(210, 350, by = 5)
  bemg <- bemg_peak_model()
  p1 <- peak_model_value(
    bemg,
    times,
    list(
      height = 1.8,
      center = 5,
      width = 0.28,
      tau_left = 0.05,
      tau_right = 0.35
    )
  )
  p2 <- peak_model_value(
    bemg,
    times,
    list(
      height = 1,
      center = 5.65,
      width = 0.3,
      tau_left = 0.05,
      tau_right = 0.3
    )
  )
  s1 <- exp(-0.5 * ((waves - 245) / 16)^2)
  s2 <- exp(-0.5 * ((waves - 295) / 18)^2)
  noise <- withr::with_seed(
    99,
    matrix(
      stats::rnorm(length(times) * length(waves), sd = 0.0005),
      length(times)
    )
  )
  x <- measure_dad_deconvolve(
    outer(p1, s1) + outer(p2, s2) + noise,
    times = times,
    wavelengths = waves,
    shape = "bemg"
  )
  truth <- c(sum(p1) * sum(s1), sum(p2) * sum(s2)) * 0.05
  expect_identical(x$status, "resolved")
  expect_equal(unname(x$components$total_area), truth, tolerance = 0.03)
  again <- peak_model_value(bemg, x$times, x$components$params[[1]])
  expect_equal(again, unname(x$profiles[, 1]), tolerance = 1e-6)
})

test_that("identical spectra are ambiguous, with every count on record", {
  x <- dad_fit(dad_pair(same = TRUE))
  expect_identical(x$status, "ambiguous_count")
  expect_false(x$usable)
  expect_identical(x$supported_counts, 1:2)
  expect_identical(x$n_components, 1L)
  expect_true(all(x$candidates$supported[1:2]))
  expect_lt(x$candidates$sse[2], 0.1 * x$candidates$sse[1])
  expect_gt(x$candidates$max_spectral_cosine[2], 0.999)
  expect_in("count_not_settled", x$conditions$condition)
  # High explained variance does not make it usable.
  expect_gt(x$candidates$r_squared[1], 0.9)

  two <- measure_dad_candidate(x, 2)
  expect_identical(two$n_components, 2L)
  expect_identical(two$status, "ambiguous_count")
  expect_false(two$usable)
  expect_false(any(two$components$usable))
  expect_error(measure_dad_candidate(x, 9), "must be one of the fitted counts")
})

test_that("a requested count does not settle identical spectra", {
  x <- dad_fit(dad_pair(same = TRUE), n_components = 2)
  expect_identical(x$status, "unidentifiable")
  expect_in("collinear_spectra", x$conditions$condition)
  expect_false(x$usable)
  one <- dad_fit(dad_pair(), n_components = 1)
  expect_false(one$usable)
})

test_that("identical spectra are fine when the peaks are apart", {
  x <- dad_fit(
    dad_pair(same = TRUE, gap = 1.2),
    time_range = c(2, 5)
  )
  expect_identical(x$status, "resolved")
  expect_identical(x$n_components, 2L)
})

test_that("a method without a peak shape does not hide a second maximum", {
  x <- measure_dad_deconvolve(
    dad_prepare(dad_pair(same = TRUE, gap = 0.4)),
    method = "mcr_als",
    time_range = c(2, 4.5),
    unimodality = FALSE
  )
  expect_false(x$usable)
  expect_in("more_than_one_maximum", x$conditions$condition)
})

test_that("one component is called single, never pure", {
  one <- outer(dad_gauss(3), dad_band(250)) + dad_noise()
  x <- dad_fit(one)
  expect_identical(x$status, "single_component")
  expect_true(x$usable)
  text <- paste(capture.output(print(x)), collapse = "\n")
  expect_match(text, "not identified compounds")
  expect_no_match(text, "\\bis pure\\b|\\bpure compound\\b")
  expect_match(x$caveat, "do not prove")
})

test_that("a fit that stops early is reported as not converged", {
  x <- dad_fit(dad_pair(), shape = "bemg", n_components = 2, max_iter = 2)
  expect_identical(x$status, "not_converged")
  expect_false(x$candidates$converged[1])
  expect_identical(x$settings$max_iter, 2L)
  als <- measure_dad_deconvolve(
    dad_prepare(dad_pair()),
    method = "mcr_als",
    n_components = 2,
    max_iter = 1,
    time_range = c(2, 4.5)
  )
  expect_false(als$usable)
  expect_false(als$candidates$converged[1])
})

test_that("an error in the optimizer is a failed result with its message", {
  local_mocked_bindings(
    .dad_fit_parametric = function(...) stop("optimizer broke")
  )
  x <- dad_fit(dad_pair())
  expect_identical(x$status, "failed")
  expect_identical(x$n_components, 0L)
  expect_match(x$candidates$message[1], "optimizer broke")
  expect_output(print(x), "FAILED")
  expect_identical(nrow(x$components), 0L)
  expect_s3_class(ggplot2::autoplot(x), "ggplot")
})

test_that("an error at a later count keeps the earlier fit and the message", {
  fit <- .dad_fit_parametric
  local_mocked_bindings(
    .dad_fit_parametric = function(D, times, k, ...) {
      if (k > 1) {
        stop("optimizer broke")
      }
      fit(D, times, k, ...)
    }
  )
  x <- dad_fit(dad_pair())
  expect_identical(x$n_components, 1L)
  expect_false(x$usable)
  expect_match(x$candidates$message[2], "optimizer broke")
})

test_that("an impossible number of components is a failed result", {
  x <- measure_dad_deconvolve(
    dad_prepare(dad_pair(), bands = list(a = c(240, 260), b = c(280, 300))),
    n_components = 3,
    shape = "gaussian",
    time_range = c(2, 4.5)
  )
  expect_identical(x$status, "failed")
  expect_in("too_many_components", x$conditions$condition)
  empty <- measure_dad_deconvolve(matrix(0, 20, 5), shape = "gaussian")
  expect_false(empty$usable)
})

test_that("saturation limits a result, and unchecked is not the same as none", {
  clipped <- pmin(dad_pair(), 0.7)
  x <- dad_fit(dad_prepare(clipped, saturation_limit = 0.7))
  expect_identical(x$status, "saturation_limited")
  expect_in("saturated", x$conditions$condition)

  # Nobody declared a limit, but the flat top shows.
  x <- dad_fit(clipped)
  expect_identical(x$status, "saturation_limited")
  expect_in("possible_saturation", x$conditions$condition)

  note <- "saturation_not_assessed"
  expect_in(note, dad_fit(dad_pair())$conditions$condition)
  checked <- dad_fit(dad_prepare(dad_pair(), saturation_limit = Inf))
  expect_false(note %in% checked$conditions$condition)
  expect_true(checked$usable)
})

test_that("too little signal, too few scans and a cut peak are refused", {
  x <- dad_fit(dad_pair(0.005, 0.003, sd = 2e-3))
  expect_identical(x$status, "insufficient_support")
  expect_in("low_signal", x$conditions$condition)

  coarse <- dad_prepare(dad_pair(), time_grid = 0.2)
  x <- dad_fit(coarse)
  expect_identical(x$status, "insufficient_support")

  x <- dad_fit(dad_pair(), time_range = c(2.5, 3.2))
  expect_false(x$usable)
  expect_in("peak_cut_off", x$conditions$condition)
})

test_that("a barely separated pair reports how far its areas can move", {
  x <- dad_fit(dad_pair(second = 1, gap = 0.05, sd = 5e-3), shape = "bemg")
  expect_false(x$usable)
  parts <- x$components
  expect_true(all(parts$area_low <= parts$area & parts$area <= parts$area_high))
})

test_that("the area range is that of the reported wavelength", {
  x <- dad_fit(dad_pair(gap = 0.15), shape = "gaussian", n_components = 2)
  C <- unname(x$profiles)
  S <- unname(x$spectra)
  # The first component does not absorb at the last channel.
  S[1, ncol(S)] <- 0
  weights <- .trapezoid_weights(x$times)
  noise <- x$purity$noise_sd
  at <- ncol(S)
  range <- .dad_area_range(
    C,
    S,
    drop(crossprod(weights, C)),
    .dad_response_at(S, c(at, at)),
    noise
  )
  # Carry out every move and integrate the result. The fit stays the same.
  moves <- .dad_split_moves(C, S, noise, 0)
  areas <- lapply(seq_len(nrow(moves)), function(m) {
    i <- moves$from[m]
    j <- moves$to[m]
    lapply(c(moves$up[m], -moves$down[m]), function(a) {
      S_new <- S
      C_new <- C
      S_new[i, ] <- S[i, ] + a * S[j, ]
      C_new[, j] <- C[, j] - a * C[, i]
      expect_equal(C_new %*% S_new, C %*% S)
      drop(crossprod(weights, C_new)) * S_new[, at]
    })
  })
  areas <- do.call(cbind, unlist(areas, recursive = FALSE))
  own <- drop(crossprod(weights, C)) * S[, at]
  expect_equal(range$high, pmax(own, apply(areas, 1, max)))
  expect_equal(range$low, pmax(0, pmin(own, apply(areas, 1, min))))
  expect_identical(own[1], 0)
  expect_gt(range$high[1], 0)
})

test_that("the standard error is that of the reported wavelength", {
  fits <- lapply(1:60, function(seed) {
    dad_fit(
      dad_pair(gap = 0.25, sd = 0.01, seed = seed),
      shape = "gaussian",
      n_components = 2,
      response_wavelength = 264
    )$components
  })
  area <- vapply(fits, `[[`, numeric(2), "area")
  se <- vapply(fits, `[[`, numeric(2), "area_se")
  ratio <- apply(area, 1, stats::sd) / rowMeans(se)
  expect_true(all(ratio > 0.7 & ratio < 1.4))
})

test_that("every setting and the engine are in the result", {
  x <- dad_fit(dad_pair(), response_wavelength = 270)
  expect_setequal(
    names(x$settings),
    setdiff(names(formals(measure_dad_deconvolve)), c("data", "..."))
  )
  expect_identical(x$engine$name, "native")
  expect_identical(
    x$engine$version,
    as.character(utils::packageVersion("measure"))
  )
  expect_identical(x$components$response_wavelength, c(268, 268))
})

test_that("components lead back to the raw scans", {
  x <- dad_fit(dad_pair())
  raw <- x$signal$raw
  parts <- x$components
  expect_equal(raw$times[parts$raw_apex_row], parts$apex_time, tolerance = 0.01)
  expect_true(all(parts$raw_first_row < parts$raw_apex_row))
  expect_true(all(parts$raw_last_row > parts$raw_apex_row))
  expect_equal(
    raw$matrix[x$signal$time_index, unlist(x$signal$wavelength_index)],
    x$signal$matrix
  )
})

test_that("descriptors match a Gaussian, and each has a definition and unit", {
  x <- dad_fit(
    outer(dad_gauss(3), dad_band(250)) + dad_noise(1e-5),
    response_wavelength = 248
  )
  at <- dad_band(250)[dad_waves() == 248]
  parts <- x$components
  expect_equal(parts$height, at, tolerance = 1e-3)
  expect_equal(parts$area, at * 0.1 * sqrt(2 * pi), tolerance = 1e-3)
  expect_equal(parts$fwhm, 0.1 * 2 * sqrt(2 * log(2)), tolerance = 5e-3)
  expect_equal(parts$asymmetry, 1, tolerance = 0.02)
  described <- tidy(x, "descriptors")
  expect_setequal(names(parts), described$descriptor)
  expect_false(anyNA(described$definition))
  expect_identical(
    described$unit[described$descriptor == "area"],
    "mAU*min"
  )
})

test_that("tidy gives components, profiles and spectra in long form", {
  x <- dad_fit(dad_pair())
  expect_identical(nrow(tidy(x, "components")), 2L)
  expect_identical(nrow(tidy(x, "profiles")), 2L * length(x$times))
  expect_identical(nrow(tidy(x, "spectra")), 2L * length(x$wavelengths))
  expect_identical(tidy(x, "candidates"), x$candidates)
})

test_that("MS scans are matched only when the clocks can be compared", {
  data <- dad_pair()
  x <- measure_dad_deconvolve(
    dad_acquisition(data, offsets = c(0, 0)),
    time_range = c(2, 4.5),
    shape = "gaussian"
  )
  expect_identical(x$ms_evidence$scan_id, c("scan-2", "scan-3"))
  expect_identical(x$ms_evidence$within_peak, c(TRUE, FALSE))
  expect_true(all(x$ms_evidence$offset_known))

  # The MS detector sees each peak 0.1 min later.
  late <- measure_dad_deconvolve(
    dad_acquisition(data, offsets = c(0.1, 0)),
    time_range = c(2, 4.5),
    shape = "gaussian"
  )
  expect_identical(late$ms_evidence$scan_id[1], "scan-3")
  unknown <- measure_dad_deconvolve(
    dad_acquisition(data),
    time_range = c(2, 4.5),
    shape = "gaussian"
  )
  expect_false(any(unknown$ms_evidence$offset_known))
  expect_null(dad_fit(data)$ms_evidence)
})

test_that("combinations an engine does not support are refused", {
  signal <- dad_prepare(dad_pair())
  fit <- function(...) measure_dad_deconvolve(signal, ...)
  expect_error(fit(engine = "mocca2", method = "mcr_als"), "no .*mcr_als")
  expect_error(fit(engine = "mocca2", shape = "emg"), "no .*emg.* peak shape")
  expect_error(fit(engine = "mocca2", shape = "gaussian"), "Choose one of")
  expect_error(fit(method = "mcr_als", shape = "bemg"), "only applies")
  expect_error(
    fit(method = "mcr_als", profile_refinement = "nonnegative"),
    "does not apply"
  )
  expect_error(fit(n_components = 1.5), "whole number")
  expect_error(fit(run_id = "a"), "already prepared")
})

test_that("the engine table lists what can be asked for", {
  engines <- measure_dad_engines()
  expect_setequal(engines$engine, c("native", "mocca2"))
  expect_true(all(engines$available[engines$engine == "native"]))
  expect_true(all(is.na(engines$available[engines$engine == "mocca2"])))
  expect_setequal(
    engines$shape[engines$engine == "mocca2"],
    c("bemg", "fraser_suzuki", "bigaussian", "bigaussian_tailing")
  )
})

test_that("a missing backend stops with its own condition", {
  local_mocked_bindings(.mocca2_available = function() FALSE)
  old <- .measure_py$mocca2
  withr::defer({
    .measure_py$mocca2 <- old
  })
  .measure_py$mocca2 <- NULL
  expect_error(
    measure_dad_deconvolve(
      dad_prepare(dad_pair()),
      engine = "mocca2",
      time_range = c(2, 4.5)
    ),
    class = "measure_dad_engine_unavailable"
  )
  expect_error(
    measure_dad_batch(
      list(a = dad_pair()),
      measure_dad_settings(deconvolve = list(engine = "mocca2"))
    ),
    class = "measure_dad_engine_unavailable"
  )
})

test_that("printing puts the status first and marks unusable numbers", {
  hide_version <- function(x) sub("native [0-9.]+", "native <version>", x)
  expect_snapshot(dad_fit(dad_pair()), transform = hide_version)
  expect_snapshot(dad_fit(dad_pair(same = TRUE)), transform = hide_version)
})

test_that("a zero-valued peak in the least-squares step is handled", {
  C <- cbind(c(1e-6, 0, 0), c(0, 0, 1e-6))
  expect_equal(.nnls_vec(C, c(1e-6, 0, 0)), c(1, 0), tolerance = 1e-10)
})

test_that("an optimizer stuck at one count does not hide a second peak", {
  # Seen with MOCCA2: the fit with two components stayed where one component
  # was, and the search ended with a usable single component.
  fit <- .dad_fit_parametric
  local_mocked_bindings(
    .dad_fit_parametric = function(D, times, k, ...) {
      out <- fit(D, times, min(k, if (k == 2) 1 else 2), ...)
      empty <- k - out$k
      out$C <- cbind(out$C, matrix(0, nrow(out$C), empty))
      out$S <- rbind(out$S, matrix(0, empty, ncol(out$S)))
      out$params <- c(out$params, rep(out$params[1], empty))
      out$k <- as.integer(k)
      out
    }
  )
  x <- dad_fit(dad_pair(same = TRUE), max_components = 2)
  expect_false(x$usable)
  expect_in("signal_left_over", x$conditions$condition)
  expect_identical(x$supported_counts, 1:2)
})

test_that("a peak shape that misses the data is noted", {
  tail <- stats::dexp(dad_times(), 4)
  skewed <- stats::convolve(dad_gauss(3), rev(tail), type = "open")
  skewed <- skewed[seq_along(dad_times())]
  data <- outer(skewed / max(skewed), dad_band(250)) + dad_noise()
  x <- dad_fit(data, n_components = 1, time_range = c(2, 5.5))
  expect_gt(x$noise_ratio, 1.5)
  expect_true(any(
    c("signal_left_over", "shape_misses_data") %in% x$conditions$condition
  ))
})
