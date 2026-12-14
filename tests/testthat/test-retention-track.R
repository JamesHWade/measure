retention_track_fixture <- function() {
  b <- c(0.2, 0.3, 0.4, 0.5)
  method_id <- paste0("M", seq_along(b))
  run_id <- paste0("R", seq_along(b))
  source_id <- paste0("S", seq_along(b))
  methods <- Map(
    function(id, fraction) {
      program <- measure_gradient_program(
        data.frame(time = c(0, 15), A = 1 - fraction, B = fraction),
        flow_rate = 0.5,
        temperature = 30,
        detector_delay = 0.125,
        column_id = "C18",
        instrument_id = "LC-1",
        method_id = id,
        method_revision = "method-v1"
      )
      measure_retention_method(program, "B", "water-ACN", 0.5, 0)
    },
    method_id,
    b
  )
  # Isocratic detector times, with one common projected reference position.
  location <- 0.125 + 0.5 * (1 + exp(4 - 8 * b))
  source_sha256 <- sprintf("%064x", seq_along(b))
  observations <- tibble::tibble(
    run_id = run_id,
    feature_id = paste0("F", seq_along(b)),
    location = location,
    predicted_location = 5,
    method_id = method_id,
    source_id = source_id,
    source_sha256 = source_sha256
  )
  correspondence <- measure_correspondence(
    observations,
    rt_sigma = 0.25,
    cross_method_policy = "require_evidence",
    assignment_revision = "corr-v1"
  )
  manifest <- tibble::tibble(
    run_id = rev(run_id),
    method_id = rev(method_id),
    method_revision = "method-v1",
    source_id = rev(source_id),
    time_unit = "min",
    source_sha256 = NA_character_
  )
  list(
    correspondence = correspondence,
    methods = methods,
    manifest = manifest,
    source_sha256 = rev(source_sha256)
  )
}

test_that("a generated correspondence track feeds retention fitting", {
  input <- retention_track_fixture()
  track_id <- input$correspondence$tracks$track_id[[1L]]
  observations <- measure_retention_track(
    input$correspondence,
    track_id,
    input$manifest
  )

  expect_identical(observations$run_id, input$manifest$run_id)
  expect_identical(observations$analyte_id, rep(track_id, 4L))
  expect_identical(observations$status, rep("observed", 4L))
  expect_identical(observations$feature_id, rev(paste0("F", 1:4)))
  expect_identical(observations$source_sha256, input$source_sha256)
  expect_identical(observations$correspondence_revision, rep("corr-v1", 4L))

  fit <- measure_retention_fit(observations, input$methods)
  expect_identical(fit$analyte_id, track_id)
  expect_equal(tidy(fit)$estimate, c(4, 8), tolerance = 1e-7)
})

test_that("an unambiguous track can admit two exact retention models", {
  # For a ramp of width w centered at m, the mean of exp(S * B) is
  # exp(S * m) * sinhc(S * w / 2). Choose m to give an exp(3) ratio
  # between slopes 8 and 2, then set the duration for the first crossing.
  width <- c(0, 0.2, 0.45, 0.6)
  sinhc <- function(x) ifelse(x == 0, 1, sinh(x) / x)
  mid <- 0.5 - log(sinhc(4 * width) / sinhc(width)) / 6
  duration <- exp(2 - 2 * mid) / sinhc(width)
  methods <- lapply(seq_along(width), function(i) {
    b <- mid[i] + c(-1, 1, 1) * width[i] / 2
    program <- measure_gradient_program(
      data.frame(time = c(0, duration[i], 10), A = 1 - b, B = b),
      flow_rate = 0.5,
      temperature = 25,
      column_id = "C18",
      instrument_id = "LC-1",
      method_id = LETTERS[i]
    )
    measure_retention_method(program, "B", "water-ACN", 1, 0)
  })
  runs <- data.frame(
    run_id = LETTERS[1:4],
    method_id = LETTERS[1:4],
    method_revision = "method-v1",
    source_id = "constructed",
    time_unit = "min"
  )
  peaks <- transform(
    runs,
    feature_id = "p",
    location = 1 + duration,
    predicted_location = 5
  )
  corr <- measure_correspondence(peaks)
  track <- measure_retention_track(corr, corr$tracks$track_id[[1]], runs)
  expect_identical(track$status, rep("observed", 4L))
  for (s in c(2, 8)) {
    times <- vapply(
      methods,
      function(method) {
        measure_retention_time(method, 1 + s / 2, s)$retention_time
      },
      numeric(1)
    )
    expect_equal(times, track$location, tolerance = 1e-12)
  }
  expect_error(measure_retention_fit(track, methods), "Multiple minima")
})

test_that("a revised manual unassignment remains withheld and auditable", {
  input <- retention_track_fixture()
  track_id <- input$correspondence$tracks$track_id[[1L]]
  revised <- measure_correspondence_revise(
    input$correspondence,
    action = "unassign",
    revision = "corr-v2",
    run_ids = "R4",
    feature_ids = "F4",
    reason = "Hold for review"
  )
  observations <- measure_retention_track(revised, track_id, input$manifest)
  withheld <- observations[observations$run_id == "R4", , drop = FALSE]

  expect_identical(withheld$status, "unresolved")
  expect_true(is.na(withheld$location))
  expect_true(is.na(withheld$feature_id))
  expect_identical(withheld$assignment_status, "unresolved_manual")
  expect_identical(withheld$assignment_revision, "corr-v2")
  expect_identical(observations$correspondence_revision, rep("corr-v2", 4L))
  expect_identical(observations$assignment_revision[-1], rep("corr-v1", 3L))
  fit <- measure_retention_fit(observations, input$methods)
  expect_identical(tidy(fit, "runs")$used, c(FALSE, TRUE, TRUE, TRUE))

  repeated <- measure_correspondence_revise(
    revised,
    "unassign",
    revision = "corr-v2b",
    run_ids = "R4",
    feature_ids = "F4"
  )
  held <- measure_retention_track(repeated, track_id, input$manifest)
  expect_identical(held$status[[1]], "unresolved")
  expect_identical(held$assignment_revision[[1]], "corr-v2b")

  restored <- measure_correspondence_revise(
    revised,
    "assign",
    revision = "corr-v3",
    track_id = track_id,
    run_ids = "R4",
    feature_ids = "F4"
  )
  updated <- measure_retention_track(restored, track_id, input$manifest)
  expect_identical(updated$status[[1]], "observed")
  expect_identical(updated$assignment_status[[1]], "curated_assigned")
  expect_identical(updated$assignment_revision[[1]], "corr-v3")
  expect_identical(updated$feature_id[[1]], "F4")
  expect_identical(tidy(fit, "runs")$status[[1]], "unresolved")

  stale <- revised
  stale$matrix$assignment_revision[
    stale$matrix$track_id == track_id & stale$matrix$run_id == "R4"
  ] <- "corr-v1"
  expect_snapshot(
    error = TRUE,
    measure_retention_track(stale, track_id, input$manifest)
  )
  stale <- revised
  stale$matrix$location[1] <- stale$matrix$location[1] + 1e-8
  expect_error(
    measure_retention_track(stale, track_id, input$manifest),
    "stale"
  )
})

test_that("manifest mismatches are rejected", {
  input <- retention_track_fixture()
  track_id <- input$correspondence$tracks$track_id[[1L]]
  bad_method <- input$manifest
  bad_method$method_id[[1L]] <- "wrong-method"
  expect_snapshot(
    error = TRUE,
    measure_retention_track(
      input$correspondence,
      track_id,
      bad_method
    )
  )

  bad_unit <- input$manifest
  bad_unit$time_unit[[1L]] <- "s"
  expect_snapshot(
    error = TRUE,
    measure_retention_track(
      input$correspondence,
      track_id,
      bad_unit
    )
  )
  bad <- input$manifest
  bad$source_sha256[1] <- strrep("0", 64)
  expect_error(
    measure_retention_track(input$correspondence, track_id, bad),
    "digest"
  )
  bad <- input$manifest
  bad$source_id[1] <- "another-run"
  expect_error(
    measure_retention_track(input$correspondence, track_id, bad),
    "source_id"
  )
  bad <- input$manifest[-1, ]
  expect_error(
    measure_retention_track(input$correspondence, track_id, bad),
    "match"
  )
  bad <- input$manifest
  bad$time_unit[1] <- NA_character_
  expect_error(
    measure_retention_track(input$correspondence, track_id, bad),
    "time_unit"
  )
})

test_that("a competing match stays distinct from an empty cell", {
  obs <- data.frame(
    run_id = c("A", "B", "B", "C"),
    feature_id = c("p", "q", "r", "s"),
    location = c(5, 4.98, 5.03, 10)
  )
  corr <- measure_correspondence(obs, rt_sigma = 0.5)
  track <- corr$assignments$track_id[corr$assignments$feature_id == "q"]
  manifest <- data.frame(
    run_id = c("A", "B", "C"),
    method_id = "M",
    method_revision = "v1",
    time_unit = "min",
    source_id = c("s1", "s2", "s3")
  )
  result <- measure_retention_track(corr, track, manifest)
  expect_identical(result$status, c("unresolved", "observed", "missing"))
  expect_identical(result$location, c(NA_real_, 4.98, NA_real_))
  expect_identical(result$feature_id, c(NA_character_, "q", NA_character_))
  expect_identical(result$detection_status[1], "unresolved_ambiguous")
})

test_that("conflicted assignments are withheld without changing correspondence", {
  input <- retention_track_fixture()
  track_id <- input$correspondence$tracks$track_id[[1L]]
  conflicted <- input$correspondence
  conflicted$assignments$conflict_flag[
    conflicted$assignments$run_id == "R1"
  ] <- "manual_conflict"
  observations <- measure_retention_track(
    conflicted,
    track_id,
    input$manifest
  )
  withheld <- observations[observations$run_id == "R1", , drop = FALSE]

  expect_identical(withheld$status, "unresolved")
  expect_true(is.na(withheld$location))
  expect_true(is.na(withheld$feature_id))
  expect_identical(withheld$conflict_flag, "manual_conflict")
  expect_identical(
    input$correspondence$assignments$conflict_flag,
    rep(NA_character_, 4L)
  )
})
