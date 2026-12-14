.panel_method <- function(id, fraction, end = 15) {
  program <- measure_gradient_program(
    data.frame(time = c(0, end), A = 1 - fraction, B = fraction),
    flow_rate = 0.5,
    temperature = 30,
    detector_delay = 0.125,
    column_id = "C18",
    instrument_id = "LC-1",
    method_id = id
  )
  measure_retention_method(program, "B", "water-ACN", 0.5, 0.25)
}

.panel_width_fit <- function(
  analyte,
  ln_k0 = 4,
  width_revision = paste0("width-", analyte)
) {
  fractions <- c(0.2, 0.3, 0.4, 0.5)
  methods <- Map(
    .panel_method,
    LETTERS[seq_along(fractions)],
    fractions
  )
  adjusted <- 0.5 * exp(ln_k0 - 8 * fractions)
  observations <- tibble::tibble(
    run_id = paste0(analyte, "-run-", seq_along(fractions)),
    method_id = LETTERS[seq_along(fractions)],
    method_revision = "method-v1",
    analyte_id = analyte,
    source_id = paste0(analyte, "-source"),
    assignment_revision = "review-1",
    feature_id = paste0(analyte, "-peak-", seq_along(fractions)),
    status = "observed",
    location = 0.625 + adjusted,
    time_unit = "min",
    fwhm_min = sqrt(8 * log(2)) * (0.5 + adjusted) / 100
  )
  retention <- measure_retention_fit(observations, methods)
  measure_retention_width_fit(retention, width_revision = width_revision)
}

.panel_fits <- function() {
  list(
    A = .panel_width_fit("A", ln_k0 = 4),
    B = .panel_width_fit("B", ln_k0 = 4.2)
  )
}

test_that("predicted panel pairs use fit IDs, minutes, and Gaussian FWHM", {
  fits <- .panel_fits()
  method <- .panel_method("held-out", 0.35)
  result <- measure_predict_separation(
    fits = list(wrong_name_1 = fits$B, wrong_name_2 = fits$A),
    method = method,
    expected_analytes = c("A", "B")
  )

  retention_prediction <- stats::predict(fits$A$retention, method)
  width_prediction <- stats::predict(fits$A, method)
  expect_identical(
    result$peaks[result$peaks$analyte_id == "A", names(retention_prediction)],
    retention_prediction
  )
  expect_equal(
    result$peaks[result$peaks$analyte_id == "A", names(width_prediction)],
    width_prediction
  )
  expect_identical(result$peaks$analyte_id, c("A", "B"))
  expect_identical(result$peaks$time_unit, c("min", "min"))
  expect_identical(result$peaks$evidence, c("predicted", "predicted"))
  expect_identical(result$summary$evidence, "predicted")
  expect_identical(result$pairs$evidence, "predicted")

  expect_identical(result$summary$method_id, "held-out")
  expect_identical(result$summary$n_expected, 2L)
  expect_identical(result$summary$n_eluted, 2L)
  expect_identical(result$summary$complete, TRUE)
  expect_true(result$summary$meets_threshold)
  expect_identical(result$summary$n_extrapolated, 0L)
  expect_identical(result$pairs$analyte_1, "A")
  expect_identical(result$pairs$analyte_2, "B")
  expect_identical(result$pairs$width_convention, "fwhm")

  baseline_sum <- 2 / sqrt(2 * log(2)) * sum(result$peaks$fwhm_min)
  expected_resolution <- 2 * diff(result$peaks$retention_time) / baseline_sum
  expect_equal(result$pairs$resolution, expected_resolution)
  expect_equal(result$summary$critical_resolution, expected_resolution)
  expect_identical(result$method, method)
})

test_that("applicability is the union of retention and width extrapolation", {
  fits <- .panel_fits()
  result <- measure_predict_separation(
    fits,
    .panel_method("outside", 0.6),
    expected_analytes = c("A", "B")
  )

  expect_true(all(result$peaks$extrapolated))
  expect_true(all(result$peaks$width_extrapolated))
  expect_identical(result$summary$n_extrapolated, 2L)
  expect_true(result$summary$complete)
  expect_true(is.finite(result$summary$critical_resolution))

  bad_method <- .panel_method("bad", 0.35)
  bad_method$program$metadata$time_unit <- "s"
  expect_error(
    measure_predict_separation(
      fits,
      bad_method,
      expected_analytes = c("A", "B")
    ),
    "minutes"
  )
})

test_that("expected IDs and width-fit membership are strict", {
  fits <- .panel_fits()
  method <- .panel_method("held-out", 0.35)
  panel <- function(models = fits, expected = c("A", "B")) {
    measure_predict_separation(models, method, expected)
  }

  expect_error(
    measure_predict_separation(fits, list(method), c("A", "B")),
    "one"
  )
  expect_error(
    measure_predict_separation(fits, method, c("A", "B"), 0),
    "positive"
  )
  expect_error(panel(expected = "A"), "at least two")
  expect_error(panel(expected = c("A", "A")), "distinct")
  expect_error(
    panel(models = list(fits$A), expected = c("A", "B")),
    "exactly one"
  )
  expect_error(
    panel(models = list(fits$A, fits$A)),
    "exactly one"
  )
  expect_error(
    panel(models = list(fits$A, list()), expected = c("A", "B")),
    "measure_retention_width_fit"
  )

  wrong_id <- fits$A
  wrong_id$retention$analyte_id <- "wrong"
  expect_error(
    panel(models = list(wrong_id, fits$B)),
    "exactly one"
  )
})

test_that("ties are ordered deterministically by analyte ID", {
  fits <- list(
    B = .panel_width_fit("B", ln_k0 = 4),
    A = .panel_width_fit("A", ln_k0 = 4)
  )
  result <- measure_predict_separation(
    fits,
    .panel_method("tie", 0.35),
    expected_analytes = c("B", "A")
  )

  expect_identical(result$peaks$analyte_id, c("B", "A"))
  expect_identical(result$pairs$analyte_1, "A")
  expect_identical(result$pairs$analyte_2, "B")
  expect_equal(result$pairs$rt_1, result$pairs$rt_2)
  expect_identical(result$summary$critical_resolution, 0)
  expect_identical(result$summary$meets_threshold, FALSE)
})

test_that("missing or censored predictions withhold all panel pairs", {
  fits <- .panel_fits()
  result <- measure_predict_separation(
    fits,
    .panel_method("short", 0.5, end = 1.2),
    expected_analytes = c("A", "B")
  )

  expect_identical(result$peaks$status, c("eluted", "not_eluted"))
  expect_identical(result$summary$n_eluted, 1L)
  expect_identical(result$summary$complete, FALSE)
  expect_true(is.na(result$summary$critical_resolution))
  expect_true(is.na(result$summary$meets_threshold))
  expect_identical(nrow(result$pairs), 0L)
  expect_identical(result$pairs$evidence, character())
})

test_that("a non-eluting third target withholds the apparent pair", {
  fits <- c(.panel_fits(), list(C = .panel_width_fit("C", 4.6)))
  predict_panel <- function(end) {
    measure_predict_separation(
      fits,
      .panel_method("short", 0.5, end),
      c("A", "B", "C")
    )
  }
  short <- predict_panel(1.3)
  expect_identical(short$summary$n_eluted, 2L)
  expect_identical(short$summary$n_extrapolated, 0L)
  expect_identical(nrow(short$pairs), 0L)
  expect_identical(short$summary$meets_threshold, NA)

  full <- predict_panel(2)
  expect_identical(full$pairs$analyte_1, c("A", "B"))
  expect_identical(full$pairs$analyte_2, c("B", "C"))
  expect_equal(full$summary$critical_resolution, min(full$pairs$resolution))
})
