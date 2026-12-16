width_method <- function(id, b, end = 15, delay = 0.125) {
  program <- measure_gradient_program(
    data.frame(time = c(0, end), A = 1 - b, B = b),
    flow_rate = 0.5,
    temperature = 30,
    detector_delay = delay,
    method_id = id,
    instrument_id = "LC-1",
    column_id = "C18"
  )
  measure_retention_method(program, "B", "water-ACN", 0.5, 0.25)
}

width_fixture <- function() {
  b <- c(0.2, 0.3, 0.4, 0.5)
  t <- 0.5 * (1 + exp(4 - 8 * b))
  observations <- data.frame(
    run_id = paste0("r", 1:4),
    method_id = LETTERS[1:4],
    method_revision = "method-v1",
    source_id = paste0("trace", 1:4),
    analyte_id = "target",
    feature_id = "p1",
    assignment_revision = "review-1",
    status = "observed",
    time_unit = "min",
    location = t + 0.125,
    fwhm_min = sqrt(8 * log(2)) * t / 100 * exp(c(-0.2, 0.1, 0.2, -0.1))
  )
  list(
    observations = observations,
    methods = rev(Map(width_method, LETTERS[1:4], b))
  )
}

test_that("a known isocratic plate count and conditional uncertainty are recovered", {
  retention <- do.call(measure_retention_fit, width_fixture())
  fit <- measure_retention_width_fit(retention, width_revision = "review-2")
  expect_identical(fit$retention, retention)
  expect_identical(summary(fit)$width_revision, "review-2")
  expect_output(print(fit), "Widths used: 4 of 4")
  expect_equal(tidy(fit)$estimate, 10000, tolerance = 1e-7)
  expected_se <- sqrt(0.1 / 3) / 2
  expect_equal(tidy(fit)$std.error, 20000 * expected_se, tolerance = 1e-7)
  runs <- tidy(fit, "runs")
  expect_identical(runs[names(retention$runs)], retention$runs)
  expect_equal(
    runs$log_width_residual,
    c(-0.2, 0.1, 0.2, -0.1),
    tolerance = 1e-7
  )
  expect_equal(runs$width_residual, runs$fwhm_min - runs$predicted_fwhm)
  expect_identical(runs$width_status, rep("used", 4))

  methods <- list(width_method("new", 0.35), width_method("early", 0.6))
  pred <- predict(fit, methods)
  expected <- 0.5 * (1 + exp(4 - 8 * c(0.35, 0.6))) * sqrt(8 * log(2)) / 100
  expect_equal(pred$fwhm_min, expected, tolerance = 1e-7)
  expect_equal(pred$fwhm_std_error, expected * expected_se, tolerance = 1e-7)
  expect_identical(pred$width_extrapolated, c(FALSE, TRUE))
  expect_identical(
    pred[names(predict(retention, methods))],
    predict(retention, methods)
  )
  expect_identical(pred$width_revision, rep("review-2", 2))

  path <- withr::local_tempfile()
  saveRDS(fit, path)
  expect_identical(predict(readRDS(path), methods), pred)
  expect_error(predict(fit, width_method("A", 0.3)), "revision")
  expect_error(predict(fit, width_method("new", 0.3, delay = 0.5)), "timing")
})

test_that("no width or support claim is made for a censored prediction", {
  input <- width_fixture()
  runs <- input$observations
  runs$fwhm_min[1] <- NA_real_
  absent <- runs[1, ]
  absent$run_id <- "absent"
  absent$location <- NA_real_
  absent$feature_id <- NA_character_
  absent$status <- "missing"
  retention <- measure_retention_fit(rbind(runs, absent), input$methods)
  fit <- measure_retention_width_fit(retention)
  expect_identical(summary(fit)$excluded, 2L)
  expect_identical(
    tidy(fit, "runs")$width_status[c(1, 5)],
    c("missing_width", "unobserved")
  )
  same <- predict(fit, input$methods[[4]])
  expect_true(same$width_extrapolated)
  expect_false(same$extrapolated)
  pred <- predict(fit, width_method("short", 0.2, end = 1))
  expect_identical(pred$status, "not_eluted")
  expect_identical(pred$fwhm_min, NA_real_)
  expect_identical(pred$fwhm_std_error, NA_real_)
  expect_identical(pred$width_extrapolated, NA)

  retention$runs$fwhm_min[5] <- 0.1
  expect_error(measure_retention_width_fit(retention), "observed")
})

test_that("width calibration excludes a measured peak modeled beyond acquisition", {
  input <- width_fixture()
  obs <- input$observations
  # The fourth injection ends after the measured time but before its
  # fitted crossing. It informs retention without supplying a model width.
  obs$location[4] <- 0.95
  input$methods[[1]] <- width_method("D", 0.5, end = 0.96)
  fit <- measure_retention_width_fit(measure_retention_fit(obs, input$methods))
  runs <- tidy(fit, "runs")
  expect_true(runs$used[4])
  expect_identical(runs$width_status[4], "not_eluted")
  expect_false(runs$width_used[4])
  expect_identical(runs$fwhm_min[4], obs$fwhm_min[4])
  expect_identical(runs$predicted_fwhm[4], NA_real_)
  expect_identical(runs$log_width_residual[4], NA_real_)
})

test_that("width inputs and the original retention evidence are checked", {
  fit <- do.call(measure_retention_fit, width_fixture())
  expect_error(measure_retention_width_fit(list()), "LSS")
  expect_error(measure_retention_width_fit(fit, " "), "width_revision")
  for (value in list(Inf, -1, 0, NaN, "1", as.difftime(1, units = "mins"))) {
    bad <- fit
    bad$runs$fwhm_min <- value
    expect_error(measure_retention_width_fit(bad), "fwhm_min")
  }
  bad <- fit
  bad$runs$fwhm_min <- NULL
  expect_error(measure_retention_width_fit(bad), "fwhm_min")
  bad <- fit
  bad$runs$fwhm_min[1:2] <- NA_real_
  expect_error(measure_retention_width_fit(bad), "three")
  bad <- fit
  bad$runs$method_revision[1] <- "unknown"
  expect_error(measure_retention_width_fit(bad), "method IDs")
  bad <- fit
  bad$coefficients[["slope"]] <- 3
  expect_error(measure_retention_width_fit(bad), "fitted times")
  bad <- fit
  bad$runs$width_used <- TRUE
  expect_error(measure_retention_width_fit(bad), "diagnostic")
  bad <- fit
  bad$runs$fwhm_min <- 1e-250
  expect_error(measure_retention_width_fit(bad), "numerical range")
})

test_that("quadratic widths use the same retention law throughout the gradient", {
  input <- width_fixture()
  b <- seq(0.2, 0.5, by = 0.1)
  t <- 0.5 * (1 + exp(4 - 9 * b + 3 * b^2))
  input$observations$location <- 0.125 + t
  input$observations$fwhm_min <- sqrt(8 * log(2)) * t / 100
  retention <- measure_retention_fit(
    input$observations,
    input$methods,
    model = "quadratic"
  )
  width <- measure_retention_width_fit(retention)
  expect_equal(width$effective_plates, 10000, tolerance = 1e-6)
  gradient <- width_method("ramp", c(0.05, 0.8))
  pred <- predict(width, gradient)
  expect_identical(pred$model, "quadratic/1")
  expect_equal(pred$curvature, 3, tolerance = 1e-6)
  # Compute the full width integral directly on the delayed inlet clock.
  k <- function(z) {
    phi <- 0.05 + 0.75 * pmax(0, z - 0.25) / 15
    exp(4 - 9 * phi + 3 * phi^2)
  }
  z <- pred$retention_time - 0.625
  area <- function(u) (1 + k(u))^2 / k(u)^3
  total <- 0.25 * area(0) + stats::integrate(area, 0.25, z)$value
  expected <- k(z) * sqrt(8 * log(2) * 0.5 * total) / 100
  expect_equal(pred$fwhm_min, expected, tolerance = 1e-6)

  # The version and extra coefficient remain tied to the right target.
  input$observations$analyte_id <- "other"
  other <- measure_retention_width_fit(do.call(measure_retention_fit, input))
  panel <- measure_predict_separation(
    list(width, other),
    gradient,
    c("other", "target")
  )
  expect_identical(panel$peaks$model, c("lss/1", "quadratic/1"))
  expect_equal(panel$peaks$curvature, c(NA, 3), tolerance = 1e-6)
  expect_equal(panel$peaks$fwhm_min[[2]], expected, tolerance = 1e-6)
})

test_that("an additive variance preserves retention and censoring across panels", {
  input <- width_fixture()
  t <- input$observations$location - 0.125
  input$observations$fwhm_min <- sqrt(8 * log(2) * t^2 / 10000 + 0.03^2)
  retention <- do.call(measure_retention_fit, input)
  fit <- measure_retention_width_fit(retention, width_model = "variance-floor")
  expect_equal(tidy(fit)$term, c("effective_plates", "floor_fwhm"))
  expect_equal(fit$effective_plates, 10000, tolerance = 1e-6)
  expect_equal(summary(fit)$floor_fwhm, 0.03, tolerance = 1e-6)
  expect_output(print(fit), "FWHM floor")
  expect_equal(
    tidy(fit, "runs")$predicted_fwhm,
    input$observations$fwhm_min,
    tolerance = 1e-6
  )

  test <- list(width_method("new", 0.41), width_method("short", 0.2, end = 1))
  pred <- predict(fit, test)
  times <- predict(retention, test)
  expect_identical(pred[names(times)], times)
  expected <- sqrt(
    8 * log(2) * (times$retention_time - 0.125)^2 / 10000 + 0.03^2
  )
  expect_equal(pred$fwhm_min, expected, tolerance = 1e-6)
  expect_identical(pred$fwhm_std_error[[2]], NA_real_)
  expect_identical(pred$width_extrapolated, c(FALSE, NA))

  input$observations$analyte_id <- "other"
  legacy <- measure_retention_width_fit(do.call(measure_retention_fit, input))
  panel <- measure_predict_separation(
    list(fit, legacy),
    test[[1]],
    c("other", "target")
  )
  expect_identical(
    panel$peaks$width_model,
    c("constant-plates/1", "variance-floor/1")
  )
  expect_equal(panel$peaks$floor_fwhm, c(NA, 0.03), tolerance = 1e-6)
  expect_equal(panel$peaks$fwhm_min[[2]], expected[[1]], tolerance = 1e-6)
})

test_that("width uncertainty includes the covariance of both contributions", {
  input <- width_fixture()
  t <- input$observations$location - 0.125
  input$observations$fwhm_min <- sqrt(8 * log(2) * t^2 / 10000 + 0.03^2) *
    exp(c(0.015, -0.02, 0.03, -0.01))
  fit <- measure_retention_width_fit(
    do.call(measure_retention_fit, input),
    width_model = "variance-floor"
  )
  rows <- tidy(fit, "runs")
  column <- rows$nominal_fwhm^2 / fit$effective_plates
  b <- fit$floor_fwhm
  expect_gt(b, 0)
  jac <- cbind(column, b) / rows$predicted_fwhm^2
  cov <- solve(crossprod(jac)) * sum(rows$log_width_residual^2) / 2
  expect_equal(
    tidy(fit)$std.error,
    sqrt(diag(cov)) * c(2 * fit$effective_plates, 1),
    ignore_attr = TRUE
  )
  pred <- predict(fit, width_method("new", 0.37))
  d <- c(pred$fwhm_min^2 - b^2, b) / pred$fwhm_min
  expect_equal(pred$fwhm_std_error, sqrt(drop(d %*% cov %*% d)))
})

test_that("zero floor gives the existing conditional prediction exactly", {
  input <- width_fixture()
  t <- input$observations$location - 0.125
  input$observations$fwhm_min <- 0.02 * t^1.05
  fit <- do.call(measure_retention_fit, input)
  base <- measure_retention_width_fit(fit)
  nested <- measure_retention_width_fit(fit, width_model = "variance-floor")
  expect_identical(nested$floor_fwhm, 0)
  expect_identical(tidy(nested)$std.error[[2]], NA_real_)
  expect_identical(nested$diagnostics, base$diagnostics)
  test <- width_method("new", 0.41)
  expect_identical(
    predict(nested, test)$fwhm_std_error,
    predict(base, test)$fwhm_std_error
  )
})
