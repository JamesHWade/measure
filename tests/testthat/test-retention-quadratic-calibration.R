quadratic_isocratic_exposures <- function(
  hold_up_time,
  ln_k0,
  slope,
  curvature,
  fractions
) {
  durations <- hold_up_time *
    exp(
      ln_k0 - slope * fractions + curvature * fractions^2
    )
  lapply(
    seq_along(fractions),
    function(index) {
      list(
        duration = durations[[index]],
        start = fractions[[index]],
        end = fractions[[index]]
      )
    }
  )
}

test_that("quadratic calibration recovers the profiled log-transport model", {
  hold_up_time <- 1.7
  expected_ln_k0 <- 1.2
  expected_slope <- 21.5
  expected_curvature <- 8.25
  fractions <- c(0.08, 0.22, 0.47, 0.71, 0.93)
  exposures <- quadratic_isocratic_exposures(
    hold_up_time,
    expected_ln_k0,
    expected_slope,
    expected_curvature,
    fractions
  )

  fit <- .retention_quadratic_calibrate(exposures, hold_up_time, c(0, 60))

  expect_equal(fit$ln_k0, expected_ln_k0, tolerance = 1e-7)
  expect_equal(fit$slope, expected_slope, tolerance = 1e-7)
  expect_equal(fit$curvature, expected_curvature, tolerance = 1e-7)
  expect_equal(fit$residuals, rep(0, length(exposures)), tolerance = 1e-8)
  expect_equal(fit$mean_fraction, fractions, tolerance = 1e-10)
  expect_equal(fit$mean_square, fractions^2, tolerance = 1e-10)
  expect_equal(dim(fit$covariance), c(3, 3))
  expect_identical(
    dimnames(fit$covariance),
    list(
      c("ln_k0", "slope", "curvature"),
      c("ln_k0", "slope", "curvature")
    )
  )
  expect_true(is.finite(fit$condition_number))
  expect_equal(fit$sigma, 0, tolerance = 1e-10)
})

test_that("the quadratic design returns its exact condition number", {
  mean_fraction <- c(0.07, 0.2, 0.58, 0.91)
  jacobian <- cbind(
    ln_k0 = rep(-1, length(mean_fraction)),
    slope = mean_fraction,
    curvature = -mean_fraction^2
  )

  expect_equal(
    .retention_quadratic_design(jacobian),
    kappa(jacobian, exact = TRUE)
  )
  expect_error(
    .retention_quadratic_design(cbind(-1, rep(0.4, 3), -rep(0.16, 3))),
    class = "measure_retention_calibration_error"
  )
})

test_that("quadratic calibration rejects insufficient or nonidentifiable data", {
  fractions <- c(0.2, 0.4, 0.6)
  exposures <- quadratic_isocratic_exposures(1, 1, 10, 2, fractions)
  expect_error(
    .retention_quadratic_calibrate(exposures, 1, c(0, 60)),
    class = "measure_retention_calibration_error"
  )

  repeated <- quadratic_isocratic_exposures(
    1,
    1,
    10,
    2,
    rep(0.4, 4)
  )
  expect_error(
    .retention_quadratic_calibrate(repeated, 1, c(0, 60)),
    class = "measure_retention_calibration_error"
  )
})

test_that("quadratic calibration keeps natural-log residuals", {
  hold_up_time <- 1.1
  ln_k0 <- 0.6
  slope <- 14
  curvature <- 0
  fractions <- c(0.1, 0.3, 0.55, 0.82, 0.96)
  exposures <- quadratic_isocratic_exposures(
    hold_up_time,
    ln_k0,
    slope,
    curvature,
    fractions
  )

  fit <- .retention_quadratic_calibrate(exposures, hold_up_time, c(0, 60))

  expect_equal(fit$ln_k0, ln_k0, tolerance = 1e-7)
  expect_equal(fit$slope, slope, tolerance = 1e-7)
  expect_equal(fit$curvature, curvature, tolerance = 1e-7)
})

test_that("quadratic fits reject binding slope and curvature limits", {
  b <- seq(0.15, 0.65, by = 0.1)
  x <- quadratic_isocratic_exposures(1, 3, 10, 1, b)
  expect_error(.retention_quadratic_calibrate(x, 1, c(0, 10)), "bound")
  for (limit in c(-50, 50)) {
    x <- quadratic_isocratic_exposures(1, 3, 12, limit, b)
    expect_error(.retention_quadratic_calibrate(x, 1, c(0, 100)), "bound")
  }
})
