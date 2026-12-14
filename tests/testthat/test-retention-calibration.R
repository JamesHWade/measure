test_that("isocratic LSS calibration recovers the hand construction", {
  hold_up_time <- 1.7
  expected_slope <- 22.35
  expected_ln_k0 <- 1.4
  fractions <- c(0.08, 0.25, 0.47, 0.72)
  exposures <- lapply(fractions, function(fraction) {
    duration <- exp(
      log(hold_up_time) + expected_ln_k0 - expected_slope * fraction
    )
    list(duration = duration, start = fraction, end = fraction)
  })

  fit <- .retention_calibrate(exposures, hold_up_time, c(0, 60))

  expect_equal(fit$ln_k0, expected_ln_k0, tolerance = 1e-7)
  expect_equal(fit$slope, expected_slope, tolerance = 1e-7)
  expect_equal(fit$residuals, rep(0, length(exposures)), tolerance = 1e-10)
  expect_equal(fit$mean_fraction, fractions, tolerance = 1e-10)
  expect_equal(dim(fit$covariance), c(2, 2))
  expect_identical(
    dimnames(fit$covariance),
    list(c("ln_k0", "slope"), c("ln_k0", "slope"))
  )
  expect_true(is.finite(fit$condition_number))
  expect_equal(fit$sigma, 0, tolerance = 1e-10)
})

test_that("isocratic fit agrees with the centered least-squares oracle", {
  hold_up_time <- 1.3
  fractions <- c(0.1, 0.3, 0.55, 0.9)
  log_duration <- c(0.5, 0.1, -0.7, -1.6)
  durations <- exp(log_duration)
  exposures <- Map(
    function(duration, fraction) {
      list(duration = duration, start = fraction, end = fraction)
    },
    durations,
    fractions
  )

  centered_fraction <- fractions - mean(fractions)
  centered_log_integral <- log_duration - log(hold_up_time)
  expected_slope <- -sum(centered_fraction * centered_log_integral) /
    sum(centered_fraction^2)
  expected_ln_k0 <- mean(centered_log_integral + expected_slope * fractions)

  fit <- .retention_calibrate(exposures, hold_up_time, c(0, 100))

  expect_equal(fit$slope, expected_slope, tolerance = 1e-7)
  expect_equal(fit$ln_k0, expected_ln_k0, tolerance = 1e-7)
  expect_equal(
    fit$residuals,
    centered_log_integral + expected_slope * fractions - expected_ln_k0,
    tolerance = 1e-7
  )
})

test_that("mixed-gradient LSS calibration uses the returned moments", {
  hold_up_time <- 1.2
  expected_slope <- 18.4
  expected_ln_k0 <- 0.9
  target_integral <- hold_up_time * exp(expected_ln_k0)
  base_exposures <- list(
    list(
      duration = c(0.7, 0.4),
      start = c(0.1, 0.25),
      end = c(0.25, 0.45)
    ),
    list(
      duration = c(0.3, 0.8, 0.5),
      start = c(0.2, 0.5, 0.7),
      end = c(0.5, 0.65, 0.9)
    ),
    list(
      duration = c(0.6, 0.2),
      start = c(0.05, 0.4),
      end = c(0.35, 0.8)
    ),
    list(
      duration = c(0.2, 0.4, 0.6),
      start = c(0.3, 0.55, 0.8),
      end = c(0.55, 0.8, 0.95)
    )
  )
  exposures <- lapply(base_exposures, function(exposure) {
    raw <- exp(.retention_moment(exposure, expected_slope)[["log_integral"]])
    exposure$duration <- exposure$duration * target_integral / raw
    exposure
  })

  fit <- .retention_calibrate(exposures, hold_up_time, c(0, 60))
  expected_fraction <- vapply(
    exposures,
    function(exposure) {
      .retention_moment(exposure, expected_slope)[["mean_fraction"]]
    },
    numeric(1)
  )

  expect_equal(fit$slope, expected_slope, tolerance = 1e-7)
  expect_equal(fit$ln_k0, expected_ln_k0, tolerance = 1e-7)
  expect_equal(fit$mean_fraction, expected_fraction, tolerance = 1e-8)
  expect_equal(fit$residuals, rep(0, length(exposures)), tolerance = 1e-7)
})

test_that("the slope grid agrees with scalar exposure moments", {
  hold_up_time <- 1.2
  slopes <- seq(0, 100, length.out = 1001)
  exposures <- list(
    list(
      duration = c(0.7, 0.4, 0.2),
      start = c(0.1, 0.62, 0.18),
      end = c(0.62, 0.18, 0.180000000001)
    ),
    list(
      duration = c(1e-200, 0.3, 2e-200),
      start = c(0.05, 0.3, 0.8),
      end = c(0.2, 0.300000000001, 0.65)
    ),
    list(
      duration = c(1e200, 0.5),
      start = c(0.2, 0.75),
      end = c(0.55, 0.25)
    ),
    list(
      duration = c(0.3, 0.8, 0.4),
      start = c(0.35, 0.55, 0.9),
      end = c(0.35, 0.9, 0.4)
    )
  )

  scalar <- t(vapply(
    slopes,
    function(slope) {
      vapply(
        exposures,
        function(exposure) {
          .retention_moment(exposure, slope)[["log_integral"]]
        },
        numeric(1)
      )
    },
    numeric(length(exposures))
  ))
  grid <- .retention_grid_log_integrals(exposures, slopes)

  expect_equal(grid, scalar, tolerance = 1e-10)

  scalar_centered <- scalar - log(hold_up_time)
  scalar_centered <- scalar_centered - rowMeans(scalar_centered)
  grid_centered <- grid - log(hold_up_time)
  grid_centered <- grid_centered - rowMeans(grid_centered)
  expect_equal(
    rowSums(grid_centered^2),
    rowSums(scalar_centered^2),
    tolerance = 1e-10
  )
})

test_that("ambiguous and weak retention data are rejected", {
  ambiguous <- lapply(c(0.2, 0.2, 0.2), function(fraction) {
    list(duration = 1, start = fraction, end = fraction)
  })
  expect_error(
    .retention_calibrate(ambiguous, 1, c(0, 60)),
    "ambiguous|poorly determined"
  )

  nearly_identical <- lapply(c(0.4, 0.400002, 0.400004), function(fraction) {
    list(duration = exp(1.1 - 20 * fraction), start = fraction, end = fraction)
  })
  expect_error(
    .retention_calibrate(nearly_identical, 1, c(0, 60)),
    "poorly determined|ambiguous"
  )
})

test_that("a slope at either requested bound is rejected", {
  fractions <- c(0.1, 0.3, 0.6, 0.9)
  lower_bound <- lapply(fractions, function(fraction) {
    list(duration = exp(1.1), start = fraction, end = fraction)
  })
  upper_bound <- lapply(fractions, function(fraction) {
    list(duration = exp(1.1 - 50 * fraction), start = fraction, end = fraction)
  })

  expect_error(
    .retention_calibrate(lower_bound, 1, c(0, 50)),
    "bound"
  )
  expect_error(
    .retention_calibrate(upper_bound, 1, c(0, 50)),
    "bound"
  )
})

test_that("an interior slope in the first grid interval is refined", {
  hold_up_time <- 1.1
  expected_slope <- 0.02
  expected_ln_k0 <- 0.8
  fractions <- c(0.05, 0.3, 0.65, 0.95)
  exposures <- lapply(fractions, function(fraction) {
    list(
      duration = exp(
        log(hold_up_time) + expected_ln_k0 - expected_slope * fraction
      ),
      start = fraction,
      end = fraction
    )
  })

  fit <- .retention_calibrate(exposures, hold_up_time, c(0, 50))

  expect_equal(fit$slope, expected_slope, tolerance = 1e-7)
  expect_equal(fit$ln_k0, expected_ln_k0, tolerance = 1e-7)
})
