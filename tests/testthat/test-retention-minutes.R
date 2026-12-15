minutes_profile <- function(fraction, time = 30) {
  list(
    time = c(0, time),
    fraction = c(fraction, fraction),
    dwell_time = 0,
    hold_up_time = 0.5,
    detector_delay = 0.125
  )
}

minutes_jacobian <- function(profiles, times, slope, curvature = NULL) {
  do.call(
    rbind,
    lapply(seq_along(profiles), function(index) {
      exposure <- .retention_exposure(profiles[[index]], times[[index]])
      moment <- .retention_moment(exposure, slope, curvature)
      final <- exposure$end[[length(exposure$end)]]
      .retention_time_gradient(moment, final, slope, curvature)
    })
  )
}

test_that("minute LSS refit follows an independent stationary point", {
  fractions <- c(0.08, 0.22, 0.37, 0.54, 0.7, 0.86)
  profiles <- lapply(fractions, minutes_profile, time = 100)
  locations <- vapply(
    profiles,
    .retention_transport,
    numeric(1),
    ln_k0 = 3.1,
    slope = 8.2
  ) +
    c(0.03, -0.02, 0.015, -0.025, 0.01, 0.002)
  exposures <- Map(.retention_exposure, profiles, locations)
  initial <- .retention_calibrate(exposures, 0.5, c(0, 100))
  refit <- .retention_refit_minutes(
    profiles,
    locations,
    initial,
    c(0, 100)
  )

  objective <- function(parameters) {
    predicted <- vapply(
      profiles,
      .retention_transport,
      numeric(1),
      ln_k0 = parameters[[1]],
      slope = parameters[[2]]
    )
    if (!all(is.finite(predicted))) {
      return(1e100)
    }
    sum((locations - predicted)^2)
  }
  independent <- stats::optim(
    c(initial$ln_k0, initial$slope),
    objective,
    method = "L-BFGS-B",
    lower = c(-10, 0),
    upper = c(5, 50)
  )
  expect_equal(
    c(refit$ln_k0, refit$slope),
    independent$par,
    tolerance = 1e-5
  )
  expect_lt(
    objective(c(refit$ln_k0, refit$slope)),
    objective(independent$par) + 1e-10
  )

  predicted <- vapply(
    profiles,
    .retention_transport,
    numeric(1),
    ln_k0 = refit$ln_k0,
    slope = refit$slope
  )
  jacobian <- minutes_jacobian(profiles, predicted, refit$slope)
  expect_lt(
    sqrt(sum((crossprod(jacobian, locations - predicted))^2)),
    1e-6
  )
  moments <- lapply(exposures, .retention_moment, slope = refit$slope)
  expect_equal(
    refit$residuals,
    vapply(moments, `[[`, numeric(1), "log_integral") -
      log(0.5) -
      refit$ln_k0,
    tolerance = 1e-10
  )
  expect_equal(
    refit$mean_fraction,
    vapply(moments, `[[`, numeric(1), "mean_fraction"),
    tolerance = 1e-10
  )
  sigma <- sqrt(sum((locations - predicted)^2) / 4)
  expected_covariance <- sigma^2 * chol2inv(qr.R(qr(jacobian)))
  expect_equal(refit$sigma, sigma, tolerance = 1e-10)
  expect_equal(
    unname(refit$covariance),
    unname(expected_covariance),
    tolerance = 1e-10
  )
})

test_that("quadratic minute refit keeps both exposure moments", {
  fractions <- c(0.08, 0.2, 0.34, 0.5, 0.67, 0.82, 0.94)
  profiles <- lapply(fractions, minutes_profile, time = 1e6)
  locations <- vapply(
    profiles,
    .retention_transport,
    numeric(1),
    ln_k0 = 1.4,
    slope = 8,
    curvature = 6
  ) +
    c(0.02, -0.01, 0.015, -0.02, 0.01, -0.015, 0.005)
  exposures <- Map(.retention_exposure, profiles, locations)
  initial <- .retention_quadratic_calibrate(exposures, 0.5, c(0, 100))
  refit <- .retention_refit_minutes(
    profiles,
    locations,
    initial,
    c(0, 100)
  )

  objective <- function(parameters) {
    predicted <- vapply(
      profiles,
      .retention_transport,
      numeric(1),
      ln_k0 = parameters[[1]],
      slope = parameters[[2]],
      curvature = parameters[[3]]
    )
    if (!all(is.finite(predicted))) {
      return(1e100)
    }
    sum((locations - predicted)^2)
  }
  independent <- stats::optim(
    c(initial$ln_k0, initial$slope, initial$curvature),
    objective,
    method = "L-BFGS-B",
    lower = c(-10, 0, -10),
    upper = c(5, 50, 10)
  )
  expect_equal(
    c(refit$ln_k0, refit$slope, refit$curvature),
    independent$par,
    tolerance = 1e-5
  )
  expect_equal(ncol(refit$covariance), 3L)
  expect_identical(
    dimnames(refit$covariance),
    list(c("ln_k0", "slope", "curvature"), c("ln_k0", "slope", "curvature"))
  )
  moments <- lapply(
    exposures,
    .retention_moment,
    slope = refit$slope,
    curvature = refit$curvature
  )
  expect_equal(
    refit$mean_fraction,
    vapply(moments, `[[`, numeric(1), "mean_fraction"),
    tolerance = 1e-10
  )
  expect_equal(
    refit$mean_square,
    vapply(moments, `[[`, numeric(1), "mean_square"),
    tolerance = 1e-10
  )
})

test_that("minute refit rejects a missing crossing without truncation", {
  profiles <- lapply(c(0.1, 0.3, 0.5, 0.7), minutes_profile)
  locations <- rep(1, length(profiles))
  initial <- list(ln_k0 = 90, slope = 8)
  expect_error(
    .retention_refit_minutes(profiles, locations, initial, c(0, 100)),
    class = "measure_retention_calibration_error"
  )
})
