quadratic_profile <- function(
  time = c(0, 1, 4, 8),
  fraction = c(0.1, 0.9, 0.2, 0.8),
  hold_up_time = 0.65,
  dwell_time = 0.3,
  detector_delay = 0.2
) {
  list(
    time = time,
    fraction = fraction,
    hold_up_time = hold_up_time,
    dwell_time = dwell_time,
    detector_delay = detector_delay
  )
}

quadratic_integral <- function(exposure, slope, curvature, power = 1) {
  sum(vapply(
    seq_along(exposure$duration),
    function(i) {
      duration <- exposure$duration[[i]]
      start <- exposure$start[[i]]
      end <- exposure$end[[i]]
      stats::integrate(
        function(elapsed) {
          fraction <- start + (end - start) * elapsed / duration
          exponent <- power * (slope * fraction - curvature * fraction^2)
          exp(exponent)
        },
        0,
        duration,
        subdivisions = 1000L,
        rel.tol = 1e-12
      )$value
    },
    numeric(1)
  ))
}

test_that("quadratic quadrature has positive weights and exact holds", {
  exposure <- list(
    duration = c(1, 2, 3),
    start = c(0.25, 0.25, 0.8),
    end = c(0.25, 0.75, 0.2)
  )
  result <- .retention_quadrature(exposure)

  expect_type(result$fraction, "double")
  expect_type(result$weight, "double")
  expect_true(all(is.finite(result$fraction)))
  expect_true(all(is.finite(result$weight)))
  expect_true(all(result$weight > 0))
  expect_equal(sum(result$weight), sum(exposure$duration), tolerance = 1e-12)
  expect_identical(result$fraction[[1L]], exposure$start[[1L]])
})

test_that("quadratic moments agree with independent integration", {
  exposure <- list(
    duration = c(1.5, 0.8, 2.2),
    start = c(0.05, 0.9, 0.4),
    end = c(0.9, 0.15, 0.65)
  )
  slope <- 87
  curvature <- -43
  integral <- quadratic_integral(exposure, slope, curvature)
  weighted <- sum(vapply(
    seq_along(exposure$duration),
    function(i) {
      duration <- exposure$duration[[i]]
      start <- exposure$start[[i]]
      end <- exposure$end[[i]]
      stats::integrate(
        function(elapsed) {
          fraction <- start + (end - start) * elapsed / duration
          exp(slope * fraction - curvature * fraction^2) * fraction
        },
        0,
        duration,
        subdivisions = 1000L,
        rel.tol = 1e-12
      )$value
    },
    numeric(1)
  ))
  squared <- sum(vapply(
    seq_along(exposure$duration),
    function(i) {
      duration <- exposure$duration[[i]]
      start <- exposure$start[[i]]
      end <- exposure$end[[i]]
      stats::integrate(
        function(elapsed) {
          fraction <- start + (end - start) * elapsed / duration
          exp(slope * fraction - curvature * fraction^2) * fraction^2
        },
        0,
        duration,
        subdivisions = 1000L,
        rel.tol = 1e-12
      )$value
    },
    numeric(1)
  ))
  expected <- c(
    log_integral = log(integral),
    mean_fraction = weighted / integral,
    mean_square = squared / integral
  )

  expect_equal(
    .retention_quadratic_moment(exposure, slope, curvature),
    expected,
    tolerance = 1e-10
  )
})

test_that("zero curvature agrees with LSS transport and moments", {
  profile <- quadratic_profile()
  slope <- 7
  ln_k0 <- 3.2
  retention <- .retention_transport(profile, ln_k0, slope)
  exposure <- .retention_exposure(profile, retention)

  expect_equal(
    .retention_quadratic_transport(profile, ln_k0, slope, 0),
    retention,
    tolerance = 1e-10
  )
  expect_equal(
    .retention_quadratic_moment(exposure, slope, 0)[c(
      "log_integral",
      "mean_fraction"
    )],
    .retention_moment(exposure, slope),
    tolerance = 1e-10
  )
})

test_that("near-end crossings are not snapped to the window", {
  profile <- quadratic_profile(
    time = c(0, 10),
    fraction = c(1, 0),
    hold_up_time = 0.5,
    dwell_time = 0,
    detector_delay = 0
  )
  near_end_lss <- 100 - log(5) + log1p(-1e-14)
  expect_equal(
    .retention_quadratic_transport(profile, near_end_lss, 100, 0),
    .retention_transport(profile, near_end_lss, 100),
    tolerance = 1e-14
  )
  exposure <- .retention_exposure(profile, max(profile$time))
  log_integral <- .retention_quadratic_moment(exposure, 100, 1)[[
    "log_integral"
  ]]
  near_end_quadratic <- log_integral - log(profile$hold_up_time) + log1p(-1e-14)
  expect_lt(
    .retention_quadratic_transport(profile, near_end_quadratic, 100, 1),
    max(profile$time)
  )
})

test_that("quadratic transport matches independent integration and uniroot", {
  profile <- quadratic_profile()
  ln_k0 <- 3.2
  slope <- 84
  curvature <- -43
  exposure <- .retention_exposure(profile, max(profile$time))
  target <- profile$hold_up_time * exp(ln_k0)
  integral_to <- function(elapsed) {
    remaining <- elapsed
    total <- 0
    for (i in seq_along(exposure$duration)) {
      duration <- exposure$duration[[i]]
      if (remaining <= 0) {
        break
      }
      portion <- min(remaining, duration)
      start <- exposure$start[[i]]
      end <- exposure$end[[i]]
      total <- total +
        stats::integrate(
          function(elapsed_segment) {
            fraction <- start + (end - start) * elapsed_segment / duration
            exp(slope * fraction - curvature * fraction^2)
          },
          0,
          portion,
          subdivisions = 1000L,
          rel.tol = 1e-12
        )$value
      remaining <- remaining - portion
    }
    total
  }
  expected_elapsed <- stats::uniroot(
    function(elapsed) integral_to(elapsed) - target,
    c(0, sum(exposure$duration)),
    tol = 1e-11
  )$root

  expect_equal(
    .retention_quadratic_transport(profile, ln_k0, slope, curvature),
    profile$hold_up_time + profile$detector_delay + expected_elapsed,
    tolerance = 1e-9
  )
})

test_that("isocratic endpoint is exact and later peaks are censored", {
  slope <- 12
  curvature <- 18
  fraction <- 0.4
  ln_k0 <- slope * fraction - curvature * fraction^2
  endpoint <- quadratic_profile(
    time = c(0, 4.25),
    fraction = c(fraction, fraction),
    hold_up_time = 2,
    dwell_time = 0.5,
    detector_delay = 0.25
  )
  expect_identical(
    .retention_quadratic_transport(endpoint, ln_k0, slope, curvature),
    4.25
  )

  censored <- endpoint
  censored$hold_up_time <- 2.1
  expect_identical(
    .retention_quadratic_transport(censored, ln_k0, slope, curvature),
    NA_real_
  )
})

test_that("steep, descending and nonmonotone programs remain finite", {
  profile <- quadratic_profile(
    time = c(0, 0.5, 0.5001, 3),
    fraction = c(0.05, 0.95, 0.95, 0.1),
    hold_up_time = 0.4,
    dwell_time = 0.15,
    detector_delay = 0.1
  )
  result <- .retention_quadratic_transport(profile, 6, 100, -50)

  expect_true(is.finite(result))
  expect_gt(result, profile$hold_up_time + profile$detector_delay)
  exposure <- .retention_exposure(profile, result)
  moment <- .retention_quadratic_moment(exposure, 300, 150)
  expect_true(all(is.finite(moment)))
  expect_true(moment[["mean_square"]] >= moment[["mean_fraction"]]^2)
})

test_that("future gradient strength cannot erase a very early crossing", {
  ramp <- quadratic_profile(
    time = c(0, 10),
    fraction = c(0, 1),
    hold_up_time = 0.5,
    dwell_time = 0,
    detector_delay = 0
  )
  # Over the first 7e-12 minutes the quadratic term is smaller than 1e-24.
  expected <- .retention_transport(ramp, -25, 100)
  actual <- .retention_transport(ramp, -25, 100, 1)
  expect_gt(actual, 0.5)
  expect_lt(abs(actual - expected), 2 * .Machine$double.eps)
})
