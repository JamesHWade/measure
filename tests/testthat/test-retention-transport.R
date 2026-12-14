test_that("retention exposure clips dwell and program segments", {
  method <- list(
    time = c(0, 2, 5),
    fraction = c(0.1, 0.5, 0.9),
    dwell_time = 1,
    hold_up_time = 0.75,
    detector_delay = 0.25
  )
  exposure <- .retention_exposure(method, 3)

  expect_equal(exposure$duration, c(1, 1))
  expect_equal(exposure$start, c(0.1, 0.1))
  expect_equal(exposure$end, c(0.1, 0.3))
})

test_that("isocratic transport has the closed-form retention time", {
  method <- list(
    time = c(0, 10),
    fraction = c(0.2, 0.2),
    dwell_time = 0,
    hold_up_time = 1,
    detector_delay = 0.5
  )

  expect_equal(.retention_transport(method, log(3), 0), 4.5, tolerance = 1e-14)
})

test_that("transport inverts a linear ramp after a dwell", {
  method <- list(
    time = c(0, 10),
    fraction = c(0.1, 0.9),
    dwell_time = 1,
    hold_up_time = 1,
    detector_delay = 0
  )
  slope <- 1.2
  ln_k0 <- log(2)
  dwell_integral <- exp(-ln_k0 + slope * 0.1)
  remaining <- method$hold_up_time - dwell_integral
  ramp_exponent <- slope * 0.8 * 8 / 10
  ramp_root <- 8 *
    log1p(
      remaining / dwell_integral * ramp_exponent / 8
    ) /
    ramp_exponent
  expected <- 1 + ramp_root + method$hold_up_time

  expect_equal(
    .retention_transport(method, ln_k0, slope),
    expected,
    tolerance = 1e-12
  )
})

test_that("the acquisition endpoint is inclusive and there is no extrapolation", {
  endpoint <- list(
    time = c(0, 2),
    fraction = c(0, 0),
    dwell_time = 0,
    hold_up_time = 1,
    detector_delay = 0
  )
  censored <- endpoint
  censored$hold_up_time <- 1.0001

  expect_identical(.retention_transport(endpoint, 0, 0), 2)
  expect_identical(.retention_transport(censored, 0, 0), NA_real_)
})

test_that("exposure moments agree with independent quadrature", {
  exposure <- list(
    duration = c(2, 3),
    start = c(0.8, 0.2),
    end = c(0.2, 0.9)
  )
  slope <- 73
  integral <- sum(vapply(
    seq_along(exposure$duration),
    function(index) {
      segment <- exposure$duration[[index]]
      start <- exposure$start[[index]]
      end <- exposure$end[[index]]
      stats::integrate(
        function(zeta) {
          fraction <- start + (end - start) * zeta / segment
          exp(slope * fraction)
        },
        lower = 0,
        upper = segment,
        subdivisions = 1000L
      )$value
    },
    numeric(1)
  ))
  weighted <- sum(vapply(
    seq_along(exposure$duration),
    function(index) {
      segment <- exposure$duration[[index]]
      start <- exposure$start[[index]]
      end <- exposure$end[[index]]
      stats::integrate(
        function(zeta) {
          fraction <- start + (end - start) * zeta / segment
          fraction * exp(slope * fraction)
        },
        lower = 0,
        upper = segment,
        subdivisions = 1000L
      )$value
    },
    numeric(1)
  ))
  expected <- c(
    log_integral = log(integral),
    mean_fraction = weighted / integral
  )

  expect_equal(.retention_moment(exposure, slope), expected, tolerance = 1e-10)
})

test_that("flat and near-flat moment limits remain finite", {
  exposure <- list(
    duration = c(2, 3),
    start = c(0.2, 0.8),
    end = c(0.2, 0.8)
  )
  flat <- .retention_moment(exposure, 0)
  near_flat <- .retention_moment(exposure, 1e-12)

  expect_equal(flat[["log_integral"]], log(5), tolerance = 1e-14)
  expect_equal(flat[["mean_fraction"]], (2 * 0.2 + 3 * 0.8) / 5)
  expect_equal(near_flat, flat, tolerance = 1e-11)
})

test_that("a reversal uses the elapsed time within its own segment", {
  method <- list(
    time = c(0, 1, 3, 4, 8),
    fraction = c(0, 0.4, 0.2, 0.2, 1),
    hold_up_time = 0.5,
    detector_delay = 0.125,
    dwell_time = 0.25
  )
  segments <- .retention_exposure(method, 2.875)
  expect_equal(segments$start, c(0, 0, 0.4))
  expect_equal(segments$end, c(0, 0.4, 0.3))

  # Place a known crossing in the final rising segment, after a reversal.
  profile <- stats::approxfun(
    c(0, 0.25 + method$time),
    c(0, method$fraction)
  )
  expected <- 5.25
  knots <- c(0, 0.25, 1.25, 3.25, 4.25, expected)
  parts <- vapply(
    seq_len(length(knots) - 1L),
    function(i) {
      stats::integrate(
        \(x) exp(7 * profile(x)),
        knots[i],
        knots[i + 1L]
      )$value
    },
    numeric(1)
  )
  time <- .retention_transport(method, log(sum(parts) / 0.5), 7)
  expect_equal(time, expected + 0.625, tolerance = 1e-12)
  expect_error(.retention_transport(method, -100, 1), "numerical precision")
})
