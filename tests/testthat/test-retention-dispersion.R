dispersion_profile <- function(
  time = c(0, 10),
  fraction = c(0.2, 0.2),
  hold_up_time = 0.8,
  dwell_time = 0,
  detector_delay = 0.2
) {
  program <- measure_gradient_program(
    data.frame(time = time, A = 1 - fraction, B = fraction),
    flow_rate = 0.5,
    temperature = 25,
    detector_delay = detector_delay,
    column_id = "C18",
    instrument_id = "LC-1",
    method_id = "dispersion",
    method_revision = "v1"
  )
  method <- measure_retention_method(
    program,
    "B",
    "water-ACN",
    hold_up_time,
    dwell_time
  )
  .retention_profile(method)
}

test_that("isocratic width follows the adjusted retention time", {
  profile <- dispersion_profile(
    fraction = c(0.25, 0.25),
    hold_up_time = 0.8,
    detector_delay = 0.35
  )
  retention_time <- .retention_transport(profile, 2.3, 4)
  expected <- sqrt(8 * log(2)) * (retention_time - profile$detector_delay)

  result <- .retention_width_scale(profile, 2.3, 4, retention_time)
  expect_type(result, "double")
  expect_length(result, 1L)
  expect_null(names(result))
  expect_equal(result, expected, tolerance = 1e-12)
})

test_that("linear gradient width agrees with an independent compression formula", {
  profile <- dispersion_profile(
    time = c(0, 20),
    fraction = c(0.1, 0.9),
    hold_up_time = 0.7,
    detector_delay = 0.3
  )
  ln_k0 <- 3.2
  slope <- 5
  gradient <- diff(profile$fraction) / diff(profile$time)
  c0 <- ln_k0 - slope * profile$fraction[[1L]]
  rate <- slope * gradient
  adjusted <- log1p(rate * profile$hold_up_time * exp(c0)) / rate
  retention_time <- adjusted + profile$hold_up_time + profile$detector_delay
  exit_log_k <- c0 - rate * adjusted
  # Closed-form compression relative to an isocratic peak at the exit k.
  p <- rate * profile$hold_up_time * exp(c0) / (1 + exp(c0))
  compression <- sqrt(1 + p + p^2 / 3) / (1 + p)
  expected <- sqrt(8 * log(2)) *
    compression *
    profile$hold_up_time *
    (1 + exp(exit_log_k))

  expect_equal(
    .retention_transport(profile, ln_k0, slope),
    retention_time,
    tolerance = 1e-12
  )
  expect_equal(
    .retention_width_scale(profile, ln_k0, slope, retention_time),
    expected,
    tolerance = 1e-12
  )
})

test_that("gradient width agrees with quadrature through dwell and reversal", {
  profile <- dispersion_profile(
    time = c(0, 1, 3, 4, 8),
    fraction = c(0.05, 0.4, 0.2, 0.2, 0.9),
    hold_up_time = 0.5,
    dwell_time = 0.25,
    detector_delay = 0.125
  )
  ln_k0 <- 4
  slope <- 5
  retention_time <- .retention_transport(profile, ln_k0, slope)
  exposure <- .retention_exposure(profile, retention_time)
  expected_integral <- sum(vapply(
    seq_along(exposure$duration),
    function(i) {
      stats::integrate(
        function(zeta) {
          fraction <- exposure$start[[i]] +
            (exposure$end[[i]] - exposure$start[[i]]) *
              zeta /
              exposure$duration[[i]]
          k <- exp(ln_k0 - slope * fraction)
          (1 + k)^2 / k^3
        },
        lower = 0,
        upper = exposure$duration[[i]],
        subdivisions = 1000L
      )$value
    },
    numeric(1)
  ))
  expected <- sqrt(8 * log(2)) *
    exp(ln_k0 - slope * tail(exposure$end, 1)) *
    sqrt(profile$hold_up_time * expected_integral)

  expect_equal(exposure$duration[[1L]], profile$dwell_time)
  expect_equal(exposure$start[3:4], c(0.4, 0.2))
  expect_equal(
    .retention_width_scale(profile, ln_k0, slope, retention_time),
    expected,
    tolerance = 1e-10
  )
})

test_that("steep changes and near-flat gradients remain finite", {
  steep <- dispersion_profile(
    time = c(0, 0.5, 0.5001, 3),
    fraction = c(0.05, 0.95, 0.95, 0.1),
    hold_up_time = 0.4,
    dwell_time = 0.15,
    detector_delay = 0.1
  )
  steep_time <- .retention_transport(steep, 6, 100)
  expect_gt(steep_time, steep$hold_up_time + steep$detector_delay)
  expect_gt(
    .retention_width_scale(steep, 6, 100, steep_time),
    0
  )

  near_flat <- dispersion_profile(
    time = c(0, 1, 3, 7),
    fraction = c(0.1, 0.8, 0.2, 0.9),
    hold_up_time = 0.4,
    dwell_time = 0.2,
    detector_delay = 0.3
  )
  near_flat_time <- .retention_transport(near_flat, log(2), 1e-12)
  expected <- sqrt(8 * log(2)) *
    near_flat$hold_up_time *
    (1 + exp(log(2)))
  expect_equal(
    .retention_width_scale(near_flat, log(2), 1e-12, near_flat_time),
    expected,
    tolerance = 1e-11
  )
})

test_that("invalid retention width inputs fail clearly", {
  profile <- dispersion_profile()

  expect_error(
    .retention_width_scale(profile, 0, 0, Inf),
    "finite"
  )
  expect_error(
    .retention_width_scale(profile, 0, 0, NA_real_),
    "finite"
  )
  expect_error(
    .retention_width_scale(profile, 0, 0, profile$hold_up_time),
    "follow transit"
  )
})
