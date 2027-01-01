batch_method <- function(id, time, fraction, hold_up = 0.5, dwell = 0.8) {
  program <- measure_gradient_program(
    data.frame(time = time, A = 1 - fraction, B = fraction),
    flow_rate = 0.4,
    temperature = 30,
    detector_delay = 0.1,
    column_id = "C18",
    instrument_id = "LC",
    method_id = id
  )
  measure_retention_method(program, "B", "water-ACN", hold_up, dwell)
}

batch_methods <- function() {
  list(
    batch_method("hold", c(0, 8), c(0.3, 0.3)),
    batch_method("ramp", c(0, 12), c(0.1, 0.9)),
    batch_method("steps", c(0, 2, 4, 5, 9), c(0.15, 0.3, 0.3, 0.9, 0.9)),
    batch_method("falling", c(0, 1, 6), c(0.5, 0.2, 0.05)),
    batch_method("no-delay", c(0, 12), c(0.1, 0.9), 0.3, 0)
  )
}

test_that("vectorized transport matches the one-at-a-time functions", {
  profiles <- lapply(batch_methods(), .retention_profile)
  theta <- cbind(
    rep(c(1.5, 4, 5, 12), 2),
    rep(c(6, 9, 20, 25), 2),
    rep(c(0, 8), each = 4)
  )
  rows <- expand.grid(
    program = seq_along(profiles),
    theta = seq_len(nrow(theta))
  )
  clock <- vapply(
    profiles[rows$program],
    function(x) c(x$hold_up_time, x$dwell_time),
    numeric(2)
  )
  batch <- .retention_batch(
    .retention_batch_grid(profiles),
    rows$program,
    theta[rows$theta, ],
    clock[1, ],
    clock[2, ]
  )
  expect_false(any(batch$numerical))
  # Include peaks in the initial hold, on a ramp, on a hold and past the end.
  expect_true(anyNA(batch$time))
  expect_true(any(batch$clock[, "dwell_time"] == 0, na.rm = TRUE))
  for (i in seq_len(nrow(rows))) {
    profile <- profiles[[rows$program[[i]]]]
    x <- theta[rows$theta[[i]], ]
    time <- .retention_transport(profile, x[[1]], x[[2]], x[[3]])
    expect_equal(batch$time[[i]], time, tolerance = 1e-12)
    if (is.na(time)) {
      next
    }
    exposure <- .retention_exposure(profile, time)
    moment <- .retention_moment(exposure, x[[2]], x[[3]])
    final <- exposure$end[[length(exposure$end)]]
    expect_equal(
      unname(batch$coefficients[i, ]),
      unname(.retention_time_gradient(moment, final, x[[2]], x[[3]])),
      tolerance = 1e-9
    )
    expect_equal(
      c(batch$mean_fraction[[i]], batch$mean_square[[i]]),
      unname(moment[c("mean_fraction", "mean_square")]),
      tolerance = 1e-10
    )
    expect_equal(
      batch$width[[i]],
      .retention_width_scale(profile, x[[1]], x[[2]], time, x[[3]]),
      tolerance = 1e-9
    )
  }
})

test_that("clock derivatives match differences between predictions", {
  step <- 1e-5
  at <- function(hold_up, dwell) {
    method <- batch_method(
      "steps",
      c(0, 2, 4, 5, 9),
      c(0.15, 0.3, 0.3, 0.9, 0.9),
      hold_up,
      dwell
    )
    measure_retention_time(method, 5, 20, 8)$retention_time
  }
  batch <- .retention_batch(
    .retention_batch_grid(lapply(batch_methods()[3], .retention_profile)),
    1L,
    cbind(5, 20, 8),
    0.5,
    0.8
  )
  expect_equal(
    unname(batch$clock[1, ]),
    c(
      at(0.5 + step, 0.8) - at(0.5 - step, 0.8),
      at(0.5, 0.8 + step) - at(0.5, 0.8 - step)
    ) /
      (2 * step),
    tolerance = 1e-7
  )
})

test_that("a row outside the numerical range does not stop the others", {
  batch <- .retention_batch(
    .retention_batch_grid(lapply(batch_methods()[2], .retention_profile)),
    c(1L, 1L),
    rbind(c(-800, 9, 0), c(4, 9, 0)),
    c(0.5, 0.5),
    c(0.8, 0.8)
  )
  expect_identical(batch$numerical, c(TRUE, FALSE))
  expect_identical(is.na(batch$time), c(TRUE, FALSE))
})
