draw_method <- function(id, fraction, end = 15, hold_up = 0.5, dwell = 0.4) {
  program <- measure_gradient_program(
    data.frame(time = c(0, end), A = 1 - fraction, B = fraction),
    flow_rate = 0.5,
    temperature = 30,
    detector_delay = 0.1,
    column_id = "C18",
    instrument_id = "LC-1",
    method_id = id
  )
  measure_retention_method(program, "B", "water-ACN", hold_up, dwell)
}

draw_scouting <- Map(
  draw_method,
  LETTERS[1:6],
  list(c(0.05, 0.6), c(0.1, 0.4), c(0.2, 0.5), 0.25, c(0.15, 0.3), c(0.3, 0.6))
)

draw_runs <- function(analyte, ln_k0, slope = 8, error = 0, spread = 0) {
  time <- vapply(
    draw_scouting,
    function(x) measure_retention_time(x, ln_k0, slope)$retention_time,
    numeric(1)
  )
  data.frame(
    run_id = names(draw_scouting),
    method_id = names(draw_scouting),
    method_revision = "method-v1",
    analyte_id = analyte,
    source_id = "constructed",
    assignment_revision = "review-1",
    feature_id = paste0(analyte, "-peak"),
    status = "observed",
    location = unname(time) + error * c(1, -1, 1, 1, -1, -1),
    time_unit = "min",
    fwhm_min = 0.08 * exp(spread * c(1, 1, -1, 1, -1, -1))
  )
}

draw_fit <- function(...) {
  measure_retention_width_fit(
    measure_retention_fit(draw_runs(...), draw_scouting, loss = "minutes")
  )
}

exact <- list(draw_fit("A", 4), draw_fit("B", 4.3), draw_fit("C", 4.8, 9))
noisy <- list(
  draw_fit("A", 4, error = 0.02, spread = 0.1),
  draw_fit("B", 4.3, error = 0.02, spread = 0.1),
  draw_fit("C", 4.8, 9, error = 0.02, spread = 0.1)
)
panel <- c("A", "B", "C")

without_scatter <- function(fits) {
  lapply(fits, function(fit) {
    fit$sigma <- 0
    fit$std_error <- 0
    fit$retention$sigma <- 0
    fit$retention$covariance[] <- 0
    fit
  })
}

test_that("draws without uncertainty reproduce the single prediction", {
  methods <- list(
    draw_method("ramp", c(0.1, 0.5)),
    draw_method("steep", c(0.05, 0.9)),
    draw_method("hold", 0.25)
  )
  fits <- without_scatter(exact)
  result <- measure_separation_probability(fits, methods, panel, 1, draws = 100)
  single <- lapply(methods, measure_predict_separation, fits = fits, panel)
  expected <- vapply(
    single,
    function(x) x$summary$critical_resolution,
    numeric(1)
  )
  expect_equal(result$summary$nominal_resolution, expected, tolerance = 1e-12)
  for (i in seq_along(methods)) {
    rows <- result$draws[
      result$draws$method_id == c("ramp", "steep", "hold")[i],
    ]
    expect_equal(
      rows$critical_resolution,
      rep(expected[i], 100),
      tolerance = 1e-10
    )
  }
  expect_identical(
    result$summary$probability,
    as.numeric(expected >= 1.5)
  )
  peaks <- result$peaks[result$peaks$method_id == "ramp", ]
  expect_equal(
    peaks$retention_time,
    single[[1]]$peaks$retention_time,
    tolerance = 1e-12
  )
  expect_equal(peaks$fwhm_min, single[[1]]$peaks$fwhm_min, tolerance = 1e-12)
})

test_that("the pass share matches a separate calculation", {
  method <- draw_method("new", c(0.15, 0.5))
  result <- measure_separation_probability(
    noisy,
    method,
    panel,
    7,
    draws = 4000
  )
  draws <- withr::with_seed(
    99,
    vapply(
      seq_len(1500),
      function(i) {
        peaks <- vapply(
          noisy,
          function(fit) {
            retention <- fit$retention
            root <- chol(retention$covariance)
            x <- retention$coefficients + drop(stats::rnorm(2) %*% root)
            profile <- .retention_profile(method)
            time <- .retention_transport(profile, x[[1]], x[[2]])
            scales <- vapply(
              draw_scouting,
              function(run) {
                run <- .retention_profile(run)
                at <- .retention_transport(run, x[[1]], x[[2]])
                .retention_width_scale(run, x[[1]], x[[2]], at)
              },
              numeric(1)
            )
            plates <- mean(log(retention$runs$fwhm_min) - log(scales))
            width <- .retention_width_scale(profile, x[[1]], x[[2]], time)
            c(
              time + stats::rnorm(1, sd = retention$sigma),
              width *
                exp(
                  plates +
                    stats::rnorm(1, sd = fit$std_error) +
                    stats::rnorm(1, sd = fit$sigma)
                )
            )
          },
          numeric(2)
        )
        peaks <- peaks[, order(peaks[1, ])]
        min(
          sqrt(2 * log(2)) *
            diff(peaks[1, ]) /
            (peaks[2, -1] + peaks[2, -ncol(peaks)])
        )
      },
      numeric(1)
    )
  )
  # Compare the whole distribution, not only the share at one threshold.
  limits <- stats::quantile(draws, c(0.1, 0.3, 0.5, 0.7, 0.9), names = FALSE)
  for (limit in limits) {
    share <- mean(draws >= limit)
    error <- sqrt(share * (1 - share) * (1 / 1500 + 1 / 4000))
    found <- mean(result$draws$critical_resolution >= limit)
    expect_lt(abs(found - share), 4 * error)
  }
  strict <- measure_separation_probability(
    noisy,
    method,
    panel,
    7,
    min_resolution = limits[[3]],
    draws = 4000
  )
  expect_equal(
    strict$summary$probability,
    mean(result$draws$critical_resolution >= limits[[3]])
  )
  expect_equal(
    result$summary$resolution_median,
    stats::median(draws),
    tolerance = 0.05
  )
})

test_that("a seed fixes the draws and leaves the global stream alone", {
  method <- draw_method("new", c(0.15, 0.5))
  run <- function(seed, ...) {
    measure_separation_probability(noisy, method, panel, seed, draws = 100, ...)
  }
  set.seed(5)
  before <- .Random.seed
  first <- run(1)
  expect_identical(.Random.seed, before)
  expect_identical(first, run(1))
  expect_false(identical(first$draws, run(2)$draws))
  # Extra gradients do not change the draws of the others.
  both <- measure_separation_probability(
    noisy,
    list(draw_method("other", 0.3), method),
    panel,
    1,
    draws = 100
  )
  expect_equal(both$draws[both$draws$method_id == "new", ], first$draws)

  fitted_only <- run(1, include_residual = FALSE)
  expect_lt(
    stats::sd(fitted_only$draws$critical_resolution),
    stats::sd(first$draws$critical_resolution)
  )
})

test_that("a lost peak counts as a failure and is reported", {
  # The window ends close to the last peak, so some draws lose it.
  last <- predict(noisy[[3]], draw_method("full", 0.22))$retention_time
  method <- draw_method("short", 0.22, end = last)
  result <- measure_separation_probability(noisy, method, panel, 3, 0.1, 400)
  lost <- result$summary$not_eluted
  expect_gt(lost, 100)
  expect_lt(lost, 300)
  expect_identical(result$summary$passed, 400L - lost)
  expect_identical(sum(is.na(result$draws$critical_resolution)), lost)
  expect_identical(result$summary$resolution_q05, NA_real_)
  expect_equal(result$peaks$eluted_share, c(1, 1, 1 - lost / 400))

  # Nothing leaves this one. The tables keep their columns.
  never <- draw_method("never", 0.02, end = 3)
  empty <- measure_separation_probability(noisy, never, panel, 3, draws = 100)
  expect_identical(empty$summary$probability, 0)
  expect_identical(empty$summary$not_eluted, 100L)
  expect_identical(nrow(empty$pairs), 0L)
  expect_named(empty$pairs, names(result$pairs))
})

test_that("a timing error can bring a late peak back into the window", {
  for (loss in c("minutes", "log")) {
    fits <- lapply(noisy, function(fit) {
      measure_retention_width_fit(measure_retention_fit(
        fit$retention$runs[names(draw_runs("A", 4))],
        draw_scouting,
        loss = loss
      ))
    })
    full <- measure_separation_probability(
      fits,
      draw_method("full", 0.22),
      panel,
      3,
      draws = 1000
    )
    # End the window where only the earliest 5% of draws for "C" are inside.
    end <- full$peaks$time_q05[[3]]
    short <- measure_separation_probability(
      fits,
      draw_method("short", 0.22, end = end),
      panel,
      3,
      draws = 1000
    )
    expect_equal(short$peaks$eluted_share[[3]], 0.05, tolerance = 0.021)
  }
})

test_that("a timing error cannot place a peak before the injection", {
  early <- noisy
  early[[1]]$retention$sigma <- 3
  result <- measure_separation_probability(
    early,
    draw_method("strong", 0.6),
    panel,
    3,
    draws = 400
  )
  expect_gt(result$summary$not_eluted, 50)
  expect_gt(result$peaks$time_q05[[1]], 0)
  expect_identical(
    sum(is.na(result$draws$critical_resolution)),
    result$summary$not_eluted
  )
})

test_that("draws outside the numerical range are counted, not raised", {
  wide <- lapply(c(4, 4.3), function(ln_k0) {
    runs <- draw_runs("A", ln_k0, error = 0.02, spread = 0.1)
    runs$analyte_id <- if (ln_k0 == 4) "A" else "B"
    measure_retention_width_fit(measure_retention_fit(runs, draw_scouting))
  })
  wide[[1]]$retention$covariance[] <- diag(c(1e6, 1))
  for (residual in c(TRUE, FALSE)) {
    result <- measure_separation_probability(
      wide,
      draw_method("ramp", c(0.1, 0.5)),
      c("A", "B"),
      3,
      draws = 200,
      include_residual = residual
    )
    expect_gt(result$summary$failed, 0)
    expect_true(is.finite(result$summary$nominal_resolution))
    expect_lte(
      result$summary$passed + result$summary$failed + result$summary$not_eluted,
      200
    )
  }
})

test_that("each draw refits the plates on the widths it keeps", {
  scale <- log(c(0.02, 0.03, 0.05, 0.08))
  measured <- scale + c(0.3, -0.1, 0.05, -0.05)
  fit <- list(log_multiplier = mean(measured - scale))
  # The second draw loses the row with the largest residual.
  nominal <- cbind(scale, scale + c(NA, 0.01, 0.02, 0.03))
  result <- .separation_width_fit(fit, nominal, measured)
  expect_equal(result$offset[[1]], fit$log_multiplier)
  expect_equal(result$offset[[2]], mean(c(-0.11, 0.03, -0.08)))
  expect_identical(result$floor, c(0, 0))
})

test_that("each draw refits the variance floor", {
  scale <- log(c(0.02, 0.03, 0.05, 0.08, 0.13, 0.2))
  measured <- log(sqrt(exp(2 * scale) + 0.04^2)) +
    0.05 * c(1, -1, 1, -1, -1, 1)
  first <- .retention_fit_floor(exp(scale), exp(measured))
  fit <- list(log_multiplier = first$offset, floor_fwhm = first$floor)
  set.seed(1)
  nominal <- cbind(scale, matrix(rnorm(6 * 60, scale, 0.15), 6))
  nominal[2, 5] <- NA
  # The best floor of this draw is zero.
  nominal <- cbind(nominal, measured)
  result <- .separation_width_fit(fit, nominal, measured)
  for (i in seq_len(ncol(nominal))) {
    kept <- !is.na(nominal[, i])
    expected <- .retention_fit_floor(
      exp(nominal[kept, i]),
      exp(measured[kept])
    )
    expect_equal(result$offset[[i]], expected$offset, tolerance = 1e-6)
    expect_equal(result$floor[[i]], expected$floor, tolerance = 1e-6)
  }

  # The refit reaches the peaks, not only the parameters.
  runs <- noisy[[1]]$retention
  runs$runs$fwhm_min <- sqrt(
    (0.6 * noisy[[1]]$diagnostics$predicted_fwhm)^2 + 0.05^2
  ) *
    exp(0.02 * c(1, -1, 1, 1, -1, -1))
  floored <- measure_retention_width_fit(runs, width_model = "variance-floor")
  expect_gt(floored$floor_fwhm, 0)
  predicted <- measure_separation_probability(
    list(floored, noisy[[2]]),
    draw_method("ramp", c(0.1, 0.5)),
    c("A", "B"),
    1,
    draws = 100
  )
  expect_equal(
    predicted$peaks$fwhm_min[[1]],
    predict(floored, draw_method("ramp", c(0.1, 0.5)))$fwhm_min
  )
  expect_identical(predicted$summary$failed, 0L)
})

test_that("peaks can change places between draws", {
  close <- list(
    draw_fit("late", 4.02, error = 0.05, spread = 0.1),
    draw_fit("early", 4, error = 0.05, spread = 0.1)
  )
  result <- measure_separation_probability(
    close,
    draw_method("new", c(0.15, 0.5)),
    c("late", "early"),
    1,
    draws = 200
  )
  expect_true(all(result$draws$critical_resolution >= 0))
  expect_identical(nrow(result$pairs), 1L)
  expect_identical(result$pairs$limiting_share, 1)
  expect_lt(result$summary$probability, 0.5)
})

test_that("extrapolation is reported without changing the probability", {
  inside <- draw_method("inside", 0.25)
  outside <- draw_method("outside", 0.02, end = 60)
  fits <- without_scatter(exact)
  result <- measure_separation_probability(
    fits,
    list(inside, outside),
    panel,
    1,
    draws = 100
  )
  summary <- result$summary
  expect_identical(summary$n_extrapolated, c(0L, 3L))
  expect_identical(summary$extrapolated_share, c(0, 1))
  expect_identical(summary$probability, c(1, 1))
  single <- measure_predict_separation(fits, outside, panel)
  expect_identical(summary$n_extrapolated[[2]], single$summary$n_extrapolated)
})

test_that("an uncertain clock widens the predicted times", {
  runs <- rbind(
    draw_runs("A", 4, error = 0.003, spread = 0.02),
    draw_runs("B", 4.3, error = 0.003, spread = 0.02),
    draw_runs("C", 4.8, 9, error = 0.003, spread = 0.02)
  )
  clock <- measure_retention_clock_fit(
    runs,
    draw_scouting,
    held_std_error = 0.05
  )
  fits <- lapply(clock$fits, measure_retention_width_fit)
  dwell <- tidy(clock)$estimate[[2]]
  # Early peaks leave close to the hold-up time.
  method <- draw_method("early", 0.6, dwell = dwell)
  run <- function(clock) {
    measure_separation_probability(
      fits,
      method,
      panel,
      1,
      draws = 400,
      clock = clock,
      include_residual = FALSE
    )
  }
  fixed <- run(NULL)
  drawn <- run(clock)
  spread <- function(x) x$peaks$time_q95 - x$peaks$time_q05
  expect_true(all(spread(drawn) > 2 * spread(fixed)))
  expect_equal(
    drawn$summary$nominal_resolution,
    fixed$summary$nominal_resolution
  )
  expect_identical(drawn$settings$clock, tidy(clock))

  # A shift in the clock should act like a refit at the shifted clock.
  moved <- .separation_clock(clock, fits[panel], c(0.5, dwell))
  change <- 0.02
  at <- lapply(draw_scouting, function(x) {
    x$hold_up_time <- 0.5 + change
    x$dwell_time <- dwell
    x
  })
  refit <- measure_retention_fit(
    runs[runs$analyte_id == "B", ],
    at,
    loss = "minutes"
  )
  expect_equal(
    fits$B$retention$coefficients +
      change * moved$sensitivity$B[, "hold_up_time"],
    refit$coefficients,
    tolerance = 1e-3
  )
})

test_that("inputs that do not belong together are refused", {
  method <- draw_method("new", c(0.15, 0.5))
  run <- function(...) {
    args <- list(
      fits = noisy,
      methods = method,
      expected_analytes = panel,
      seed = 1,
      draws = 100
    )
    changed <- list(...)
    args[names(changed)] <- changed
    do.call("measure_separation_probability", args)
  }
  expect_error(run(expected_analytes = c("A", "B")), "exactly one")
  expect_error(run(draws = 10), "draws")
  expect_error(run(seed = 0.5), "seed")
  expect_error(run(min_resolution = 0), "positive")
  expect_error(run(include_residual = NA), "include_residual")
  expect_error(run(clock = 0.5), "measure_retention_clock_fit")
  expect_error(run(methods = draw_method("new", 0.3, hold_up = 0.6)), "timing")

  runs <- rbind(draw_runs("A", 4), draw_runs("B", 4.3), draw_runs("C", 4.8, 9))
  clock <- measure_retention_clock_fit(runs, draw_scouting)
  expect_error(run(clock = clock), "clock\\$fits")
  uncertain <- measure_retention_clock_fit(
    runs,
    draw_scouting,
    held_std_error = 0.2
  )
  fits <- lapply(uncertain$fits, measure_retention_width_fit)
  expect_error(
    run(
      fits = fits,
      clock = uncertain,
      methods = draw_method("new", 0.3, dwell = tidy(uncertain)$estimate[[2]])
    ),
    "too uncertain"
  )
})
