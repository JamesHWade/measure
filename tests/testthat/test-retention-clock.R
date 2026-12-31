clock_method <- function(id, fraction, hold_up = 0.5, dwell = 0.5) {
  program <- measure_gradient_program(
    data.frame(time = c(0, 3, 12), A = 1 - fraction, B = fraction),
    flow_rate = 0.5,
    temperature = 30,
    detector_delay = 0.1,
    column_id = "C18",
    instrument_id = "LC-1",
    method_id = id,
    method_revision = "method-v1"
  )
  measure_retention_method(program, "B", "water-ACN", hold_up, dwell)
}

clock_programs <- list(
  A = c(0.05, 0.3, 0.9),
  B = c(0.1, 0.1, 0.8),
  C = c(0.2, 0.4, 0.6),
  D = c(0.3, 0.3, 0.5),
  E = c(0.1, 0.5, 0.5),
  F = c(0.25, 0.25, 0.9),
  G = c(0.02, 0.2, 0.7),
  H = c(0.35, 0.4, 0.45)
)

clock_methods <- function(
  hold_up = 0.5,
  dwell = 0.5,
  programs = clock_programs
) {
  Map(clock_method, names(programs), programs, hold_up, dwell)
}

clock_runs <- function(truth, coefficients, noise = 0) {
  rows <- lapply(names(coefficients), function(id) {
    x <- coefficients[[id]]
    time <- vapply(
      truth,
      function(method) {
        do.call(
          measure_retention_time,
          c(list(method), as.list(x))
        )$retention_time
      },
      numeric(1)
    )
    data.frame(
      run_id = paste0("run-", names(truth)),
      method_id = names(truth),
      method_revision = "method-v1",
      analyte_id = id,
      source_id = "constructed",
      assignment_revision = "review-1",
      feature_id = paste0(id, "-peak"),
      status = "observed",
      location = unname(time),
      time_unit = "min"
    )
  })
  runs <- dplyr::bind_rows(rows)
  runs$location <- runs$location + noise
  runs
}

linear <- list(first = c(3, 9), second = c(4, 10), third = c(4.5, 8))
curved <- list(first = c(4, 18, 9), second = c(5, 20, 8), third = c(5.5, 17, 7))

test_that("a known dwell time is recovered with ordinary retention fits", {
  runs <- clock_runs(clock_methods(0.5, 0.83), linear)
  clock <- measure_retention_clock_fit(runs, clock_methods())
  expect_s3_class(clock, "measure_retention_clock_fit")
  expect_equal(tidy(clock)$estimate, c(0.5, 0.83), tolerance = 1e-7)
  expect_identical(tidy(clock)$estimated, c(FALSE, TRUE))
  expect_lt(max(tidy(clock)$std_error), 1e-6)

  expect_named(clock$fits, sort(names(linear)))
  coefficients <- tidy(clock, "coefficients")
  expect_equal(
    coefficients$estimate,
    unlist(linear[sort(names(linear))], use.names = FALSE),
    tolerance = 1e-6
  )
  # The fitted methods and fits go straight into a prediction.
  new <- clock_method("new", c(0.1, 0.35, 0.6), 0.5, tidy(clock)$estimate[[2]])
  expect_equal(
    predict(clock$fits$second, new)$retention_time,
    measure_retention_time(new, 4, 10)$retention_time,
    tolerance = 1e-6
  )
  expect_equal(clock$methods$A$dwell_time, 0.83, tolerance = 1e-7)
  expect_identical(clock$methods$A$program, clock_methods()$A$program)
})

test_that("both constants and curvature can be recovered together", {
  runs <- clock_runs(clock_methods(0.62, 0.4), curved)
  clock <- measure_retention_clock_fit(
    runs,
    clock_methods(0.5, 0.7),
    estimate = c("hold_up_time", "dwell_time"),
    model = "quadratic"
  )
  expect_equal(tidy(clock)$estimate, c(0.62, 0.4), tolerance = 1e-4)
  expect_identical(summary(clock)$detector_delay, 0.1)
  expect_identical(summary(clock)$model, "quadratic/1")
  expect_lt(summary(clock)$rmse, 1e-5)
})

test_that("a held constant keeps its value and widens the estimate", {
  runs <- clock_runs(clock_methods(0.5, 0.83), linear)
  runs$location <- runs$location + rep(c(0.02, -0.01, 0.01, -0.02), 6)
  fit <- function(hold_up, error = 0) {
    measure_retention_clock_fit(
      runs,
      clock_methods(hold_up, 0.6),
      held_std_error = error
    )
  }
  plain <- fit(0.5)
  measured <- fit(0.5, 0.03)
  expect_equal(measured$clock$estimate, plain$clock$estimate)
  expect_identical(measured$clock$std_error[[1]], 0.03)

  # Refit at shifted hold-up times to find how far each estimate moves.
  low <- fit(0.499)
  high <- fit(0.501)
  slope <- (high$clock$estimate[[2]] - low$clock$estimate[[2]]) / 0.002
  expect_equal(
    measured$clock$std_error[[2]]^2,
    plain$clock$std_error[[2]]^2 + slope^2 * 0.03^2,
    tolerance = 1e-2
  )
  expect_equal(measured$covariance[1, 2], slope * 0.03^2, tolerance = 1e-2)
})

test_that("sensitivity gives the change in each separate fit", {
  runs <- clock_runs(clock_methods(0.5, 0.83), linear)
  runs$location <- runs$location + rep(c(0.004, -0.002, 0.002, -0.004), 6)
  clock <- measure_retention_clock_fit(runs, clock_methods())
  refit <- function(dwell) {
    rows <- runs[runs$analyte_id == "second", ]
    measure_retention_fit(rows, clock_methods(0.5, dwell), loss = "minutes")
  }
  best <- clock$clock$estimate[[2]]
  expect_equal(
    clock$sensitivity$second[, "dwell_time"],
    (refit(best + 0.001)$coefficients - refit(best - 0.001)$coefficients) /
      0.002,
    tolerance = 1e-2
  )
})

test_that("standard errors match the spread from errors shared by a program", {
  truth <- clock_methods(0.5, 0.83)
  clean <- clock_runs(truth, linear)
  fits <- withr::with_seed(
    20,
    lapply(seq_len(16), function(i) {
      runs <- clean
      shared <- stats::rnorm(length(truth), sd = 0.01)
      runs$location <- runs$location +
        rep(shared, 3) +
        stats::rnorm(nrow(runs), sd = 0.004)
      measure_retention_clock_fit(runs, clock_methods())$clock[2, ]
    })
  )
  fits <- dplyr::bind_rows(fits)
  # One standard error from eight programs is noisy, so compare the typical one.
  ratio <- sqrt(mean(fits$std_error^2)) / stats::sd(fits$estimate)
  expect_gt(ratio, 0.6)
  expect_lt(ratio, 1.7)
  expect_lt(abs(mean(fits$estimate) - 0.83), 0.01)
})

test_that("programs without the needed information are refused", {
  isocratic <- lapply(c(A = 0.2, B = 0.3, C = 0.4, D = 0.5), rep, 3)
  runs <- clock_runs(clock_methods(programs = isocratic), linear)
  expect_error(
    measure_retention_clock_fit(runs, clock_methods(programs = isocratic)),
    "no information on",
    class = "measure_retention_calibration_error"
  )

  # One gradient repeated has no spread of compositions.
  repeated <- rep(clock_programs[1], 4)
  names(repeated) <- LETTERS[1:4]
  runs <- clock_runs(clock_methods(programs = repeated), linear)
  expect_error(
    measure_retention_clock_fit(runs, clock_methods(programs = repeated)),
    class = "measure_retention_calibration_error"
  )
})

test_that("a clock on a limit is not returned", {
  runs <- clock_runs(clock_methods(0.5, 0), linear)
  # Too long a hold-up asks for a negative delay.
  expect_error(
    measure_retention_clock_fit(runs, clock_methods(0.6, 0.3)),
    "zero or less",
    class = "measure_retention_calibration_error"
  )
  # So does a start that already fits, with no delay to find.
  expect_error(
    measure_retention_clock_fit(runs, clock_methods(0.5, 0)),
    "zero or less",
    class = "measure_retention_calibration_error"
  )
  late <- clock_methods(2, 0.3)
  expect_error(
    measure_retention_clock_fit(runs, late),
    "leave every observed peak",
    class = "measure_retention_calibration_error"
  )
})

test_that("copies of a schedule under other method keys are one program", {
  set.seed(4)
  runs <- clock_runs(clock_methods(0.5, 0.83), linear, noise = 0.01)
  clock <- measure_retention_clock_fit(runs, clock_methods())
  copied <- runs
  copied$run_id <- paste0(copied$run_id, "-again")
  copied$method_id <- paste0(copied$method_id, "-again")
  methods <- clock_methods()
  again <- clock_methods(
    programs = rlang::set_names(
      clock_programs,
      paste0(names(clock_programs), "-again")
    )
  )
  twice <- measure_retention_clock_fit(
    dplyr::bind_rows(runs, copied),
    c(methods, again)
  )
  expect_equal(
    twice$clock$estimate,
    clock$clock$estimate,
    tolerance = 1e-6
  )
  # Doubling the rows changes only the leverage of each program.
  expect_equal(
    twice$clock$std_error[[2]],
    clock$clock$std_error[[2]],
    tolerance = 1e-4
  )
})

test_that("a quadratic clock fit does not need an admissible linear fit", {
  # Retention rises with solvent strength over most of these programs.
  coefficients <- c(linear, list(rising = c(0.2, 0.5, 3)))
  names(coefficients$rising) <- c("ln_k0", "slope", "curvature")
  runs <- clock_runs(clock_methods(0.5, 0.83), coefficients)
  rising <- runs[runs$analyte_id == "rising", ]
  expect_error(
    measure_retention_fit(rising, clock_methods(), loss = "minutes"),
    class = "measure_retention_calibration_error"
  )
  clock <- measure_retention_clock_fit(
    runs,
    clock_methods(),
    model = "quadratic"
  )
  expect_equal(clock$clock$estimate[[2]], 0.83, tolerance = 1e-5)
  expect_equal(
    clock$fits$rising$coefficients,
    coefficients$rising,
    tolerance = 1e-4
  )
})

test_that("a fit that cannot settle names the analyte responsible", {
  truth <- clock_methods(0.5, 0.83)
  runs <- clock_runs(truth, linear)
  # Its best quadratic slope is negative, which the limits rule out.
  few <- truth[c("A", "B", "D", "H")]
  thin <- clock_runs(few, list(thin = linear[[1]]))
  thin$location <- .retention_batch(
    .retention_batch_grid(.retention_profiles(few)),
    1:4,
    matrix(c(0, -1, -8), 4, 3, byrow = TRUE),
    rep(0.5, 4),
    rep(0.83, 4)
  )$time
  expect_error(
    measure_retention_clock_fit(
      dplyr::bind_rows(runs, thin),
      clock_methods(),
      model = "quadratic"
    ),
    "do not determine the retention of \"thin\". Add programs, or leave it out",
    class = "measure_retention_calibration_error"
  )
})

test_that("unobserved runs stay in the evidence and carry no weight", {
  runs <- clock_runs(clock_methods(0.5, 0.83), linear)
  lost <- runs$analyte_id == "first" & runs$method_id == "B"
  runs$status[lost] <- "censored"
  runs$location[lost] <- NA_real_
  runs$feature_id[lost] <- NA_character_
  clock <- measure_retention_clock_fit(runs, clock_methods())
  evidence <- tidy(clock, "runs")
  expect_identical(nrow(evidence), nrow(runs))
  expect_identical(sum(evidence$used), nrow(runs) - 1L)
  expect_identical(summary(clock)$observed, nrow(runs) - 1L)
  expect_identical(summary(clock)$runs, 8L)
  expect_equal(clock$clock$estimate[[2]], 0.83, tolerance = 1e-7)
})

test_that("clock inputs are checked", {
  methods <- clock_methods()
  runs <- clock_runs(methods, linear)
  expect_error(
    measure_retention_clock_fit(runs, methods, estimate = "detector_delay"),
    "must be one of"
  )
  expect_error(
    measure_retention_clock_fit(
      runs,
      methods,
      estimate = c("hold_up_time", "dwell_time"),
      held_std_error = 0.1
    ),
    "Both are estimated"
  )
  expect_error(
    measure_retention_clock_fit(runs, methods, held_std_error = -1),
    "held_std_error"
  )
  expect_error(
    measure_retention_clock_fit(runs, methods[-1]),
    "Match all methods"
  )
  runs$time_unit <- "s"
  expect_error(measure_retention_clock_fit(runs, methods), "minutes")
})

test_that("the printed clock names what was held", {
  runs <- clock_runs(clock_methods(0.5, 0.83), linear)
  clock <- measure_retention_clock_fit(runs, clock_methods())
  output <- paste(capture.output(print(clock)), collapse = "\n")
  expect_match(output, "hold_up_time: 0.5 min (held", fixed = TRUE)
  expect_match(output, "dwell_time: 0.83 min (estimated", fixed = TRUE)
})
