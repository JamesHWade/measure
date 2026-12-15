timing_method <- function(
  id,
  fraction,
  hold_up_time = 0.8,
  dwell_time = 1.5
) {
  program <- measure_gradient_program(
    data.frame(
      time = c(0, 10),
      A = c(1 - fraction, 0.8 - fraction),
      B = c(fraction, 0.2 + fraction)
    ),
    flow_rate = 0.5,
    temperature = 30,
    detector_delay = 0.125,
    column_id = "C18",
    instrument_id = "LC-1",
    method_id = id,
    method_revision = "method-v1"
  )
  measure_retention_method(
    program,
    "B",
    "water-ACN",
    hold_up_time,
    dwell_time
  )
}

timing_methods <- function(hold_up_time = 0.8, dwell_time = 1.5) {
  fractions <- c(0.1, 0.2, 0.2, 0.4, 0.5, 0.5)
  Map(
    function(id, fraction) {
      timing_method(id, fraction, hold_up_time, dwell_time)
    },
    paste0("M", seq_along(fractions)),
    fractions
  )
}

timing_fixture <- function() {
  truth_methods <- timing_methods(0.5, 0.25)
  method_ids <- paste0("M", seq_along(truth_methods))
  run_ids <- paste0("run-", seq_along(truth_methods))
  fold_ids <- rep(c("fold-a", "fold-b"), each = 3L)
  make_observations <- function(analyte_id, ln_k0) {
    tibble::tibble(
      run_id = run_ids,
      method_id = method_ids,
      method_revision = "method-v1",
      analyte_id = analyte_id,
      source_id = "constructed",
      assignment_revision = "review-1",
      feature_id = paste0(analyte_id, "-", run_ids),
      status = "observed",
      location = vapply(
        truth_methods,
        function(method) {
          measure_retention_time(method, ln_k0, 8)$retention_time
        },
        numeric(1)
      ),
      time_unit = "min",
      fold_id = fold_ids
    )
  }
  observed <- dplyr::bind_rows(
    make_observations("A", 4),
    make_observations("B", 4.4)
  )
  censored <- observed[1, ]
  censored$run_id <- "run-7"
  censored$method_id <- "M6"
  censored$feature_id <- NA_character_
  censored$status <- "censored"
  censored$location <- NA_real_
  censored$fold_id <- "fold-b"
  list(
    observations = dplyr::bind_rows(observed, censored),
    methods = timing_methods(),
    truth_methods = truth_methods
  )
}

test_that("timing preserves every row and withholds incomplete scores", {
  input <- timing_fixture()
  candidates <- tibble::tibble(
    candidate_id = c("late", "reference", "impossible", "underflow"),
    hold_up_time = c(0.5, 0.5, 3, 0.5),
    dwell_time = c(8, 0.25, 0.25, 1e-320)
  )
  runs <- input$observations
  result <- measure_retention_timing(runs, rev(input$methods), candidates)
  scores <- summary(result)
  expect_identical(tidy(result), scores)
  expect_identical(scores$candidate_id, candidates$candidate_id)
  expect_equal(scores$detector_delay, rep(0.125, 4))
  expect_equal(scores$observed, rep(12L, 4L))
  expect_identical(scores$compared[[2]], 12L)
  expect_lt(scores$mae[[2]], 1e-6)
  expect_true(all(scores$compared[-2] < scores$observed[-2]))
  expect_true(all(is.na(scores$mae[-2])))
  expect_identical(scores$status == "complete", !is.na(scores$mae))
  expect_identical(result$methods, rev(input$methods))

  rows <- tidy(result, "predictions")
  expect_identical(
    rows$candidate_id,
    rep(candidates$candidate_id, each = nrow(runs))
  )
  expect_identical(rows[names(runs)], runs[rep(seq_len(nrow(runs)), 4), ])
  expect_equal(rows$residual, rows$location - rows$predicted)
  expect_true(all(is.na(rows$residual[rows$status == "censored"])))
  status <- rows$prediction_status
  expect_true(any(status[rows$candidate_id == "late"] == "not_eluted"))
  expect_true(all(status[rows$candidate_id == "reference"] == "eluted"))
  expect_true(any(status[rows$candidate_id == "impossible"] == "fit_failed"))
  expect_true(any(
    status[rows$candidate_id == "underflow"] == "numerical_error"
  ))
  expect_identical(is.na(rows$predicted), status != "eluted")
  failed <- status %in% c("fit_failed", "numerical_error")
  expect_identical(!is.na(rows$problem), failed)
  expect_true(all(nzchar(rows$problem[failed])))
})

test_that("changing a held-out time cannot change its own prediction", {
  input <- timing_fixture()
  runs <- input$observations
  candidate <- data.frame(
    candidate_id = "ref",
    hold_up_time = 0.5,
    dwell_time = 0.25
  )
  evaluate <- function(x) measure_retention_timing(x, input$methods, candidate)
  baseline <- tidy(evaluate(runs), "predictions")
  runs$location[[1]] <- runs$location[[1]] + 0.4
  result <- evaluate(runs)
  rows <- tidy(result, "predictions")
  unchanged <- runs$fold_id == "fold-a" | runs$analyte_id == "B"
  expect_equal(rows$predicted[unchanged], baseline$predicted[unchanged])
  expect_equal(rows$residual[[1]] - baseline$residual[[1]], 0.4)

  # Manually train on fold A for target A and check the other fold.
  fit <- measure_retention_fit(runs[1:3, ], input$truth_methods[1:3])
  expected <- predict(fit, input$truth_methods[4:6])
  expect_equal(rows$predicted[4:6], expected$retention_time)
  expect_equal(rows$predicted[[13]], rows$predicted[[6]])
  expect_equal(
    tidy(result)$mae,
    mean(abs(rows$residual[runs$status == "observed"]))
  )
})

test_that("timing keeps runs and exact programs together across analytes", {
  input <- timing_fixture()
  cases <- data.frame(
    candidate_id = c("a", "b"),
    hold_up_time = 0.5,
    dwell_time = c(0.25, 0)
  )
  check <- function(
    runs = input$observations,
    methods = input$methods,
    grid = cases
  ) {
    measure_retention_timing(runs, methods, grid)
  }
  expect_error(check(methods = input$methods[-1]), "Match")
  changed <- input$methods
  changed[[1]]$program$resources$detector_delay <- 0.25
  expect_error(check(methods = changed), "timing")
  runs <- input$observations
  bad <- runs
  bad$fold_id[[1]] <- "fold-b"
  expect_error(check(bad), "program in one fold")
  bad <- runs
  bad$method_id[[1]] <- "M2"
  expect_error(check(bad), "method per run")
  bad <- runs
  bad$fold_id[bad$method_id == "M3"] <- "fold-b"
  expect_error(check(bad), "program in one fold")
  expect_error(check(transform(runs, fold_id = "one")), "at least two")
  expect_error(
    check(grid = transform(cases, candidate_id = "a")),
    "candidate_id"
  )
  expect_error(check(grid = transform(cases, hold_up_time = 0)), "hold_up_time")
  expect_error(check(grid = transform(cases, dwell_time = -1)), "dwell_time")
  expect_error(check(grid = transform(cases, dwell_time = 0)), "distinct")
})

test_that("grouped predictions refit the specified law and loss on training rows alone", {
  methods <- Map(
    function(id, b) timing_method(id, b, 0.5, 0.25),
    paste0("g", 1:10),
    seq(0.1, 0.55, by = 0.05)
  )
  runs <- timing_fixture()$observations[rep(1L, 10), ]
  runs$method_id <- paste0("g", 1:10)
  runs$run_id <- paste0("run", 1:10)
  runs$fold_id <- rep(c("odd", "even"), 5)
  runs$location <- vapply(
    methods,
    function(m) {
      measure_retention_time(m, 3, 8, curvature = 3)$retention_time
    },
    numeric(1)
  ) +
    rep(c(0.001, -0.002, 0.003, -0.001, 0.002), 2)
  clock <- data.frame(
    candidate_id = "clock",
    hold_up_time = 0.5,
    dwell_time = 0.25
  )
  result <- measure_retention_timing(
    runs,
    methods,
    clock,
    "quadratic",
    "minutes"
  )
  pred <- tidy(result, "predictions")
  expect_identical(summary(result)$model, "quadratic/1")
  expect_identical(summary(result)$loss, "minutes")
  expect_identical(summary(result)$status, "complete")
  expect_equal(summary(result)$mae, mean(abs(pred$residual)))
  train <- runs$fold_id == "odd"
  fit <- measure_retention_fit(
    runs[train, ],
    methods[train],
    model = "quadratic",
    loss = "minutes"
  )
  expect_equal(
    pred$predicted[!train],
    predict(fit, methods[!train])$retention_time
  )
  pilot <- measure_retention_fit(
    runs[train, ],
    methods[train],
    model = "quadratic"
  )
  expect_gt(
    max(abs(
      pred$predicted[!train] - predict(pilot, methods[!train])$retention_time
    )),
    1e-6
  )

  small <- timing_fixture()
  failed <- measure_retention_timing(
    small$observations,
    small$methods,
    clock,
    model = "quadratic"
  )
  expect_identical(summary(failed)$status, "incomplete")
  expect_true(is.na(summary(failed)$mae))
  expect_true(all(
    tidy(failed, "predictions")$prediction_status == "fit_failed"
  ))
  expect_error(
    measure_retention_timing(runs, methods, clock, loss = "bad"),
    "loss"
  )
})
