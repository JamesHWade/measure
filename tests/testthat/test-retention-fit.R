scout_lss <- function(id, b, end = 15, revision = "v1") {
  program <- measure_gradient_program(
    data.frame(time = c(0, end), A = 1 - b, B = b),
    flow_rate = 0.5,
    temperature = 30,
    detector_delay = 0.125,
    column_id = "C18",
    instrument_id = "LC-1",
    method_id = id,
    method_revision = revision
  )
  measure_retention_method(program, "B", "water-ACN", 0.5, 0.25)
}

scouting_lss <- function() {
  b <- c(0.2, 0.3, 0.4, 0.5)
  observations <- tibble::tibble(
    run_id = paste0("run-", 1:4),
    method_id = LETTERS[1:4],
    method_revision = "v1",
    analyte_id = "target",
    assignment_revision = "manual-1",
    source_id = "constructed",
    feature_id = paste0("f", 4:1),
    location = 0.625 + 0.5 * exp(4 - 8 * b + c(0.02, -0.04, 0.03, -0.01)),
    time_unit = "min",
    status = "observed"
  )
  list(
    observations = observations,
    methods = Map(scout_lss, observations$method_id, b)
  )
}

test_that("isocratic fit and uncertainty agree with least squares", {
  input <- scouting_lss()
  fit <- measure_retention_fit(input$observations, rev(input$methods))
  b <- c(0.2, 0.3, 0.4, 0.5)
  log_k <- log((input$observations$location - 0.625) / 0.5)
  oracle <- stats::lm(log_k ~ I(-b))
  expect_equal(tidy(fit)$estimate, unname(coef(oracle)), tolerance = 1e-7)
  expect_equal(
    tidy(fit)$std.error,
    unname(sqrt(diag(vcov(oracle)))),
    tolerance = 1e-7
  )
  expect_equal(unname(fit$covariance), unname(vcov(oracle)), tolerance = 1e-8)
  expect_equal(summary(fit)$sigma, summary(oracle)$sigma)
  expect_identical(summary(fit)$df, 2L)
  expect_output(print(fit), "4 of 4")
  runs <- tidy(fit, "runs")
  expect_identical(runs[names(input$observations)], input$observations)
  expect_equal(runs$log_residual, unname(residuals(oracle)), tolerance = 1e-6)
  expect_equal(runs$predicted, 0.625 + 0.5 * exp(unname(fitted(oracle))))
  expect_equal(runs$residual, runs$location - runs$predicted)

  test_b <- c(0.35, 0.6)
  pred <- predict(fit, Map(scout_lss, c("inside", "outside"), test_b))
  independent <- predict(
    oracle,
    newdata = data.frame(b = test_b),
    se.fit = TRUE
  )
  expected <- 0.5 * exp(unname(independent$fit))
  expect_equal(pred$retention_time, 0.625 + expected, tolerance = 1e-7)
  expect_equal(
    pred$std_error,
    expected * unname(independent$se.fit),
    tolerance = 1e-7
  )
  expect_identical(pred$extrapolated, c(FALSE, TRUE))
})

test_that("missing and censored runs stay visible without moving a fit", {
  input <- scouting_lss()
  extra <- input$observations
  extra$run_id <- paste0("extra-", 1:4)
  extra$status <- c("missing", "unresolved", "failed", "censored")
  extra$location <- NA_real_
  extra$feature_id <- NA_character_
  extra$method_id[4] <- "short"
  methods <- c(input$methods, list(scout_lss("short", 0.2, 1)))
  obs <- dplyr::bind_rows(extra, input$observations)
  fit <- measure_retention_fit(obs, methods, fit_revision = "review-2")
  baseline <- do.call(measure_retention_fit, input)
  expect_identical(tidy(fit), tidy(baseline))
  expect_identical(summary(fit)$excluded, 4L)
  runs <- tidy(fit, "runs")
  expect_identical(runs$used, obs$status == "observed")
  expect_identical(runs$status, obs$status)
  expect_identical(runs$prediction_status[4], "not_eluted")
  expect_equal(runs$window_end[4], 1)
  expect_identical(runs$log_residual[1:4], rep(NA_real_, 4))
  expect_identical(runs$residual[1:4], rep(NA_real_, 4))

  late <- predict(fit, methods[[5]])
  expect_identical(late$fit_revision, "review-2")
  expect_identical(late$extrapolated, NA)
  expect_identical(late$std_error, NA_real_)
  expect_identical(late$retention_time, NA_real_)
  expect_identical(late$window_end, 1)
})

test_that("mixed scouting gradients predict an independent ramp after serialization", {
  # Invert the exponential integral for a linear ramp with a leading hold.
  known_time <- function(initial, final, end = 15) {
    rate <- 8 * (final - initial) / end
    remaining <- 0.5 * exp(4 - 8 * initial) - 0.25
    0.625 + 0.25 + log1p(rate * remaining) / rate
  }
  input <- scouting_lss()
  initial <- c(0.02, 0.1, 0.2, 0.3)
  final <- c(0.8, 0.6, 0.9, 0.5)
  input$observations$location <- known_time(initial, final)
  methods <- Map(
    function(id, a, b) scout_lss(id, c(a, b)),
    LETTERS[1:4],
    initial,
    final
  )
  fit <- measure_retention_fit(input$observations, methods)
  expect_equal(tidy(fit)$estimate, c(4, 8), tolerance = 1e-7)
  path <- withr::local_tempfile()
  saveRDS(fit, path)
  target <- scout_lss("E", c(0.12, 0.94), end = 8)
  pred <- predict(readRDS(path), target)
  expect_identical(pred, predict(fit, target))
  expect_equal(pred$retention_time, known_time(0.12, 0.94, 8), tolerance = 1e-7)
})

test_that("method IDs, revisions and the physical system constrain transfer", {
  input <- scouting_lss()
  fit <- do.call(measure_retention_fit, input)
  expect_snapshot(error = TRUE, predict(fit, scout_lss("A", 0.3)))
  changed <- scout_lss("A", 0.3, revision = "v2")
  expect_identical(predict(fit, changed)$method_revision, "v2")
  expect_snapshot(error = TRUE, predict(fit, list(changed, changed)))
  for (field in c(
    "hold_up_time",
    "dwell_time",
    "mobile_phase_id",
    "strong_solvent"
  )) {
    incompatible <- changed
    incompatible[[field]] <- switch(
      field,
      strong_solvent = "A",
      mobile_phase_id = "new-pH",
      0.75
    )
    expect_error(predict(fit, incompatible), "Keep the LC system")
  }
  for (field in c("instrument_id", "column_id", "temperature", "detector_id")) {
    incompatible <- changed
    incompatible$program$metadata[[field]] <- if (field == "temperature") {
      35
    } else {
      "other"
    }
    expect_error(predict(fit, incompatible), "Keep the LC system")
  }
  changed$program$schedule$flow_rate <- 0.9
  expect_snapshot(error = TRUE, predict(fit, changed))
  input$methods[[4]]$program$resources$detector_delay <- 0.2
  expect_snapshot(
    error = TRUE,
    measure_retention_fit(input$observations, input$methods)
  )
})

test_that("observations cannot masquerade as a different run or peak", {
  input <- scouting_lss()
  fit_with <- function(...) {
    runs <- dplyr::mutate(input$observations, ...)
    measure_retention_fit(runs, input$methods)
  }
  expect_snapshot(error = TRUE, fit_with(run_id = "repeated"))
  expect_snapshot(error = TRUE, fit_with(analyte_id = run_id))
  expect_snapshot(error = TRUE, fit_with(method_revision = "v2"))
  expect_snapshot(error = TRUE, fit_with(source_id = " "))
  expect_snapshot(error = TRUE, fit_with(assignment_revision = NA_character_))
  expect_snapshot(error = TRUE, fit_with(time_unit = "s"))
  expect_snapshot(error = TRUE, fit_with(location = 0.625))
  expect_snapshot(error = TRUE, fit_with(location = 15.1))
  expect_snapshot(error = TRUE, fit_with(status = "unresolved"))
  expect_snapshot(
    error = TRUE,
    fit_with(
      status = "missing",
      location = NA_real_,
      feature_id = NA_character_
    )
  )
})

test_that("replicate scatter alone cannot identify a slope", {
  b <- c(0.35173918, 0.94248395, 0.35385666, 0.01626550, 0.04261855)
  same_ramp <- function(id) {
    program <- measure_gradient_program(
      data.frame(time = c(0, 1, 2, 3, 6), A = 1 - b, B = b),
      flow_rate = 0.5,
      temperature = 30,
      instrument_id = "LC-1",
      column_id = "C",
      method_id = id,
      method_revision = "v1"
    )
    measure_retention_method(program, "B", "water-ACN", 0.5, 0)
  }
  runs <- scouting_lss()$observations
  runs$location <- c(1.302831, 1.332680, 1.631354, 3.548040)
  methods <- lapply(runs$method_id, same_ramp)
  expect_error(
    measure_retention_fit(runs, methods, c(0, 20)),
    "distinct effective"
  )
})

test_that("coefficient uncertainty propagates through a gradient crossing", {
  fit <- do.call(measure_retention_fit, scouting_lss())
  method <- scout_lss("new", c(0.12, 0.94), end = 8)
  time <- function(theta) {
    measure_retention_time(method, theta[[1]], theta[[2]])$retention_time
  }
  derivative <- apply(diag(2) * 1e-5, 1, function(h) {
    (time(fit$coefficients + h) - time(fit$coefficients - h)) / 2e-5
  })
  variance <- drop(derivative %*% fit$covariance %*% derivative)
  expect_equal(predict(fit, method)$std_error, sqrt(variance), tolerance = 1e-7)
  method$program$metadata$temperature <- NULL
  method$assume_constant_temperature <- TRUE
  expect_error(predict(fit, method), "Keep the LC system")
})

test_that("quadratic isocratic fits and standard errors match polynomial regression", {
  input <- scouting_lss()
  b <- c(0.2, 0.3, 0.4, 0.5)
  y <- 3.5 - 9 * b + 4 * b^2 + c(0.01, -0.03, 0.03, -0.01)
  input$observations$location <- 0.625 + 0.5 * exp(y)
  model <- stats::lm(y ~ I(-b) + I(b^2))
  fit <- measure_retention_fit(
    input$observations,
    rev(input$methods),
    model = "quadratic"
  )
  expect_identical(fit$model, "quadratic/1")
  expect_identical(summary(fit)$df, 1L)
  expect_output(print(fit), "curvature")
  expect_identical(tidy(fit)$term, c("ln_k0", "slope", "curvature"))
  expect_equal(tidy(fit)$estimate, unname(coef(model)), tolerance = 1e-6)
  expect_equal(unname(fit$covariance), unname(vcov(model)), tolerance = 1e-6)
  expect_equal(
    fit$runs$log_residual,
    unname(residuals(model)),
    tolerance = 1e-6
  )

  test <- c(0.3, 0.35, 0.6)
  oracle <- predict(model, data.frame(b = test), se.fit = TRUE)
  adjusted <- 0.5 * exp(unname(oracle$fit))
  new <- Map(scout_lss, c("repeat", "middle", "high"), test)
  pred <- predict(fit, new)
  expect_equal(pred$retention_time, 0.625 + adjusted, tolerance = 1e-7)
  expect_equal(
    pred$std_error,
    adjusted * unname(oracle$se.fit),
    tolerance = 1e-6
  )
  expect_equal(pred$effective_square, test^2)
  expect_identical(pred$extrapolated, c(FALSE, FALSE, TRUE))
  # A new isocratic point lies on the parabola, outside the training chord.
  expect_identical(pred$outside_hull, c(FALSE, TRUE, TRUE))
  expect_false(any(pred$increasing_k))
  expect_identical(predict(unserialize(serialize(fit, NULL)), new), pred)
  late <- predict(fit, scout_lss("short", 0.2, 1))
  expect_identical(late$status, "not_eluted")
  expect_true(all(is.na(late[c(
    "retention_time",
    "std_error",
    "effective_square",
    "extrapolated",
    "outside_hull",
    "increasing_k"
  )])))

  fit$coefficients <- fit$coefficients[1:2]
  expect_error(predict(fit, new), "coefficients")
})

test_that("quadratic fits need more than repeated measurements on two programs", {
  input <- scouting_lss()
  expect_error(
    measure_retention_fit(
      input$observations[1:3, ],
      input$methods[1:3],
      model = "quadratic"
    ),
    "four observed"
  )
  # Noise in repeated gradient times changes the observed exposures.
  # There can still be only two fitted crossings.
  input$observations$method_id <- rep(c("A", "B"), each = 2L)
  methods <- list(scout_lss("A", c(0.1, 0.8)), scout_lss("B", c(0.4, 0.9)))
  times <- vapply(
    methods,
    function(method) {
      measure_retention_time(method, 4, 8, curvature = 2)$retention_time
    },
    numeric(1)
  )
  input$observations$location <- rep(times, each = 2L) + c(0, 0.001, 0, -0.002)
  expect_error(
    measure_retention_fit(input$observations, methods, model = "quadratic"),
    class = "measure_retention_calibration_error"
  )
})

test_that("quadratic prediction propagates all three sensitivities on ramps", {
  input <- scouting_lss()
  fit <- measure_retention_fit(
    input$observations,
    input$methods,
    model = "quadratic"
  )
  gradient <- scout_lss("ramp", c(0.15, 0.85))
  time <- function(theta) {
    measure_retention_time(
      gradient,
      theta[[1]],
      theta[[2]],
      theta[[3]]
    )$retention_time
  }
  derivative <- vapply(
    seq_along(fit$coefficients),
    function(i) {
      step <- diag(3)[, i] * 1e-5
      (time(fit$coefficients + step) - time(fit$coefficients - step)) / 2e-5
    },
    numeric(1)
  )
  se <- sqrt(drop(derivative %*% fit$covariance %*% derivative))
  expect_equal(predict(fit, gradient)$std_error, se, tolerance = 1e-5)
})

test_that("minute fits estimate detector-time noise and keep both residual scales", {
  input <- scouting_lss()
  obs <- input$observations
  b <- seq(0.2, 0.5, by = 0.1)
  fit <- measure_retention_fit(obs, input$methods, loss = "minutes")
  reference <- stats::nls(
    y ~ 0.625 + 0.5 * exp(a - s * b),
    data = data.frame(y = obs$location, b = b),
    start = list(a = 4, s = 8),
    control = stats::nls.control(tol = 1e-8)
  )
  expect_equal(tidy(fit)$estimate, unname(coef(reference)), tolerance = 1e-6)
  expect_equal(
    unname(fit$covariance),
    unname(vcov(reference)),
    tolerance = 1e-5
  )
  expect_equal(fit$sigma, stats::sigma(reference), tolerance = 1e-6)
  expect_identical(summary(fit)$loss, "minutes")
  expect_identical(predict(fit, input$methods[[1]])$loss, "minutes")
  expect_equal(
    fit$runs$log_residual,
    log((obs$location - 0.625) / (fit$runs$predicted - 0.625))
  )
  expect_equal(
    fit$runs$residual,
    as.numeric(residuals(reference)),
    tolerance = 1e-6
  )
  legacy <- do.call(measure_retention_fit, input)
  original <- predict(legacy, input$methods)
  legacy$loss <- NULL
  expect_identical(predict(legacy, input$methods), original)
  expect_identical(summary(legacy)$loss, "log")
})
