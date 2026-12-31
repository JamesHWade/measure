#' Fit an LC retention model to scouting runs
#'
#' Estimate one analyte's retention from isocratic or gradient runs on one
#' LC system. Keep the measured times, method revisions and all unsuccessful
#' runs for review. Supply only training runs. Use `predict()` with a separate
#' [measure_retention_method()] to evaluate a held-out program.
#'
#' @param observations A data frame with one row per run for one analyte.
#'   Supply these columns:
#'   * `run_id` (unique), `analyte_id`, `source_id`, `assignment_revision`,
#'     `method_id` and `method_revision` are nonempty character identifiers.
#'     The assignment revision identifies the evidence for linking a peak
#'     to the analyte. Preserve the original peak's `feature_id`.
#'   * `status` is `"observed"`, `"missing"`, `"unresolved"`, `"failed"` or
#'     `"censored"` (known only to be beyond the acquisition window).
#'   * `location` is the measured detector time, with `time_unit = "min"`.
#'     For every unobserved time set `location` and `feature_id` to typed
#'     missing values (`NA_real_` and `NA_character_`).
#' @param methods List of [measure_retention_method()] objects, one per
#'   distinct method ID and revision in `observations`. Order is immaterial.
#'   All must share the same column, instrument, detector, temperature,
#'   phases, flow and timing constants.
#' @param slope_bounds Increasing pair within `[0, 100]` for the solvent
#'   strength coefficient. A solution on a bound is rejected.
#' @param fit_revision Identifier for this fit. Change it when refitting
#'   after a correction or a new set of runs.
#' @param model Retention law. Use `"lss"` for linear solvent strength or
#'   `"quadratic"` to also estimate curvature. See [measure_retention_time()]
#'   for the equations and coefficient conventions.
#' @param loss Fit squared log transport residuals (`"log"`, the default)
#'   or squared differences between measured and predicted detector
#'   times (`"minutes"`).
#' @param object,x A `measure_retention_fit`.
#' @param newdata A [measure_retention_method()] or list of such methods.
#'   Give a changed program a new ID or revision.
#' @param type Return estimates with standard errors (`"coefficients"`)
#'   or one row of evidence per input run (`"runs"`).
#' @param ... Reserved for future use.
#'
#' @details
#' LSS requires at least three observed times. A quadratic fit needs at
#' least four. The fit checks sensitivity to the coefficients at observed
#' and predicted training peaks. Only observed times contribute to
#' estimation. Censored runs supply no exact time and are
#' excluded, so substantial censoring can bias the estimate. No run is
#' silently replaced by its window endpoint or by zero.
#'
#' With `loss = "log"`, subtract the column and detector transit times
#' from each observed time to obtain \eqn{z_i}. For LSS, minimize the
#' sum of squared residuals
#' \deqn{r_i = \ln(\int_0^{z_i}\exp(S \phi_i(u))\,du / t_0) - \ln k_0.}
#' See [measure_retention_time()] for the gradient clock and model. This
#' gives equal weight to log transport residuals, not to errors in minutes.
#' For isocratic runs this reduces to linear regression of log retention
#' factor on strong solvent fraction. The intercept is profiled out at each
#' slope. A grid of 1,001 slopes brackets local minima for refinement.
#' This finite search can miss a narrow minimum. Competing minima within
#' `1e-6 * max(1, loss)` and optima within `max(1e-6, 1e-4 * span)` of a
#' slope bound are rejected. Both the observed and fitted effective fractions
#' must span at least 0.00001. These are numerical safeguards. Inspect the
#' reported condition number and uncertainty before using the result.
#'
#' For a quadratic fit replace \eqn{S \phi} inside the exponential by
#' \eqn{S \phi - C \phi^2}. Profile out the intercept and optimize slope
#' and curvature jointly from a three-by-three grid of starting points.
#' A curvature within 0.01 of either limit in `[-50, 50]` is rejected.
#' A fit can fail if the best solution is on a
#' bound, competing solutions give similar errors or the residual Jacobian
#' has condition number above `1e8`. Two programs alone cannot identify
#' three coefficients. Even a successful local search can miss a better
#' solution. Check coefficient uncertainty and predictions on new programs.
#'
#' With `loss = "minutes"`, start at the corresponding log fit. Take
#' Gauss-Newton steps with a line search, solving for detector time on
#' every observed training program. This is a local fit. It requires a
#' successful log fit with every observed peak predicted inside its window.
#' A trial that loses a crossing is rejected. A censored prediction on a
#' new method is still returned as `not_eluted`.
#'
#' `sigma` is the residual standard deviation on the chosen loss scale.
#' Standard errors assume independent residuals of common variance on
#' that scale.
#' The local covariance uses the residual Jacobian with `n - p` degrees of
#' freedom for `p` fitted coefficients. Prediction `std_error` propagates
#' coefficient uncertainty to the mean time via the delta method. It excludes
#' variation in a new run, model error and uncertainty in the timing constants.
#'
#' `effective_fraction` averages the inlet fraction up to the adjusted time,
#' weighting by the reciprocal retention factor. `extrapolated` flags a
#' predicted average beyond the range at the observed training peaks.
#' This check cannot establish
#' applicability to a new gradient shape. Censored predictions have neither
#' an estimated peak time nor a support flag.
#'
#' For quadratic fits, `effective_square` is the weighted mean of
#' \eqn{\phi^2}. The two moments determine the local sensitivity to slope
#' and curvature. `outside_hull` flags a combination outside the convex hull
#' of the observed training moments. Even an intermediate isocratic fraction
#' can have this flag, since a point on a parabola lies outside the chord
#' between neighboring points. Inspect it alongside `extrapolated` and
#' `increasing_k` when assessing a new gradient.
#'
#' @return `measure_retention_fit()` returns a `measure_retention_fit` with
#'   coefficients, covariance, methods, run diagnostics and fit settings.
#'   `tidy(fit, "runs")` retains the signed log residual and the measured
#'   minus predicted time in minutes where both are available. `summary()`
#'   reports fit diagnostics. `predict()` returns a tibble with one row per
#'   requested method in input order, including the acquisition limit,
#'   model status, time and standard error in minutes.
#'
#' @seealso
#' Use [measure_retention_width_fit()] to add peak widths to a retention
#' fit. For an example that follows seven compounds from scouting runs to
#' a new gradient, see `vignette("lc-separation")`.
#'
#' @examples
#' scout <- function(id, b) {
#'   program <- measure_gradient_program(
#'     data.frame(time = c(0, 15), A = 1 - b, B = b),
#'     flow_rate = 0.5, temperature = 30,
#'     column_id = "C18-1", instrument_id = "LC-1", method_id = id
#'   )
#'   measure_retention_method(program, "B", "water-ACN", 0.5, 0.2)
#' }
#' runs <- data.frame(
#'   run_id = paste0("r", 1:4), method_id = LETTERS[1:4],
#'   method_revision = "method-v1", source_id = "constructed",
#'   analyte_id = "target", feature_id = "peak-1", assignment_revision = "v1",
#'   status = "observed", location = c(6.02, 2.95, 1.63, 0.99), time_unit = "min"
#' )
#' methods <- Map(scout, runs$method_id, c(0.2, 0.3, 0.4, 0.5))
#' fit <- measure_retention_fit(runs, methods)
#' tidy(fit)
#' tidy(fit, "runs")
#' predict(fit, scout("gradient", c(0.1, 0.8)))
#' curved <- measure_retention_fit(runs, methods, model = "quadratic")
#' tidy(curved)
#' direct <- measure_retention_fit(runs, methods, loss = "minutes")
#' summary(direct)
#' @export
measure_retention_fit <- function(
  observations,
  methods,
  slope_bounds = c(0, 100),
  fit_revision = "fit-v1",
  model = c("lss", "quadratic"),
  loss = c("log", "minutes")
) {
  model <- rlang::arg_match(model)
  loss <- rlang::arg_match(loss)
  .retention_id(fit_revision, "fit_revision")
  if (
    length(slope_bounds) != 2L ||
      !.retention_numeric(slope_bounds) ||
      any(slope_bounds < 0 | slope_bounds > 100) ||
      diff(slope_bounds) <= 0
  ) {
    cli::cli_abort(
      "Supply two increasing {.arg slope_bounds} between 0 and 100."
    )
  }
  .retention_fit(
    observations,
    methods,
    slope_bounds,
    fit_revision,
    model,
    loss
  )
}

# `start` holds coefficients for a fit in minutes that is already close.
# Without it, begin with the log fit.
.retention_fit <- function(
  observations,
  methods,
  slope_bounds,
  fit_revision,
  model,
  loss,
  start = NULL,
  call = rlang::caller_env()
) {
  rlang::local_error_call(call)
  runs <- .retention_observations(observations)
  profiles <- .retention_profiles(methods)
  key <- c("method_id", "method_revision")
  index <- vctrs::vec_match(runs[key], .retention_keys(profiles))
  if (anyNA(index) || length(unique(index)) != length(profiles)) {
    cli::cli_abort("Match every method ID and revision to the supplied runs.")
  }
  observed <- runs$status == "observed"
  if (model == "lss" && sum(observed) < 3L) {
    cli::cli_abort(
      "At least three observed retention times are required.",
      class = "measure_retention_calibration_error"
    )
  }
  if (model == "quadratic" && sum(observed) < 4L) {
    cli::cli_abort(
      "At least four observed retention times are required for a quadratic fit.",
      class = "measure_retention_calibration_error"
    )
  }
  exposures <- Map(
    function(i, time) {
      profile <- profiles[[i]]
      if (
        time <= profile$hold_up_time + profile$detector_delay ||
          time > max(profile$time)
      ) {
        cli::cli_abort(
          "Observed times must follow transit and fall within the analytical window.",
          class = "measure_retention_calibration_error"
        )
      }
      .retention_exposure(profile, time)
    },
    index[observed],
    runs$location[observed]
  )

  calibrate <- switch(
    model,
    lss = .retention_calibrate,
    quadratic = .retention_quadratic_calibrate
  )
  calibration <- if (is.null(start)) {
    calibrate(
      exposures,
      profiles[[1]]$hold_up_time,
      as.numeric(slope_bounds)
    )
  } else {
    as.list(start)
  }
  if (loss == "minutes") {
    calibration <- .retention_refit_minutes(
      profiles[index[observed]],
      runs$location[observed],
      calibration,
      as.numeric(slope_bounds)
    )
  }
  fit <- structure(
    list(
      analyte_id = runs$analyte_id[[1]],
      fit_revision = fit_revision,
      model = paste0(model, "/1"),
      loss = loss,
      package_version = as.character(utils::packageVersion("measure")),
      slope_bounds = slope_bounds,
      coefficients = c(ln_k0 = calibration$ln_k0, slope = calibration$slope),
      covariance = calibration$covariance,
      sigma = calibration$sigma,
      condition_number = calibration$condition_number,
      support = range(calibration$mean_fraction),
      methods = methods,
      runs = runs
    ),
    class = "measure_retention_fit"
  )
  if (model == "quadratic") {
    fit$coefficients[["curvature"]] <- calibration$curvature
    fit$curvature_bounds <- c(-50, 50)
    moments <- cbind(
      mean_fraction = calibration$mean_fraction,
      mean_square = calibration$mean_square
    )
    fit$moment_hull <- moments[grDevices::chull(moments), , drop = FALSE]
  }
  predictions <- .retention_predict(fit, profiles)[index, ]
  # Replicate time scatter can make observed exposures look different
  # even for one repeated gradient. Check sensitivity at the *fitted*
  # crossings as well, counting no censored prediction as a second design.
  in_window <- observed & !is.na(predictions$retention_time)
  supported <- predictions$effective_fraction[in_window]
  if (length(supported) < 2L || diff(range(supported)) < 1e-5) {
    cli::cli_abort(
      "At least two distinct effective fractions at fitted peaks are required.",
      class = "measure_retention_calibration_error"
    )
  }
  if (model == "quadratic") {
    .retention_quadratic_design(
      cbind(-1, supported, -predictions$effective_square[in_window])
    )
  }
  fit$runs$used <- observed
  fit$runs$log_residual <- NA_real_
  fit$runs$log_residual[observed] <- calibration$residuals
  fit$runs$effective_fraction <- NA_real_
  fit$runs$effective_fraction[observed] <- calibration$mean_fraction
  fit$runs$prediction_status <- predictions$status
  fit$runs$window_end <- predictions$window_end
  fit$runs$predicted <- predictions$retention_time
  fit$runs$residual <- runs$location - predictions$retention_time
  fit
}

.retention_observations <- function(observations, call = rlang::caller_env()) {
  rlang::local_error_call(call)
  rlang::check_data_frame(observations)
  ids <- c(
    "run_id",
    "method_id",
    "method_revision",
    "analyte_id",
    "assignment_revision",
    "source_id",
    "status",
    "time_unit"
  )
  fields <- c(ids, "location", "feature_id")
  if (
    anyDuplicated(names(observations)) || !all(fields %in% names(observations))
  ) {
    cli::cli_abort(
      "Supply unique observation columns including {.field {fields}}."
    )
  }
  runs <- tibble::as_tibble(observations)
  for (name in c(ids, "feature_id")) {
    value <- runs[[name]]
    if (
      !is.character(value) ||
        !is.null(dim(value)) ||
        (name != "feature_id" && (anyNA(value) || !all(nzchar(trimws(value)))))
    ) {
      cli::cli_abort("Check the character identifiers in {.field {name}}.")
    }
  }
  if (anyDuplicated(runs$run_id) || length(unique(runs$analyte_id)) != 1L) {
    cli::cli_abort("Supply one analyte and one row per distinct run.")
  }
  statuses <- c("observed", "missing", "unresolved", "failed", "censored")
  if (!all(runs$status %in% statuses) || any(runs$time_unit != "min")) {
    cli::cli_abort(
      "Supply times in minutes and a supported observation status."
    )
  }
  used <- runs$status == "observed"
  if (
    !is.numeric(runs$location) ||
      !is.null(dim(runs$location)) ||
      is.object(runs$location) ||
      any(is.nan(runs$location)) ||
      !all(is.finite(runs$location[used])) ||
      !all(is.na(runs$location[!used])) ||
      anyNA(runs$feature_id[used]) ||
      !all(nzchar(trimws(runs$feature_id[used]))) ||
      !all(is.na(runs$feature_id[!used]))
  ) {
    cli::cli_abort(
      "Supply a finite time and feature ID only for observed peaks."
    )
  }
  reserved <- c(
    "used",
    "log_residual",
    "effective_fraction",
    "prediction_status",
    "window_end",
    "predicted",
    "residual"
  )
  if (any(reserved %in% names(runs))) {
    cli::cli_abort(
      "Input observations must not contain fit diagnostic columns."
    )
  }
  runs
}

.retention_keys <- function(profiles) {
  tibble::tibble(
    method_id = vapply(profiles, `[[`, character(1), "method_id"),
    method_revision = vapply(profiles, `[[`, character(1), "method_revision")
  )
}

.retention_profiles <- function(
  methods,
  training = NULL,
  call = rlang::caller_env()
) {
  rlang::local_error_call(call)
  if (
    !is.list(methods) ||
      !length(methods) ||
      inherits(methods, "measure_retention_method")
  ) {
    cli::cli_abort("Supply a nonempty list of retention methods.")
  }
  profiles <- lapply(unname(methods), .retention_profile, call = call)
  keys <- .retention_keys(profiles)
  if (anyDuplicated(keys)) {
    cli::cli_abort("Each method ID and revision must specify just one program.")
  }
  reference <- if (is.null(training)) profiles[[1]] else training[[1]]
  context <- c("context", "hold_up_time", "dwell_time", "detector_delay")
  for (profile in profiles) {
    if (!identical(profile[context], reference[context])) {
      cli::cli_abort(
        "Keep the LC system, phases, temperature, flow and timing constants fixed."
      )
    }
  }
  if (!is.null(training)) {
    previous <- vctrs::vec_match(keys, .retention_keys(training))
    for (i in which(!is.na(previous))) {
      if (!identical(profiles[[i]], training[[previous[[i]]]])) {
        cli::cli_abort(
          "A changed program requires a new method ID or revision."
        )
      }
    }
  }
  profiles
}

#' @rdname measure_retention_fit
#' @importFrom stats predict
#' @export
predict.measure_retention_fit <- function(object, newdata, ...) {
  rlang::check_dots_empty()
  if (inherits(newdata, "measure_retention_method")) {
    newdata <- list(newdata)
  }
  training <- .retention_profiles(object$methods)
  profiles <- .retention_profiles(newdata, training)
  .retention_predict(object, profiles)
}

# A missing coefficient in a saved quadratic fit must never select LSS.
.retention_curvature <- function(fit) {
  if (identical(fit$model, "lss/1") && length(fit$coefficients) == 2L) {
    return(NULL)
  }
  if (
    identical(fit$model, "quadratic/1") &&
      "curvature" %in% names(fit$coefficients)
  ) {
    return(fit$coefficients[["curvature"]])
  }
  cli::cli_abort("Check the retention model version and coefficients.")
}

# chull() returns clockwise vertices. A point inside the hull is on the
# same side of every directed edge, allowing for roundoff at the edges.
.retention_outside_hull <- function(hull, fraction, square) {
  edge <- hull[c(seq_len(nrow(hull))[-1L], 1L), , drop = FALSE] - hull
  cross <- edge[, 1] * (square - hull[, 2]) - edge[, 2] * (fraction - hull[, 1])
  any(cross > 1e-12)
}

.retention_predict <- function(fit, profiles) {
  curvature <- .retention_curvature(fit)
  slope <- fit$coefficients[["slope"]]
  intercept <- fit$coefficients[["ln_k0"]]
  results <- lapply(profiles, function(profile) {
    row <- .retention_result(profile, intercept, slope, curvature)
    if (!is.null(curvature)) {
      row$effective_square <- NA_real_
      row$outside_hull <- NA
    }
    row$analyte_id <- fit$analyte_id
    row$fit_revision <- fit$fit_revision
    row$loss <- fit$loss %||% "log"
    row$effective_fraction <- NA_real_
    row$extrapolated <- NA
    row$std_error <- NA_real_
    if (is.na(row$retention_time)) {
      return(row)
    }
    exposure <- .retention_exposure(profile, row$retention_time)
    moment <- .retention_moment(exposure, slope, curvature)
    fraction <- moment[["mean_fraction"]]
    row$effective_fraction <- fraction
    row$extrapolated <- fraction < fit$support[[1]] - 1e-12 ||
      fraction > fit$support[[2]] + 1e-12

    if (!is.null(curvature)) {
      row$effective_square <- moment[["mean_square"]]
      row$outside_hull <- .retention_outside_hull(
        fit$moment_hull,
        fraction,
        row$effective_square
      )
    }
    final <- exposure$end[[length(exposure$end)]]
    gradient <- .retention_time_gradient(moment, final, slope, curvature)
    variance <- drop(gradient %*% fit$covariance %*% gradient)
    row$std_error <- sqrt(max(0, variance))
    if (!is.finite(row$std_error)) {
      .retention_numerical_error(
        "The retention time standard error is not representable."
      )
    }
    row
  })
  purrr::list_rbind(results)
}

#' @rdname measure_retention_fit
#' @export
print.measure_retention_fit <- function(x, ...) {
  cat(
    "<measure_retention_fit> ",
    x$analyte_id,
    " (",
    x$fit_revision,
    ")\n",
    "  Loss: ",
    x$loss %||% "log",
    "\n  Observed runs: ",
    sum(x$runs$used),
    " of ",
    nrow(x$runs),
    "\n",
    "  ln(k0) = ",
    format(x$coefficients[[1]], digits = 5),
    ", slope = ",
    format(x$coefficients[[2]], digits = 5),
    if (x$model == "quadratic/1") {
      paste0(
        ", curvature = ",
        format(x$coefficients[["curvature"]], digits = 5)
      )
    },
    "\n",
    sep = ""
  )
  invisible(x)
}

#' @rdname measure_retention_fit
#' @export
summary.measure_retention_fit <- function(object, ...) {
  rlang::check_dots_empty()
  n <- sum(object$runs$used)
  tibble::tibble(
    analyte_id = object$analyte_id,
    fit_revision = object$fit_revision,
    observed = n,
    excluded = nrow(object$runs) - n,
    model = object$model,
    loss = object$loss %||% "log",
    df = n - length(object$coefficients),
    sigma = object$sigma,
    condition_number = object$condition_number,
    min_fraction = object$support[[1]],
    max_fraction = object$support[[2]]
  )
}

#' @rdname measure_retention_fit
#' @importFrom generics tidy
#' @export
tidy.measure_retention_fit <- function(
  x,
  type = c("coefficients", "runs"),
  ...
) {
  rlang::check_dots_empty()
  type <- rlang::arg_match(type)
  if (type == "runs") {
    return(x$runs)
  }
  tibble::tibble(
    term = names(x$coefficients),
    estimate = unname(x$coefficients),
    std.error = sqrt(unname(diag(x$covariance)))
  )
}
