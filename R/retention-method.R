#' Predict ideal LC retention under a binary gradient
#'
#' Add the timing and mobile phase information needed to interpret a
#' [measure_gradient_program()]. Use `measure_retention_time()` to predict
#' one peak given linear solvent strength (LSS) or quadratic coefficients.
#'
#' @param program A binary, constant-flow [measure_gradient_program()] with
#'   strictly increasing times in minutes, flow in mL/min, temperature in
#'   degrees C, and explicit method, instrument and column IDs. Time zero
#'   marks both program start and analyte entry into the column. For this
#'   model, `detector_delay` means **only** transit from column outlet to
#'   detector. Conditioning, washing and equilibration outside the analytical
#'   program do not extend the acquisition window.
#' @param strong_solvent Name of the strong solvent column in `program`.
#' @param mobile_phase_id Identifier for both phase formulations, including
#'   pH and additives. Change this ID if either formulation changes.
#' @param hold_up_time Mobile-phase transit time through the column, in
#'   minutes, excluding detector transit.
#' @param dwell_time Minutes for the programmed gradient to reach the column
#'   inlet relative to analyte entry. The inlet stays at the initial
#'   composition during this delay. Use zero for an inlet profile.
#' @param assume_constant_temperature If the program lacks a temperature,
#'   set this to `TRUE` only to assume that all runs shared one unknown
#'   temperature. Such methods cannot be combined with a known temperature.
#'   This assumption remains visible in predictions.
#' @param method A `measure_retention_method` object.
#' @param ln_k0 Natural logarithm of the retention factor at zero strong
#'   solvent, in `[-100, 100]`.
#' @param slope Nonnegative solvent strength coefficient in `[0, 100]`, per
#'   unit fraction of strong solvent. These numerical limits do not indicate
#'   a physically calibrated range.
#' @param curvature Optional coefficient of squared strong solvent fraction
#'   in `[-50, 50]`. Omit it for LSS. Supplying a number, including zero,
#'   selects the quadratic model.
#'
#' @details
#' LSS uses \eqn{\ln k = \ln k_0 - S \phi}, with strong solvent
#' fraction \eqn{\phi} between zero and one. Assuming equilibrium and an
#' undistorted gradient, solve \eqn{\int_0^z 1/k(\phi(u))\,du = t_0}
#' for the adjusted retention time \eqn{z}. Here \eqn{t_0} is `hold_up_time`
#' and \eqn{\phi(u)} is the delayed inlet profile. Add \eqn{t_0} and
#' `detector_delay` to obtain the detector time. For an isocratic run this
#' gives \eqn{t_0(1 + k)} plus detector transit, independent of dwell.
#'
#' The quadratic model uses \eqn{\ln k = \ln k_0 - S \phi + C \phi^2},
#' with curvature \eqn{C}. It uses the same clock and integrates the
#' reciprocal retention factor separately on each gradient segment.
#' Positive curvature can make retention increase with solvent strength
#' above \eqn{S/(2C)}. Check the predicted range before using this empirical
#' model outside the compositions that informed the fit.
#'
#' A peak exactly at the acquisition endpoint counts as eluted. A later
#' peak is right-censored at that endpoint. Censoring describes the model's
#' prediction within the available time. It cannot establish whether an
#' instrument detected a peak.
#'
#' @return `measure_retention_method()` retains the supplied program and
#'   declarations in a `measure_retention_method` object.
#'   `measure_retention_time()` returns one row with method ID and revision,
#'   model version, coefficients, `status` (`"eluted"` or `"not_eluted"`),
#'   `retention_time` (`NA` if censored), and `window_end`, in minutes.
#'   Quadratic predictions also report `curvature` and `increasing_k`.
#'   The latter flags a positive derivative of log retention factor with
#'   respect to solvent fraction anywhere in the inlet history before the
#'   crossing. It is missing for a censored peak.
#'
#' @references
#' Den Uijl et al. (2021). Recent applications of retention modelling in
#' liquid chromatography. \doi{10.1002/jssc.202000905}.
#'
#' @examples
#' program <- measure_gradient_program(
#'   data.frame(time = c(0, 2, 10), A = c(0.9, 0.9, 0.2), B = c(0.1, 0.1, 0.8)),
#'   flow_rate = 0.5, temperature = 30, detector_delay = 0.1,
#'   column_id = "C18-1", instrument_id = "LC-1", method_id = "ramp"
#' )
#' method <- measure_retention_method(
#'   program, "B", "water-acetonitrile", hold_up_time = 0.5, dwell_time = 0.2
#' )
#' measure_retention_time(method, ln_k0 = 4, slope = 8)
#' measure_retention_time(method, ln_k0 = 4, slope = 8, curvature = 2)
#' measure_retention_time(method, ln_k0 = 15, slope = 8)
#' @export
measure_retention_method <- function(
  program,
  strong_solvent,
  mobile_phase_id,
  hold_up_time,
  dwell_time,
  assume_constant_temperature = FALSE
) {
  method <- structure(
    list(
      program = program,
      strong_solvent = strong_solvent,
      mobile_phase_id = mobile_phase_id,
      hold_up_time = hold_up_time,
      dwell_time = dwell_time,
      assume_constant_temperature = assume_constant_temperature
    ),
    class = "measure_retention_method"
  )
  .retention_profile(method)
  method
}

#' @rdname measure_retention_method
#' @export
measure_retention_time <- function(method, ln_k0, slope, curvature = NULL) {
  profile <- .retention_profile(method)
  .retention_scalar(ln_k0, "ln_k0", -100, 100)
  .retention_scalar(slope, "slope", 0, 100)
  if (!is.null(curvature)) {
    .retention_scalar(curvature, "curvature", -50, 50)
    curvature <- as.numeric(curvature)
  }
  .retention_result(profile, as.numeric(ln_k0), as.numeric(slope), curvature)
}

.retention_result <- function(profile, ln_k0, slope, curvature = NULL) {
  time <- .retention_transport(profile, ln_k0, slope, curvature)
  result <- tibble::tibble(
    method_id = profile$method_id,
    method_revision = profile$method_revision,
    model = if (is.null(curvature)) "lss/1" else "quadratic/1",
    ln_k0 = ln_k0,
    slope = slope,
    status = if (is.na(time)) "not_eluted" else "eluted",
    retention_time = time,
    window_end = max(profile$time),
    time_unit = "min",
    temperature_assumed = is.null(profile$context$temperature)
  )
  if (!is.null(curvature)) {
    result$curvature <- curvature
    result$increasing_k <- NA
    if (!is.na(time)) {
      exposure <- .retention_exposure(profile, time)
      result$increasing_k <- 2 * curvature * max(exposure$start, exposure$end) >
        slope
    }
  }
  result
}

# Re-read the actual schedule both for fitting and prediction. Only the
# analytical program, not cached resource totals, defines the time horizon.
.retention_profile <- function(method, call = rlang::caller_env()) {
  rlang::local_error_call(call)
  if (!inherits(method, "measure_retention_method")) {
    cli::cli_abort("Supply a method from {.fn measure_retention_method}.")
  }
  program <- method$program
  if (!is_measure_gradient_program(program)) {
    cli::cli_abort("Supply a program from {.fn measure_gradient_program}.")
  }
  meta <- program$metadata
  schedule <- program$schedule
  solvents <- meta$solvent_cols
  .retention_id(method$mobile_phase_id, "mobile_phase_id")
  .retention_id(method$strong_solvent, "strong_solvent")
  for (field in c(
    "column_id",
    "instrument_id",
    "method_id",
    "method_revision"
  )) {
    .retention_id(meta[[field]], field)
  }
  if (!is.null(meta$detector_id)) {
    .retention_id(meta$detector_id, "detector_id")
  }
  if (
    length(solvents) != 2L ||
      anyDuplicated(solvents) ||
      !method$strong_solvent %in% solvents
  ) {
    cli::cli_abort("Declare two solvents including {.arg strong_solvent}.")
  }
  if (
    !identical(meta$time_unit, "min") ||
      !identical(meta$flow_unit, "mL/min") ||
      !identical(meta$temp_unit, "C")
  ) {
    cli::cli_abort("Retention methods require minutes, mL/min and degrees C.")
  }

  rlang::check_bool(method$assume_constant_temperature)
  if (!is.null(meta$temperature) || !method$assume_constant_temperature) {
    .retention_scalar(meta$temperature, "temperature")
  }
  .retention_scalar(method$hold_up_time, "hold_up_time", 0)
  .retention_scalar(method$dwell_time, "dwell_time", 0)
  delay <- program$resources$detector_delay
  .retention_scalar(delay, "detector_delay", 0)
  if (method$hold_up_time == 0 || !is.finite(method$hold_up_time + delay)) {
    cli::cli_abort(
      "Supply a positive hold-up time and finite total transit time."
    )
  }

  fields <- c("time", "flow_rate", solvents)
  if (
    !is.data.frame(schedule) ||
      nrow(schedule) < 2L ||
      anyDuplicated(names(schedule)) ||
      !all(fields %in% names(schedule)) ||
      !all(vapply(schedule[fields], .retention_numeric, logical(1)))
  ) {
    cli::cli_abort("The analytical schedule requires finite numeric columns.")
  }
  if (schedule$time[[1]] != 0 || any(diff(schedule$time) <= 0)) {
    cli::cli_abort(
      "Retention times require strictly increasing knots from zero."
    )
  }
  flow <- schedule$flow_rate[[1]]
  if (flow <= 0 || any(schedule$flow_rate != flow)) {
    cli::cli_abort("Retention methods require constant positive flow.")
  }
  fractions <- as.matrix(schedule[solvents])
  if (
    any(fractions < 0 | fractions > 1) ||
      any(abs(rowSums(fractions) - 1) > 1e-6)
  ) {
    cli::cli_abort("Supply binary solvent fractions that sum to one.")
  }

  list(
    method_id = meta$method_id,
    method_revision = meta$method_revision,
    time = schedule$time,
    fraction = schedule[[method$strong_solvent]],
    hold_up_time = as.numeric(method$hold_up_time),
    dwell_time = as.numeric(method$dwell_time),
    detector_delay = as.numeric(delay),
    context = list(
      strong_solvent = method$strong_solvent,
      weak_solvent = setdiff(solvents, method$strong_solvent),
      mobile_phase_id = method$mobile_phase_id,
      column_id = meta$column_id,
      instrument_id = meta$instrument_id,
      detector_id = meta$detector_id,
      temperature = meta$temperature,
      flow_rate = as.numeric(flow)
    )
  )
}

.retention_id <- function(x, field) {
  rlang::local_error_call(rlang::caller_env())
  if (!rlang::is_string(x) || !nzchar(trimws(x))) {
    cli::cli_abort(
      "Declare a non-empty {.field {field}} for retention modeling."
    )
  }
}

.retention_scalar <- function(x, field, min = -Inf, max = Inf) {
  rlang::local_error_call(rlang::caller_env())
  if (length(x) != 1L || !.retention_numeric(x)) {
    cli::cli_abort("Supply one finite number for {.field {field}}.")
  }
  rlang::check_number_decimal(x, min = min, max = max, arg = field)
}

.retention_numeric <- function(x) {
  is.numeric(x) && is.null(dim(x)) && !is.object(x) && all(is.finite(x))
}
