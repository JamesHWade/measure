#' Fit peak widths for LC retention predictions
#'
#' Fit a width model to one analyte's scouting runs. The retention fit
#' supplies the programs, timing, assignments and predicted elution times.
#' Adding widths leaves the retention coefficients unchanged. Use `predict()`
#' to estimate both the time and width of a peak on a new gradient.
#'
#' @param fit An LSS or quadratic [measure_retention_fit()] for one analyte.
#'   Include a numeric `fwhm_min` column in the observations you pass to
#'   that function. Give the full width at half maximum (FWHM) in minutes.
#'   Use one measurement convention throughout. Supply positive widths
#'   and use `NA_real_` when a width is unavailable. Only
#'   observed peaks may have a width, and at least three widths must correspond
#'   to peaks predicted inside their acquisition windows. Keep other source
#'   values in separate columns.
#' @param width_revision Nonempty identifier for this width calibration.
#'   Record a new identifier when the measurements or their interpretation
#'   change.
#' @param width_model Choose `"constant-plates"` when one effective plate count
#'   provides an adequate width scale. Choose `"variance-floor"` when widths
#'   suggest an additional constant variance contribution and the nominal
#'   widths vary enough to estimate both terms.
#' @param object,x A fitted `measure_retention_width_fit`.
#' @param newdata One [measure_retention_method()] or a list of such methods.
#'   The method or methods must be compatible with the retention fit. A
#'   changed program needs a new method ID or revision.
#' @param type Return the width parameters and conditional standard errors
#'   (`"coefficients"`) or the observations with diagnostics (`"runs"`).
#' @param ... Reserved for future use.
#'
#' @details
#' For each method, the retention model predicts an adjusted crossing. Let
#' \eqn{k(s)} be the fitted LSS or quadratic retention factor along the delayed
#' inlet program and \eqn{z} that crossing from [measure_retention_time()]. For
#' Gaussian peaks and constant plate height, the nominal width in minutes at
#' unit plate count is
#' \deqn{a = \sqrt{8\ln 2}\, k(z)
#' \sqrt{t_0 \int_0^z (1 + k(s))^2/k(s)^3\,ds}.}
#' The predicted FWHM is \eqn{a/\sqrt{N}}. This uses \eqn{H/u = t_0/N}
#' with linear velocity \eqn{u}, column length \eqn{L}, and \eqn{N=L/H}.
#' In the isocratic limit the predicted standard deviation is the column
#' retention time divided by \eqn{\sqrt{N}}. Post-column transit shifts
#' the clock without adding dispersion.
#'
#' With `width_model = "constant-plates"`, estimate \eqn{-\ln(N)/2} as the
#' mean of
#' \eqn{\ln(\mathrm{FWHM})-\ln(a)}
#' over at least three observed widths with predicted in-window peaks.
#' This gives a conditional median under normal log errors. Excluded runs stay
#' in the audit table. The fitted count absorbs model error, detector broadening
#' and other unmodeled effects. Treat it as an effective calibration for this
#' analyte and system. Physical plate height and transfer to another system
#' require separate evidence.
#'
#' With `width_model = "variance-floor"`, fit \eqn{N} and a nonnegative
#' FWHM \eqn{b} in minutes by minimizing squared log-width errors. The
#' prediction is \eqn{\sqrt{a^2/N + b^2}}. Independent Gaussian contributions
#' add on the variance scale. The estimated floor can also absorb errors
#' in the retention law or the way widths were measured. It is specific to
#' this analyte and system. Identifying both terms requires variation in
#' the nominal widths. An optimum with no plate contribution is rejected.
#'
#' `tidy()` and `predict()` use independent log-width residuals of common
#' variance and first-order propagation of the fitted parameters. At a zero
#' floor the fit reduces to constant plates, so the floor standard error is
#' missing and the other standard errors condition on zero floor. All standard
#' errors condition on the retention model and clock. They exclude uncertainty
#' in those inputs and variation in a new injection.
#'
#' A peak can elute within the range of the retention fit and still be
#' unusually narrow or wide. Check `width_extrapolated` for a nominal width
#' outside the range used for calibration and `extrapolated` for retention.
#' Neither flag tests whether the model fits a new gradient shape.
#'
#' @return `measure_retention_width_fit()` returns a width fit containing
#'   the original retention fit, width parameters, support and diagnostics.
#'   `summary()` reports the numbers of used and excluded widths, the effective
#'   plate count, the fitted floor when present, residual spread and nominal
#'   width support. `tidy(fit)` returns parameter estimates and standard errors,
#'   while `tidy(fit, "runs")` combines the original runs with width
#'   diagnostics. `predict()` adds `fwhm_min`, `fwhm_std_error` (minutes), the
#'   `width_extrapolated` flag, effective plate count and model identifiers to
#'   retention predictions. For the variance model, `floor_fwhm` records the
#'   fitted floor in minutes. A prediction with `status = "not_eluted"` has no
#'   width estimate or width support flag.
#'
#' @seealso
#' `vignette("lc-separation")` compares both width models on the same
#' gradient using [measure_predict_separation()].
#'
#' @references
#' [Theory of separation performance and peak width in gradient elution
#' liquid chromatography](https://pubmed.ncbi.nlm.nih.gov/35701036/).
#'
#' @examples
#' b <- c(0.2, 0.3, 0.4, 0.5)
#' methods <- Map(function(id, fraction) {
#'   program <- measure_gradient_program(
#'     data.frame(time = c(0, 15), A = 1 - fraction, B = fraction),
#'     flow_rate = 0.5, temperature = 30, method_id = id,
#'     column_id = "C18", instrument_id = "LC-1"
#'   )
#'   measure_retention_method(program, "B", "water-ACN", 0.5, 0.2)
#' }, LETTERS[1:4], b)
#' runs <- data.frame(
#'   run_id = paste0("run", 1:4), method_id = LETTERS[1:4],
#'   method_revision = "method-v1", source_id = "constructed",
#'   analyte_id = "A", feature_id = "p1", assignment_revision = "v1",
#'   status = "observed", location = 0.5 * (1 + exp(4 - 8 * b)),
#'   time_unit = "min", fwhm_min = c(0.141, 0.072, 0.037, 0.025)
#' )
#' fit <- measure_retention_width_fit(measure_retention_fit(runs, methods))
#' tidy(fit)
#' predict(fit, methods[[1]])
#' floor_fit <- measure_retention_width_fit(
#'   fit$retention, width_model = "variance-floor"
#' )
#' tidy(floor_fit)
#' @export
measure_retention_width_fit <- function(
  fit,
  width_revision = "width-v1",
  width_model = c("constant-plates", "variance-floor")
) {
  width_model <- rlang::arg_match(width_model)
  if (
    !inherits(fit, "measure_retention_fit") ||
      !(identical(fit$model, "lss/1") || identical(fit$model, "quadratic/1"))
  ) {
    cli::cli_abort(
      "Supply an LSS or quadratic fit from {.fn measure_retention_fit}."
    )
  }
  .retention_id(width_revision, "width_revision")
  runs <- fit$runs
  width <- runs[["fwhm_min"]]
  if (
    !is.numeric(width) ||
      is.object(width) ||
      !is.null(dim(width)) ||
      any(is.nan(width)) ||
      any(!is.na(width) & (!is.finite(width) | width <= 0 | !runs$used))
  ) {
    cli::cli_abort(
      "Supply {.field fwhm_min} in minutes with positive finite widths only for observed peaks and {.code NA_real_} otherwise."
    )
  }
  profiles <- .retention_profiles(fit$methods)
  index <- vctrs::vec_match(
    runs[c("method_id", "method_revision")],
    .retention_keys(profiles)
  )
  if (anyNA(index)) {
    cli::cli_abort(
      "Match the original method IDs and revisions in the retention fit."
    )
  }
  times <- .retention_predict(fit, profiles)$retention_time
  if (!isTRUE(all.equal(times[index], runs$predicted, tolerance = 1e-12))) {
    cli::cli_abort(
      "The fitted times no longer match the retention methods and coefficients."
    )
  }
  scale <- .retention_width_scales(profiles, fit, times)[index]
  used <- !is.na(width) & !is.na(scale)
  n <- sum(used)
  if (n < 3L) {
    cli::cli_abort(
      "At least three observed widths with predicted in-window peaks are required."
    )
  }

  floor_fit <- NULL
  if (width_model == "variance-floor") {
    floor_fit <- .retention_fit_floor(scale[used], width[used])
    offset <- floor_fit$offset
    sigma <- floor_fit$sigma
    se <- sqrt(floor_fit$covariance[1, 1])
  } else {
    ratios <- log(width[used]) - log(scale[used])
    offset <- mean(ratios)
    sigma <- stats::sd(ratios)
    se <- sigma / sqrt(n)
  }
  plates <- exp(-2 * offset)
  if (!is.finite(plates) || plates <= 0 || !is.finite(plates * (2 * se))) {
    cli::cli_abort(
      "The effective plate count or log-width spread is outside the numerical range."
    )
  }
  predicted <- .retention_width_values(scale, offset, floor_fit$floor)
  diagnostics <- tibble::tibble(
    width_used = used,
    width_status = dplyr::case_when(
      !runs$used ~ "unobserved",
      is.na(width) ~ "missing_width",
      is.na(scale) ~ "not_eluted",
      .default = "used"
    ),
    nominal_fwhm = scale,
    predicted_fwhm = predicted,
    width_residual = width - predicted,
    log_width_residual = log(width) - log(predicted)
  )
  if (any(names(diagnostics) %in% names(runs))) {
    cli::cli_abort(
      "Input observations must not contain width diagnostic columns."
    )
  }
  result <- structure(
    list(
      retention = fit,
      width_revision = width_revision,
      width_model = paste0(width_model, "/1"),
      effective_plates = plates,
      log_multiplier = offset,
      sigma = sigma,
      std_error = se,
      support = range(scale[used]),
      diagnostics = diagnostics
    ),
    class = "measure_retention_width_fit"
  )
  if (!is.null(floor_fit)) {
    result$floor_fwhm <- floor_fit$floor
    result$covariance <- floor_fit$covariance
    result$condition_number <- floor_fit$condition
  }
  result
}

.retention_width_scales <- function(profiles, fit, times) {
  curvature <- .retention_curvature(fit)
  vapply(
    seq_along(profiles),
    function(i) {
      if (is.na(times[[i]])) {
        return(NA_real_)
      }
      .retention_width_scale(
        profiles[[i]],
        fit$coefficients[["ln_k0"]],
        fit$coefficients[["slope"]],
        times[[i]],
        curvature
      )
    },
    numeric(1)
  )
}

.retention_width_values <- function(scale, offset, floor_fwhm = NULL) {
  values <- scale * exp(offset)
  if (!is.null(floor_fwhm) && floor_fwhm > 0) {
    # Scale before squaring. Preserve missing crossings even at a positive floor.
    largest <- pmax(values, floor_fwhm)
    values <- largest * sqrt((values / largest)^2 + (floor_fwhm / largest)^2)
  }
  if (any(!is.na(scale) & (!is.finite(values) | values <= 0))) {
    cli::cli_abort("The predicted width is outside the numerical range.")
  }
  values
}

#' @rdname measure_retention_width_fit
#' @export
predict.measure_retention_width_fit <- function(object, newdata, ...) {
  rlang::check_dots_empty()
  if (inherits(newdata, "measure_retention_method")) {
    newdata <- list(newdata)
  }
  fit <- object$retention
  profiles <- .retention_profiles(newdata, .retention_profiles(fit$methods))
  out <- .retention_predict(fit, profiles)
  scale <- .retention_width_scales(profiles, fit, out$retention_time)
  out$width_model <- object$width_model
  out$width_revision <- object$width_revision
  out$effective_plates <- object$effective_plates
  floor_fwhm <- object$floor_fwhm
  out$floor_fwhm <- floor_fwhm
  out$fwhm_min <- .retention_width_values(
    scale,
    object$log_multiplier,
    floor_fwhm
  )
  if (!is.null(floor_fwhm) && floor_fwhm > 0) {
    # Derivatives of the combined FWHM with respect to log(1/sqrt(N)) and b.
    plate <- scale * exp(object$log_multiplier)
    jacobian <- cbind(plate * (plate / out$fwhm_min), floor_fwhm / out$fwhm_min)
    variance <- rowSums((jacobian %*% object$covariance) * jacobian)
    out$fwhm_std_error <- sqrt(pmax(0, variance))
  } else {
    out$fwhm_std_error <- out$fwhm_min * object$std_error
  }
  if (any(!is.na(scale) & !is.finite(out$fwhm_std_error))) {
    cli::cli_abort("The width standard error is outside the numerical range.")
  }
  out$width_extrapolated <- scale < object$support[1] * (1 - 1e-10) |
    scale > object$support[2] * (1 + 1e-10)
  out
}

#' @rdname measure_retention_width_fit
#' @export
tidy.measure_retention_width_fit <- function(
  x,
  type = c("coefficients", "runs"),
  ...
) {
  rlang::check_dots_empty()
  type <- rlang::arg_match(type)
  if (type == "runs") {
    return(dplyr::bind_cols(x$retention$runs, x$diagnostics))
  }
  result <- tibble::tibble(
    term = "effective_plates",
    estimate = x$effective_plates,
    std.error = x$effective_plates * (2 * x$std_error)
  )
  if (!is.null(x$floor_fwhm)) {
    result <- tibble::add_row(
      result,
      term = "floor_fwhm",
      estimate = x$floor_fwhm,
      std.error = sqrt(x$covariance[2, 2])
    )
  }
  result
}

#' @rdname measure_retention_width_fit
#' @export
summary.measure_retention_width_fit <- function(object, ...) {
  rlang::check_dots_empty()
  included <- object$diagnostics$width_used
  tibble::tibble(
    analyte_id = object$retention$analyte_id,
    fit_revision = object$retention$fit_revision,
    width_revision = object$width_revision,
    used = sum(included),
    excluded = sum(!included),
    effective_plates = object$effective_plates,
    floor_fwhm = object$floor_fwhm,
    condition_number = object$condition_number,
    log_width_sigma = object$sigma,
    min_nominal_fwhm = object$support[1],
    max_nominal_fwhm = object$support[2]
  )
}

#' @rdname measure_retention_width_fit
#' @export
print.measure_retention_width_fit <- function(x, ...) {
  cat(
    "<measure_retention_width_fit> ",
    x$retention$analyte_id,
    " (",
    x$width_revision,
    ")\n",
    "  Widths used: ",
    sum(x$diagnostics$width_used),
    " of ",
    nrow(x$diagnostics),
    "\n  Effective plates: ",
    format(x$effective_plates, digits = 5),
    if (!is.null(x$floor_fwhm)) {
      paste0("\n  FWHM floor (min): ", format(x$floor_fwhm, digits = 5))
    },
    "\n",
    sep = ""
  )
  invisible(x)
}
