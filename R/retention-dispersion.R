# The nominal Gaussian FWHM at unit plate count. Use the same delayed,
# clipped gradient segments and retention law as the fit.
.retention_width_scale <- function(
  profile,
  ln_k0,
  slope,
  retention_time,
  curvature = NULL
) {
  .retention_scalar(retention_time, "retention_time")
  transit <- profile$hold_up_time + profile$detector_delay
  if (retention_time <= transit || retention_time > max(profile$time)) {
    cli::cli_abort(
      "The eluted retention time must follow transit and be within the analytical window."
    )
  }
  exposure <- .retention_exposure(profile, retention_time)

  # (1 + k)^2 / k^3 = 1/k + 2/k^2 + 1/k^3. Scale before summing so
  # that even the cubic moment need not be represented on its own.
  moments <- vapply(
    1:3,
    function(p) {
      quadratic <- if (!is.null(curvature)) p * curvature
      .retention_moment(exposure, p * slope, quadratic)[["log_integral"]] -
        p * ln_k0
    },
    numeric(1)
  )
  shift <- max(moments)
  integral <- shift + log(sum(c(1, 2, 1) * exp(moments - shift)))
  final <- exposure$end[[length(exposure$end)]]
  log_exit_k <- ln_k0 - slope * final
  if (!is.null(curvature)) {
    log_exit_k <- log_exit_k + curvature * final^2
  }
  fwhm <- exp(
    log_exit_k + (log(8 * log(2)) + log(profile$hold_up_time) + integral) / 2
  )
  if (!is.finite(fwhm) || fwhm <= 0) {
    cli::cli_abort("The retention width is outside the numerical range.")
  }
  unname(fwhm)
}
