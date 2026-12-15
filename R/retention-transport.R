# Transport on the delayed inlet clock.

.retention_numerical_error <- function(message, call = rlang::caller_env()) {
  cli::cli_abort(
    message,
    class = "measure_retention_numerical_error",
    call = call
  )
}

.retention_exp_ratio <- function(x) {
  result <- expm1(x) / x
  result[x == 0] <- 1
  result
}

# The derivative of log(expm1(x) / x) gives the relative position of
# the weighted mean along a segment. Use its series near a flat segment.
.retention_mean_ratio <- function(x) {
  result <- numeric(length(x))
  small <- abs(x) < 0.01
  u <- x[small]
  result[small] <- 0.5 + u * (1 / 12 - u^2 / 720 + u^4 / 30240)
  u <- x[!small]
  result[!small] <- -1 / expm1(-u) - 1 / u
  result
}

# Insert the initial dwell hold, then clip the final segment at the
# adjusted time. All segment fractions use time relative to their own knot.
.retention_exposure <- function(method, location) {
  zeta <- location - (method$hold_up_time + method$detector_delay)
  dwell <- min(zeta, method$dwell_time)
  time <- method$time
  fraction <- method$fraction
  left <- seq_len(length(time) - 1L)
  duration <- pmin(time[-1L], zeta - dwell) - time[left]
  keep <- duration > 0
  start <- fraction[left][keep]
  duration <- duration[keep]
  end <- start + diff(fraction)[keep] * (duration / diff(time)[keep])
  if (dwell > 0) {
    duration <- c(dwell, duration)
    start <- c(fraction[[1]], start)
    end <- c(fraction[[1]], end)
  }
  list(duration = duration, start = start, end = end)
}

.retention_segment_root <- function(duration, exponent, proportion) {
  if (!is.finite(proportion) || proportion <= 0 || proportion > 1) {
    .retention_numerical_error(
      "Cannot resolve the crossing within this gradient segment."
    )
  }
  relative <- if (exponent == 0) {
    proportion
  } else {
    log1p(proportion * expm1(exponent)) / exponent
  }
  result <- duration * relative
  if (
    !is.finite(relative) ||
      relative <= 0 ||
      relative > 1 ||
      !is.finite(result) ||
      result <= 0
  ) {
    .retention_numerical_error(
      "Cannot resolve the crossing within this gradient segment."
    )
  }
  result
}

.retention_transport <- function(method, ln_k0, slope, curvature = NULL) {
  if (!is.null(curvature)) {
    return(.retention_quadratic_transport(method, ln_k0, slope, curvature))
  }
  t0 <- method$hold_up_time
  transit <- t0 + method$detector_delay
  acquisition_end <- max(method$time)
  if (acquisition_end <= transit) {
    return(NA_real_)
  }
  exposure <- .retention_exposure(method, acquisition_end)

  # On each linear segment, 1/k is exponential in elapsed time.
  exponent <- slope * (exposure$end - exposure$start)
  segment_integral <- exposure$duration *
    exp(slope * exposure$start - ln_k0) *
    .retention_exp_ratio(exponent)
  if (!all(is.finite(segment_integral)) || any(segment_integral <= 0)) {
    .retention_numerical_error(
      "A segment integral is outside the numerical range."
    )
  }
  cumulative <- cumsum(segment_integral)
  index <- match(TRUE, cumulative >= t0)
  if (is.na(index)) {
    return(NA_real_)
  }
  previous <- if (index == 1L) 0 else cumulative[[index - 1L]]
  if (cumulative[[index]] == t0) {
    zeta <- sum(exposure$duration[seq_len(index)])
  } else {
    proportion <- (t0 - previous) / segment_integral[[index]]
    zeta <- sum(exposure$duration[seq_len(index - 1L)]) +
      .retention_segment_root(
        exposure$duration[[index]],
        exponent[[index]],
        proportion
      )
  }

  retention_time <- zeta + transit
  if (!is.finite(retention_time) || retention_time <= transit) {
    .retention_numerical_error(
      "The adjusted retention time is below numerical precision."
    )
  }
  # The crossing was bracketed inside the clipped exposure. Re-adding
  # transit can round one unit beyond the endpoint.
  min(retention_time, acquisition_end)
}

.retention_moment <- function(exposure, slope, curvature = NULL) {
  if (!is.null(curvature)) {
    return(.retention_quadratic_moment(exposure, slope, curvature))
  }
  duration <- as.numeric(exposure$duration)
  start <- as.numeric(exposure$start)
  end <- as.numeric(exposure$end)

  exponent <- slope * (end - start)
  scale <- max(slope * c(start, end))
  scaled <- duration *
    exp(slope * start - scale) *
    .retention_exp_ratio(exponent)
  if (!all(is.finite(scaled)) || any(scaled <= 0)) {
    .retention_numerical_error(
      "A segment weight is outside the numerical range."
    )
  }
  segment_mean <- start + (end - start) * .retention_mean_ratio(exponent)
  total <- sum(scaled)
  weighted <- sum(scaled * segment_mean)
  if (!is.finite(total) || !is.finite(weighted) || total <= 0) {
    .retention_numerical_error(
      "The weighted fraction is outside the numerical range."
    )
  }
  c(log_integral = scale + log(total), mean_fraction = weighted / total)
}

# Differentiate the crossing equation. The derivative of the log integral
# in time is the final integrand divided by the integral.
.retention_time_gradient <- function(moment, final, slope, curvature = NULL) {
  gradient <- c(1, -moment[["mean_fraction"]])
  log_scale <- moment[["log_integral"]] - slope * final
  if (!is.null(curvature)) {
    gradient <- c(gradient, moment[["mean_square"]])
    log_scale <- log_scale + curvature * final^2
  }
  exp(log_scale) * gradient
}
