.retention_grid_log_integrals <- function(exposures, slopes) {
  result <- matrix(
    NA_real_,
    nrow = length(slopes),
    ncol = length(exposures)
  )

  for (exposure_index in seq_along(exposures)) {
    exposure <- exposures[[exposure_index]]
    duration <- as.numeric(exposure$duration)
    start <- as.numeric(exposure$start)
    end <- as.numeric(exposure$end)
    scale <- slopes * max(c(start, end))
    total <- numeric(length(slopes))
    for (segment_index in seq_along(duration)) {
      exponent <- slopes * (end[[segment_index]] - start[[segment_index]])
      segment <- exp(
        slopes * start[[segment_index]] - scale
      ) *
        duration[[segment_index]] *
        .retention_exp_ratio(exponent)
      if (!all(is.finite(segment)) || any(segment <= 0)) {
        .retention_numerical_error(
          "A segment weight is outside the numerical range."
        )
      }
      total <- total + segment
    }
    if (!all(is.finite(total)) || any(total <= 0)) {
      .retention_numerical_error(
        "The weighted fraction is outside the numerical range."
      )
    }
    result[, exposure_index] <- scale + log(total)
  }

  result
}

.retention_calibrate <- function(exposures, hold_up_time, slope_bounds) {
  log_t0 <- log(hold_up_time)

  moments <- function(slope) {
    vapply(
      exposures,
      .retention_moment,
      c(log_integral = 0, mean_fraction = 0),
      slope = slope
    )
  }

  objective <- function(slope) {
    centered <- moments(slope)["log_integral", ] - log_t0
    sum((centered - mean(centered))^2)
  }

  lower <- slope_bounds[[1L]]
  upper <- slope_bounds[[2L]]
  span <- upper - lower
  grid <- seq(lower, upper, length.out = 1001L)
  grid_log_integrals <- .retention_grid_log_integrals(exposures, grid)
  centered <- grid_log_integrals - log_t0
  centered <- centered - rowMeans(centered)
  grid_objective <- rowSums(centered^2)

  flat_tolerance <- 1e-12 * max(1, max(abs(grid_objective)))
  if (diff(range(grid_objective)) <= flat_tolerance) {
    cli::cli_abort(
      "The LSS slope is ambiguous: the bounded objective is effectively flat.",
      class = "measure_retention_calibration_error"
    )
  }
  # Refine every sampled basin, including the first and last intervals.
  # A slope inside an end interval can be closer to the bound than to
  # the first interior grid point without actually being constrained.
  last <- length(grid)
  candidates <- which(
    grid_objective <= c(Inf, grid_objective[-last]) &
      grid_objective <= c(grid_objective[-1L], Inf)
  )
  groups <- cumsum(c(TRUE, diff(candidates) > 1L))
  minima <- lapply(split(candidates, groups), function(indices) {
    bracket <- grid[c(max(1L, min(indices) - 1L), min(last, max(indices) + 1L))]
    optimum <- stats::optimize(objective, bracket, tol = 1e-10)
    # optimize() need not visit the endpoints themselves.
    slopes <- c(optimum$minimum, bracket)
    losses <- c(optimum$objective, vapply(bracket, objective, numeric(1)))
    i <- which.min(losses)
    c(slope = slopes[[i]], loss = losses[[i]])
  })
  minima <- do.call(rbind, minima)
  best <- minima[which.min(minima[, "loss"]), ]
  comparable <- minima[, "loss"] - best[["loss"]] <=
    1e-6 * max(1, best[["loss"]])
  if (diff(range(minima[comparable, "slope"])) > max(1e-8, 1e-7 * span)) {
    cli::cli_abort(
      "The LSS slope is ambiguous. Multiple minima have similar residual sums of squares.",
      class = "measure_retention_calibration_error"
    )
  }

  # 1e-6 absolute or 1e-4 of the requested span marks a binding bound.
  bound_tolerance <- max(1e-6, 1e-4 * span)
  if (
    best[["slope"]] - lower <= bound_tolerance ||
      upper - best[["slope"]] <= bound_tolerance
  ) {
    cli::cli_abort(
      "The LSS slope is bound by {.arg slope_bounds}.",
      class = "measure_retention_calibration_error"
    )
  }

  best_moments <- moments(best[["slope"]])
  centered <- unname(best_moments["log_integral", ]) - log_t0
  ln_k0 <- mean(centered)
  residuals <- centered - ln_k0
  if (!is.finite(ln_k0) || ln_k0 <= -100 || ln_k0 >= 100) {
    cli::cli_abort(
      "The fitted {.field ln_k0} must lie strictly inside (-100, 100).",
      class = "measure_retention_calibration_error"
    )
  }

  mean_fraction <- unname(best_moments["mean_fraction", ])
  if (diff(range(mean_fraction)) < 1e-5) {
    cli::cli_abort(
      "The LSS slope is poorly determined: weighted fractions are nearly identical.",
      class = "measure_retention_calibration_error"
    )
  }
  jacobian <- cbind(ln_k0 = rep(-1, length(exposures)), slope = mean_fraction)
  condition_number <- kappa(jacobian, exact = TRUE)
  if (!is.finite(condition_number) || condition_number > 1e8) {
    cli::cli_abort(
      "The LSS calibration Jacobian is ill-conditioned.",
      class = "measure_retention_calibration_error"
    )
  }

  sigma <- sqrt(sum(residuals^2) / (length(exposures) - 2L))
  covariance <- sigma^2 * chol2inv(qr.R(qr(jacobian)))
  dimnames(covariance) <- list(c("ln_k0", "slope"), c("ln_k0", "slope"))
  list(
    ln_k0 = unname(ln_k0),
    slope = unname(best[["slope"]]),
    residuals = unname(residuals),
    mean_fraction = unname(mean_fraction),
    covariance = covariance,
    condition_number = unname(condition_number),
    sigma = unname(sigma)
  )
}
