# Internal quadratic log-transport calibration calculations.

.retention_quadratic_design <- function(jacobian) {
  if (nrow(jacobian) < 3L || !all(is.finite(jacobian))) {
    cli::cli_abort(
      "A quadratic fit needs at least three in-window peaks with finite sensitivities.",
      class = "measure_retention_calibration_error"
    )
  }
  qr_design <- qr(jacobian, tol = 1e-10)
  if (qr_design$rank < 3L) {
    cli::cli_abort(
      "The quadratic calibration design is rank deficient.",
      class = "measure_retention_calibration_error"
    )
  }
  condition_number <- kappa(jacobian, exact = TRUE)
  if (!is.finite(condition_number) || condition_number > 1e8) {
    cli::cli_abort(
      "The quadratic calibration Jacobian is ill-conditioned.",
      class = "measure_retention_calibration_error"
    )
  }
  unname(condition_number)
}

.retention_quadratic_calibrate <- function(
  exposures,
  hold_up_time,
  slope_bounds
) {
  if (length(exposures) < 4L) {
    cli::cli_abort(
      "At least four observed retention times are required for quadratic calibration.",
      class = "measure_retention_calibration_error"
    )
  }

  quadrature <- lapply(exposures, .retention_quadrature)
  log_t0 <- log(hold_up_time)

  # At a given slope and curvature, the mean log integral determines
  # the intercept. Reuse each evaluation for the gradient requested by optim.
  cache <- new.env(parent = emptyenv())
  evaluate <- function(parameters) {
    if (identical(parameters, cache$parameters)) {
      return(cache$result)
    }
    moments <- vapply(
      quadrature,
      .retention_quadratic_statistics,
      c(log_integral = 0, mean_fraction = 0, mean_square = 0),
      slope = parameters[[1L]],
      curvature = parameters[[2L]]
    )
    log_integral <- moments["log_integral", ]
    mean_fraction <- moments["mean_fraction", ]
    mean_square <- moments["mean_square", ]
    centered <- log_integral - log_t0
    ln_k0 <- mean(centered)
    residuals <- centered - ln_k0
    derivative_slope <- mean_fraction - mean(mean_fraction)
    derivative_curvature <- -mean_square + mean(mean_square)
    cache$parameters <- parameters
    cache$result <- list(
      loss = sum(residuals^2),
      gradient = c(
        slope = 2 * sum(residuals * derivative_slope),
        curvature = 2 * sum(residuals * derivative_curvature)
      ),
      ln_k0 = ln_k0,
      residuals = residuals,
      mean_fraction = mean_fraction,
      mean_square = mean_square
    )
    cache$result
  }
  objective <- function(parameters) evaluate(parameters)$loss
  gradient <- function(parameters) evaluate(parameters)$gradient

  starts <- expand.grid(
    slope = c(slope_bounds, mean(slope_bounds)),
    curvature = c(-50, 0, 50)
  )
  fits <- lapply(seq_len(nrow(starts)), function(i) {
    stats::optim(
      as.numeric(starts[i, ]),
      objective,
      gradient,
      method = "L-BFGS-B",
      lower = c(slope_bounds[[1L]], -50),
      upper = c(slope_bounds[[2L]], 50),
      control = list(factr = 1, pgtol = 1e-12, maxit = 1000L)
    )
  })
  fits <- Filter(function(x) x$convergence == 0L && is.finite(x$value), fits)
  if (!length(fits)) {
    cli::cli_abort(
      "The bounded quadratic calibration optimizer did not converge.",
      class = "measure_retention_calibration_error"
    )
  }
  losses <- vapply(fits, `[[`, numeric(1), "value")
  parameters <- vapply(fits, `[[`, numeric(2), "par")
  optimum <- which.min(losses)
  best <- evaluate(parameters[, optimum])
  comparable <- losses - best$loss <= 1e-6 * max(1, best$loss)
  if (
    diff(range(parameters[1L, comparable])) >
      max(1e-8, 1e-7 * diff(slope_bounds)) ||
      diff(range(parameters[2L, comparable])) > 1e-5
  ) {
    cli::cli_abort(
      "The quadratic calibration is ambiguous. Multiple minima have similar residual sums of squares.",
      class = "measure_retention_calibration_error"
    )
  }

  slope <- parameters[1L, optimum]
  curvature <- parameters[2L, optimum]
  slope_tolerance <- max(1e-6, 1e-4 * diff(slope_bounds))
  if (
    slope - slope_bounds[[1L]] <= slope_tolerance ||
      slope_bounds[[2L]] - slope <= slope_tolerance ||
      50 - abs(curvature) <= 0.01
  ) {
    cli::cli_abort(
      "The quadratic calibration coefficient is bound by the requested bounds.",
      class = "measure_retention_calibration_error"
    )
  }
  if (!is.finite(best$ln_k0) || best$ln_k0 <= -100 || best$ln_k0 >= 100) {
    cli::cli_abort(
      "The fitted {.field ln_k0} must lie strictly inside (-100, 100).",
      class = "measure_retention_calibration_error"
    )
  }

  jacobian <- cbind(
    ln_k0 = rep(-1, length(exposures)),
    slope = best$mean_fraction,
    curvature = -best$mean_square
  )
  condition_number <- .retention_quadratic_design(jacobian)
  sigma <- sqrt(best$loss / (length(exposures) - 3L))
  covariance <- sigma^2 * chol2inv(qr.R(qr(jacobian)))
  dimnames(covariance) <- list(colnames(jacobian), colnames(jacobian))
  list(
    ln_k0 = unname(best$ln_k0),
    slope = unname(slope),
    curvature = unname(curvature),
    residuals = unname(best$residuals),
    mean_fraction = unname(best$mean_fraction),
    mean_square = unname(best$mean_square),
    covariance = covariance,
    condition_number = unname(condition_number),
    sigma = unname(sigma)
  )
}
