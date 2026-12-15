.retention_minutes_error <- function(message, call = rlang::caller_env()) {
  cli::cli_abort(
    message,
    class = "measure_retention_calibration_error",
    call = call
  )
}

# Keep a fixed residual vector. A trial that loses an observed crossing is
# infeasible, even if the remaining predictions have smaller errors.
.retention_minutes_trial <- function(profiles, locations, theta) {
  curvature <- if (length(theta) == 3L) theta[[3]]
  slope <- theta[[2]]
  times <- vapply(
    profiles,
    .retention_transport,
    numeric(1),
    ln_k0 = theta[[1]],
    slope = slope,
    curvature = curvature
  )
  if (!all(is.finite(times))) {
    return(NULL)
  }
  jacobian <- vapply(
    seq_along(profiles),
    function(i) {
      exposure <- .retention_exposure(profiles[[i]], times[[i]])
      moment <- .retention_moment(exposure, slope, curvature)
      final <- exposure$end[[length(exposure$end)]]
      .retention_time_gradient(moment, final, slope, curvature)
    },
    numeric(length(theta))
  )
  residuals <- locations - times
  loss <- sum(residuals^2)
  if (!all(is.finite(jacobian)) || !is.finite(loss)) {
    return(NULL)
  }
  list(value = loss, residuals = residuals, jacobian = t(jacobian))
}

.retention_refit_minutes <- function(
  profiles,
  locations,
  initial,
  slope_bounds
) {
  quadratic <- !is.null(initial$curvature)
  terms <- c("ln_k0", "slope", if (quadratic) "curvature")
  theta <- unlist(initial[terms], use.names = FALSE)
  p <- length(theta)
  lower <- c(-100, slope_bounds[[1]], if (quadratic) -50)
  upper <- c(100, slope_bounds[[2]], if (quadratic) 50)
  current <- .retention_minutes_trial(profiles, locations, theta)
  if (is.null(current)) {
    .retention_minutes_error(
      "The initial log fit must predict every observed peak inside its acquisition window."
    )
  }

  # Solve the Gauss-Newton system by QR. The component of the residual
  # in the Jacobian's column space measures the remaining linearized gain
  # in minutes, independently of coefficient scaling.
  converged <- FALSE
  for (iteration in seq_len(100L)) {
    jacobian <- current$jacobian
    design <- qr(jacobian, tol = 1e-10)
    if (design$rank < p) {
      .retention_minutes_error("The detector-time Jacobian is rank deficient.")
    }
    projected <- qr.qty(design, current$residuals)[seq_len(p)]
    gain <- sqrt(sum(projected^2))
    noise <- sqrt(current$value)
    if (gain <= max(1e-10, 1e-7 * noise)) {
      converged <- TRUE
      break
    }

    # Try the full step unless it would cross a coefficient bound.
    step <- qr.coef(design, current$residuals)
    up <- step > 0
    down <- step < 0
    alpha <- min(
      1,
      0.99 * (upper[up] - theta[up]) / step[up],
      0.99 * (lower[down] - theta[down]) / step[down]
    )
    for (halving in seq_len(30L)) {
      proposal <- theta + alpha * step
      trial <- tryCatch(
        .retention_minutes_trial(profiles, locations, proposal),
        measure_retention_numerical_error = function(error) NULL
      )
      if (!is.null(trial) && trial$value < current$value) {
        break
      }
      alpha <- alpha / 2
    }
    if (is.null(trial) || trial$value >= current$value) {
      # Crossing roundoff can hide improvements below one part in 10^12
      # of the current sum of squares. A larger stalled step is a failure.
      converged <- gain <= 1e-6 * noise
      break
    }
    theta <- proposal
    current <- trial
  }
  if (!converged) {
    .retention_minutes_error("The detector-time fit did not converge.")
  }

  tolerance <- c(0, max(1e-6, 1e-4 * diff(slope_bounds)), if (quadratic) 0.01)
  if (any(theta - lower <= tolerance | upper - theta <= tolerance)) {
    .retention_minutes_error(
      "The detector-time fit reached a coefficient bound."
    )
  }
  condition <- kappa(current$jacobian, exact = TRUE)
  if (!is.finite(condition) || condition > 1e8) {
    .retention_minutes_error("The detector-time Jacobian is ill-conditioned.")
  }
  sigma <- sqrt(current$value / (length(locations) - p))
  covariance <- sigma^2 * chol2inv(qr.R(design))
  dimnames(covariance) <- list(terms, terms)

  # Both losses report the log residual and support at the measured time.
  moments <- lapply(
    Map(.retention_exposure, profiles, locations),
    .retention_moment,
    slope = theta[[2]],
    curvature = if (quadratic) theta[[3]]
  )
  result <- as.list(theta)
  names(result) <- terms
  result$residuals <- vapply(moments, `[[`, numeric(1), "log_integral") -
    log(profiles[[1]]$hold_up_time) -
    theta[[1]]
  result$mean_fraction <- vapply(moments, `[[`, numeric(1), "mean_fraction")
  if (quadratic) {
    result$mean_square <- vapply(moments, `[[`, numeric(1), "mean_square")
  }
  result$covariance <- covariance
  result$condition_number <- unname(condition)
  result$sigma <- unname(sigma)
  result
}
