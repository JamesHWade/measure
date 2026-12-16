# Positive nominal and measured widths on the same rows, validated by the
# caller. For a fixed log ratio r = log(b * sqrt(N)), profile out the
# overall log multiplier. This leaves one smooth, dimensionless search.
.retention_fit_floor <- function(scale, width) {
  x <- log(scale)
  y <- log(width)
  n <- length(y)
  if (diff(range(x)) < 1e-8) {
    cli::cli_abort(
      "Nominal widths are indistinguishable. The floor cannot be identified."
    )
  }

  offsets <- function(r) {
    y - (pmax(x, r) + 0.5 * log1p(exp(-2 * abs(x - r))))
  }
  derivative <- function(r) {
    z <- offsets(r)
    # Either expression centers to the same derivative. Use the smaller
    # tail to retain precision when one term dominates every observation.
    weight <- if (r > mean(x)) {
      -stats::plogis(2 * (x - r))
    } else {
      stats::plogis(2 * (r - x))
    }
    sum((mean(z) - z) * (weight - mean(weight)))
  }
  # Beyond these limits the smaller contribution is below 2e-14 of the
  # larger one. Compare the exact boundary fits separately below.
  grid <- seq(min(x) - 16, max(x) + 16, length.out = 257L)
  slope <- vapply(grid, derivative, numeric(1))
  basins <- which(slope[-length(grid)] <= 0 & slope[-1] > 0)
  roots <- vapply(
    basins,
    function(i) {
      stats::uniroot(derivative, grid[c(i, i + 1L)], tol = 1e-11)$root
    },
    numeric(1)
  )

  loss <- function(z) sum((z - mean(z))^2)
  losses <- vapply(roots, function(r) loss(offsets(r)), numeric(1))
  zero <- loss(y - x)
  constant <- loss(y)
  best <- min(zero, constant, losses)
  tolerance <- 128 * .Machine$double.eps * max(1, zero, constant)
  if (constant <= best + tolerance) {
    cli::cli_abort(
      "The width fit has no identifiable finite plate contribution."
    )
  }
  terms <- c("offset", "floor")
  if (zero <= best + tolerance) {
    sigma <- stats::sd(y - x)
    covariance <- matrix(NA_real_, 2, 2, dimnames = list(terms, terms))
    covariance[1, 1] <- sigma^2 / n
    return(list(
      offset = mean(y - x),
      floor = 0,
      sigma = sigma,
      covariance = covariance,
      condition = NA_real_
    ))
  }
  if (sum(losses <= best + tolerance) > 1L) {
    cli::cli_abort("Multiple width floors fit the data equally well.")
  }

  r <- roots[[which.min(losses)]]
  offset <- mean(offsets(r))
  floor <- exp(offset + r)
  if (!is.finite(floor) || floor <= 0) {
    cli::cli_abort("The fitted width floor is outside the numerical range.")
  }
  # Condition the Jacobian in log units, then express the uncertainty of
  # the floor in minutes. The fitted retention curve stays fixed.
  jacobian <- cbind(stats::plogis(2 * (x - r)), stats::plogis(2 * (r - x)))
  condition <- kappa(jacobian, exact = TRUE)
  if (!is.finite(condition) || condition > 1e8) {
    cli::cli_abort("The width floor Jacobian is ill-conditioned.")
  }
  sigma <- sqrt(best / (n - 2L))
  transform <- diag(c(sigma, sigma * floor))
  covariance <- transform %*%
    chol2inv(qr.R(qr(jacobian, tol = 1e-10))) %*%
    transform
  if (!all(is.finite(covariance))) {
    cli::cli_abort("The width floor covariance is outside the numerical range.")
  }
  dimnames(covariance) <- list(terms, terms)
  list(
    offset = offset,
    floor = floor,
    sigma = sigma,
    covariance = covariance,
    condition = condition
  )
}
