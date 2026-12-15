# Internal quadratic-solvent-strength retention calculations.

.retention_quadratic_gauss <- local({
  n <- 32L
  i <- seq_len(n - 1L)
  jacobi <- matrix(0, nrow = n, ncol = n)
  off <- i / sqrt(4 * i^2 - 1)
  jacobi[cbind(i, i + 1L)] <- off
  jacobi[cbind(i + 1L, i)] <- off
  eig <- eigen(jacobi, symmetric = TRUE)
  ord <- order(eig$values)
  list(
    node = unname(eig$values[ord]),
    weight = unname(2 * eig$vectors[1, ord]^2)
  )
})

# Split changing-composition segments before applying the fixed rule. Holds
# remain one exact cell; the rule is independent of coefficients so the same
# nodes and time weights can be reused by calibration.
.retention_quadratic_cells <- function(exposure) {
  delta <- exposure$end - exposure$start
  # A 0.1 fraction step limits the change in the exponent to 60 even
  # for the cubic width moment at the most extreme allowed coefficients.
  count <- pmax(1L, ceiling(abs(delta) * 10))
  width <- rep(delta / count, count)
  start <- rep(exposure$start, count) + width * (sequence(count) - 1L)
  list(
    duration = rep(exposure$duration / count, count),
    start = start,
    end = start + width
  )
}

.retention_quadratic_nodes <- function(cells) {
  x <- (.retention_quadratic_gauss$node + 1) / 2
  values <- lapply(seq_along(cells$duration), function(i) {
    if (cells$start[[i]] == cells$end[[i]]) {
      return(list(fraction = cells$start[[i]], weight = cells$duration[[i]]))
    }
    list(
      fraction = cells$start[[i]] + (cells$end[[i]] - cells$start[[i]]) * x,
      weight = cells$duration[[i]] * .retention_quadratic_gauss$weight / 2
    )
  })
  list(
    fraction = unname(unlist(lapply(values, `[[`, "fraction"))),
    weight = unname(unlist(lapply(values, `[[`, "weight")))
  )
}

.retention_quadrature <- function(exposure) {
  result <- .retention_quadratic_nodes(.retention_quadratic_cells(exposure))
  if (
    !all(is.finite(result$fraction)) ||
      !all(is.finite(result$weight)) ||
      any(result$weight <= 0)
  ) {
    .retention_numerical_error(
      "Retention quadrature is outside the numerical range."
    )
  }
  result
}

.retention_quadratic_exponent <- function(fraction, slope, curvature) {
  slope * fraction - curvature * fraction^2
}

.retention_quadratic_moment <- function(exposure, slope, curvature) {
  .retention_quadratic_statistics(
    .retention_quadrature(exposure),
    slope,
    curvature
  )
}

.retention_quadratic_statistics <- function(nodes, slope, curvature) {
  fraction <- nodes$fraction
  log_weight <- log(nodes$weight) +
    .retention_quadratic_exponent(fraction, slope, curvature)
  scale <- max(log_weight)
  weighted <- exp(log_weight - scale)
  total <- sum(weighted)
  if (!is.finite(total) || total <= 0) {
    .retention_numerical_error(
      "A quadratic retention moment is outside the numerical range."
    )
  }
  c(
    log_integral = scale + log(total),
    mean_fraction = sum(weighted * fraction) / total,
    mean_square = sum(weighted * fraction^2) / total
  )
}

# The same routine evaluates a complete cell and a prefix while retaining the
# global log scale used by transport. A steep late segment cannot therefore
# make a local crossing appear to be at the acquisition endpoint.
.retention_quadratic_cell_integral <- function(
  elapsed,
  duration,
  start,
  end,
  slope,
  curvature,
  scale
) {
  if (elapsed <= 0) {
    return(0)
  }
  if (start == end) {
    return(
      elapsed *
        exp(.retention_quadratic_exponent(start, slope, curvature) - scale)
    )
  }
  x <- (.retention_quadratic_gauss$node + 1) / 2
  fraction <- start + (end - start) * x * elapsed / duration
  sum(
    elapsed *
      .retention_quadratic_gauss$weight /
      2 *
      exp(.retention_quadratic_exponent(fraction, slope, curvature) - scale)
  )
}

.retention_quadratic_transport <- function(method, ln_k0, slope, curvature) {
  if (curvature == 0) {
    return(.retention_transport(method, ln_k0, slope))
  }
  transit <- method$hold_up_time + method$detector_delay
  acquisition_end <- max(method$time)
  if (acquisition_end <= transit) {
    return(NA_real_)
  }
  exposure <- .retention_exposure(method, acquisition_end)
  cells <- .retention_quadratic_cells(exposure)
  scale <- max(.retention_quadratic_exponent(
    c(cells$start, cells$end),
    slope,
    curvature
  ))
  integrals <- vapply(
    seq_along(cells$duration),
    function(i) {
      .retention_quadratic_cell_integral(
        cells$duration[[i]],
        cells$duration[[i]],
        cells$start[[i]],
        cells$end[[i]],
        slope,
        curvature,
        scale
      )
    },
    numeric(1)
  )
  target <- method$hold_up_time * exp(ln_k0 - scale)
  if (
    !all(is.finite(integrals)) ||
      !is.finite(target) ||
      any(integrals <= 0) ||
      target <= 0
  ) {
    .retention_numerical_error(
      "Quadratic retention transport is outside the numerical range."
    )
  }
  # On a descending gradient, a small remaining integral can represent
  # many minutes. Bracket the first crossing without rounding up to the end.
  cumulative <- cumsum(integrals)
  index <- match(TRUE, cumulative >= target)
  if (is.na(index)) {
    return(NA_real_)
  }
  previous <- if (index == 1L) 0 else cumulative[[index - 1L]]
  remaining <- target - previous
  segment <- integrals[[index]]
  duration <- cells$duration[[index]]
  root <- if (remaining <= 0) {
    0
  } else if (remaining >= segment) {
    duration
  } else if (cells$start[[index]] == cells$end[[index]]) {
    duration * (remaining / segment)
  } else {
    f <- function(elapsed) {
      .retention_quadratic_cell_integral(
        elapsed,
        duration,
        cells$start[[index]],
        cells$end[[index]],
        slope,
        curvature,
        scale
      ) -
        remaining
    }
    stats::uniroot(
      f,
      c(0, duration),
      f.lower = -remaining,
      f.upper = segment - remaining,
      tol = .Machine$double.eps * transit
    )$root
  }
  elapsed <- sum(cells$duration[seq_len(index - 1L)]) + root
  result <- transit + elapsed
  if (!is.finite(result) || result <= transit) {
    .retention_numerical_error(
      "The quadratic retention time is below numerical precision."
    )
  }
  min(as.numeric(result), as.numeric(acquisition_end))
}
