# ==============================================================================
# Native DAD decomposition: parametric variable projection and MCR-ALS
#
# Each engine returns the same candidate: k, C (time by component), S
# (component by wavelength), params, converged, iterations and message.
# ==============================================================================

.dad_native_shapes <- c(
  "bemg",
  "emg",
  "fraser_suzuki",
  "ghvl",
  "bigaussian",
  "gaussian"
)

.dad_candidate <- function(
  k,
  C = NULL,
  S = NULL,
  params = NULL,
  converged = NA,
  iterations = NA_integer_,
  message = character(),
  error = NULL
) {
  list(
    k = as.integer(k),
    C = C,
    S = S,
    params = params,
    converged = converged,
    iterations = iterations,
    message = as.character(message),
    error = error
  )
}

#' Bounds for the free parameters of one peak; the spectrum carries the height
#' @noRd
.dad_shape_bounds <- function(model, times) {
  free <- setdiff(model$param_names, "height")
  span <- diff(range(times))
  narrowest <- 0.5 * stats::median(diff(times))
  lower <- upper <- stats::setNames(numeric(length(free)), free)
  for (name in free) {
    limits <- if (name == "center") {
      range(times)
    } else if (startsWith(name, "width")) {
      c(narrowest, span / 2)
    } else if (startsWith(name, "tau")) {
      c(0, span / 2)
    } else if (name == "distortion") {
      c(-20, 20)
    } else {
      c(-1.2, 1.2)
    }
    lower[name] <- limits[1]
    upper[name] <- limits[2]
  }
  list(free = free, lower = lower, upper = upper)
}

.dad_profile <- function(model, times, values, free) {
  params <- c(list(height = 1), stats::setNames(as.list(values), free))
  y <- peak_model_value(model, times, params)
  y[!is.finite(y)] <- 0
  y
}

#' Minimize over shape parameters with the gradient from variable projection
#'
#' `solve_S` returns the best spectra for given profiles. At that optimum the
#' gradient of the error only involves the profiles, so each parameter needs
#' two profile evaluations instead of two full fits.
#' @noRd
.dad_optimize_shapes <- function(
  D,
  times,
  model,
  bounds,
  start,
  solve_S,
  max_iter,
  tol
) {
  n_free <- length(bounds$free)
  k <- length(start) / n_free
  lower <- rep(bounds$lower, k)
  width <- rep(bounds$upper, k) - lower
  energy <- max(sum(D^2), .Machine$double.xmin)
  columns <- lapply(seq_len(k), function(j) (j - 1L) * n_free + seq_len(n_free))

  profiles <- function(u) {
    theta <- lower + u * width
    vapply(
      columns,
      function(at) .dad_profile(model, times, theta[at], bounds$free),
      numeric(length(times))
    )
  }
  last <- new.env(parent = emptyenv())
  state <- function(u) {
    if (!identical(u, last$u)) {
      C <- profiles(u)
      S <- solve_S(C)
      last$u <- u
      last$S <- S
      last$R <- D - C %*% S
    }
    last
  }
  objective <- function(u) sum(state(u)$R^2) / energy
  gradient <- function(u) {
    now <- state(u)
    theta <- lower + u * width
    out <- numeric(length(u))
    for (j in seq_len(k)) {
      pull <- drop(now$R %*% now$S[j, ])
      at <- columns[[j]]
      for (p in seq_len(n_free)) {
        up <- down <- u[at]
        up[p] <- min(1, up[p] + 1e-5)
        down[p] <- max(0, down[p] - 1e-5)
        step <- up[p] - down[p]
        change <- .dad_profile(
          model,
          times,
          lower[at] + up * width[at],
          bounds$free
        ) -
          .dad_profile(
            model,
            times,
            lower[at] + down * width[at],
            bounds$free
          )
        out[at[p]] <- -2 * sum(change / step * pull) / energy
      }
    }
    out
  }

  u <- pmin(pmax((start - lower) / width, 0), 1)
  used <- 0L
  value <- Inf
  converged <- FALSE
  note <- "iteration limit reached"
  # L-BFGS-B stops early on a failed line search. Restarting from there tells
  # a finished fit, which no longer improves, from an unfinished one.
  for (attempt in seq_len(5L)) {
    left <- max_iter - used
    if (left < 1L) {
      break
    }
    fit <- stats::optim(
      u,
      objective,
      gradient,
      method = "L-BFGS-B",
      lower = 0,
      upper = 1,
      control = list(
        maxit = left,
        factr = max(10, tol / .Machine$double.eps / 100)
      )
    )
    used <- used + as.integer(fit$counts[["gradient"]])
    u <- fit$par
    settled <- value - fit$value <= tol * max(fit$value, 1e-14)
    value <- fit$value
    note <- fit$message
    if (fit$convergence == 0L || (fit$convergence == 52L && settled)) {
      converged <- TRUE
      break
    }
  }
  C <- profiles(u)
  S <- solve_S(C)
  theta <- lower + u * width
  list(
    C = C,
    S = S,
    params = lapply(columns, function(at) {
      stats::setNames(as.list(theta[at]), bounds$free)
    }),
    sse = sum((D - C %*% S)^2),
    converged = converged,
    iterations = used,
    message = note
  )
}

#' Starting shapes from unmixed profiles
#' @noRd
.dad_start_from_profiles <- function(C, times, model, bounds) {
  unlist(lapply(seq_len(ncol(C)), function(j) {
    y <- C[, j]
    top <- max(y)
    if (!is.finite(top) || top <= 0) {
      return((bounds$lower + bounds$upper) / 2)
    }
    y <- y / top
    guess <- peak_model_initial_guess(model, times, y, which.max(y))
    start <- vapply(
      bounds$free,
      function(name) {
        value <- guess[[name]]
        if (is.null(value) || !is.finite(value)) {
          value <- (bounds$lower[[name]] + bounds$upper[[name]]) / 2
        }
        min(max(value, bounds$lower[[name]]), bounds$upper[[name]])
      },
      numeric(1)
    )
    alone <- .dad_optimize_shapes(
      matrix(y),
      times,
      model,
      bounds,
      start,
      function(C) .nnls_matrix(C, matrix(y)),
      max_iter = 60L,
      tol = 1e-5
    )
    unlist(alone$params[[1L]])
  }))
}

#' Starting shapes spread evenly through the signal, for peaks that share a
#' spectrum and so cannot be unmixed first
#' @noRd
.dad_start_spread <- function(D, times, k, model, bounds) {
  trace <- pmax(rowSums(D), 0)
  share <- cumsum(trace) / max(sum(trace), .Machine$double.xmin)
  at <- vapply(
    (seq_len(k) - 0.5) / k,
    function(q) times[which(share >= q)[1L]],
    numeric(1)
  )
  center <- sum(times * trace) / sum(trace)
  spread <- rep(sqrt(sum(trace * (times - center)^2) / sum(trace)) / k, k)
  # Separate maxima say more about where the peaks are, and how wide.
  found <- .dad_find_maxima(times, trace, 0.02 * max(trace))$maxima
  if (nrow(found) >= k) {
    found <- found[order(found$prominence, decreasing = TRUE)[seq_len(k)], ]
    found <- found[order(found$at), ]
    at <- times[found$at]
    known <- is.finite(found$fwhm)
    spread[known] <- found$fwhm[known] / 2.355
  }
  unlist(lapply(seq_len(k), function(j) {
    start <- vapply(
      bounds$free,
      function(name) {
        if (name == "center") {
          at[j]
        } else if (startsWith(name, "width")) {
          spread[j]
        } else if (startsWith(name, "tau")) {
          spread[j] / 5
        } else {
          0
        }
      },
      numeric(1)
    )
    pmin(pmax(start, bounds$lower), bounds$upper)
  }))
}

#' Look for a different split that the same peak shape fits equally well
#'
#' Starts from the ends of the range that non-negativity allows. Returns the
#' areas of the solution that differs most, or NULL.
#' @noRd
.dad_other_split <- function(D, times, C, S, shape, noise_sd, settings) {
  model <- create_peak_model(
    if (shape == "bigaussian_tailing") "bemg" else shape
  )
  bounds <- .dad_shape_bounds(model, times)
  area <- function(C, S) {
    drop(crossprod(.trapezoid_weights(times), C)) * rowSums(S)
  }
  own <- area(C, S)
  sse <- sum((D - C %*% S)^2)
  margin <- stats::qchisq(0.999, length(bounds$free) * ncol(C)) *
    .dad_residual_inflation(D - C %*% S) *
    sse /
    length(D)
  moves <- .dad_split_moves(C, S, noise_sd, settings$max_overlap)
  size <- pmax(moves$up, moves$down) * own[moves$from]
  moves <- moves[order(size, decreasing = TRUE), ]
  moves <- moves[seq_len(min(nrow(moves), 4L)), ]
  found <- NULL
  largest <- settings$max_area_shift
  for (m in seq_len(nrow(moves))) {
    for (step in c(-moves$up[m], moves$down[m])) {
      start <- C
      to <- moves$to[m]
      start[, to] <- pmax(C[, to] + step * C[, moves$from[m]], 0)
      fit <- .dad_optimize_shapes(
        D,
        times,
        model,
        bounds,
        .dad_start_from_profiles(start, times, model, bounds),
        function(C) .nnls_matrix(C, D),
        max_iter = 150L,
        tol = 1e-6
      )
      first <- order(times[apply(fit$C, 2L, which.max)])
      areas <- area(fit$C, fit$S)[first]
      shift <- max(abs(areas / pmax(own, 1e-300) - 1))
      if (fit$sse <= sse + margin && shift > largest) {
        largest <- shift
        found <- areas
      }
    }
  }
  found
}

#' Derivatives of each profile with respect to its shape parameters
#'
#' MOCCA2 does not return its parameters, so the same shape is fitted to each of
#' its profiles first.
#' @noRd
.dad_profile_changes <- function(C, times, shape, params = NULL) {
  model <- create_peak_model(
    if (shape == "bigaussian_tailing") "bemg" else shape
  )
  bounds <- .dad_shape_bounds(model, times)
  free <- bounds$free
  theta <- if (is.null(params)) {
    .dad_start_from_profiles(C, times, model, bounds)
  } else {
    unlist(lapply(params, function(p) unlist(p[free])))
  }
  lapply(seq_len(ncol(C)), function(j) {
    at <- theta[(j - 1L) * length(free) + seq_along(free)]
    base <- .dad_profile(model, times, at, free)
    size <- sum(base * C[, j]) / max(sum(base^2), 1e-300)
    vapply(
      seq_along(free),
      function(p) {
        h <- 1e-5 * (bounds$upper[p] - bounds$lower[p])
        up <- down <- at
        up[p] <- min(bounds$upper[p], at[p] + h)
        down[p] <- max(bounds$lower[p], at[p] - h)
        size *
          (.dad_profile(model, times, up, free) -
            .dad_profile(model, times, down, free)) /
          (up[p] - down[p])
      },
      numeric(length(times))
    )
  })
}

.dad_fit_parametric <- function(
  D,
  times,
  k,
  shape,
  max_iter,
  tol,
  refine = FALSE
) {
  model <- create_peak_model(shape)
  bounds <- .dad_shape_bounds(model, times)
  warm <- .dad_fit_mcr_als(D, times, k, TRUE, max_iter = 60L, tol = 1e-5)
  starts <- list(.dad_start_from_profiles(warm$C, times, model, bounds))
  if (k > 1L) {
    starts <- c(starts, list(.dad_start_spread(D, times, k, model, bounds)))
  }
  fits <- lapply(starts, function(start) {
    .dad_optimize_shapes(
      D,
      times,
      model,
      bounds,
      start,
      function(C) .nnls_matrix(C, D),
      max_iter,
      tol
    )
  })
  fit <- fits[[which.min(vapply(fits, `[[`, numeric(1), "sse"))]]
  if (refine) {
    C <- t(.nnls_matrix(t(fit$S), t(D)))
    return(.dad_candidate(
      k,
      C,
      .nnls_matrix(C, D),
      converged = fit$converged,
      iterations = fit$iterations,
      message = fit$message
    ))
  }
  params <- lapply(seq_len(k), function(j) {
    c(list(height = sqrt(sum(fit$S[j, ]^2))), fit$params[[j]])[
      model$param_names
    ]
  })
  .dad_candidate(
    k,
    fit$C,
    fit$S,
    params,
    fit$converged,
    fit$iterations,
    fit$message
  )
}

#' Constrained MCR-ALS with SIMPLISMA starts from scans and from wavelengths
#'
#' Selective wavelengths often exist when no scan is pure, so both starts are
#' tried. When they fit equally well, the one with more distinct spectra wins.
#' @noRd
.dad_fit_mcr_als <- function(
  D,
  times,
  k,
  unimodality = TRUE,
  max_iter = 300L,
  tol = 1e-6
) {
  n_w <- ncol(D)
  sse_floor <- max(sum(D^2) * .Machine$double.eps, .Machine$double.xmin)
  unit_rows <- function(S) {
    norms <- sqrt(rowSums(S^2))
    S[norms > 0, ] <- S[norms > 0, , drop = FALSE] / norms[norms > 0]
    S[norms <= 0, ] <- 1 / sqrt(n_w)
    S
  }
  shape_profiles <- function(C) {
    if (unimodality) {
      for (j in seq_len(k)) {
        C[, j] <- .unimodal_pava(C[, j])
      }
    }
    C
  }
  run <- function(S) {
    previous <- Inf
    converged <- FALSE
    for (iter in seq_len(max_iter)) {
      C <- shape_profiles(t(.nnls_matrix(t(S), t(D))))
      S <- .nnls_matrix(C, D)
      norms <- sqrt(rowSums(S^2))
      live <- norms > 0
      S[live, ] <- S[live, , drop = FALSE] / norms[live]
      C[, live] <- sweep(C[, live, drop = FALSE], 2L, norms[live], `*`)
      sse <- sum((D - C %*% S)^2)
      if (
        is.finite(previous) &&
          abs(previous - sse) / max(previous, sse_floor) < tol
      ) {
        converged <- TRUE
        break
      }
      # Nothing is left to fit in an exact array.
      if (sse <= sse_floor) {
        converged <- TRUE
        break
      }
      previous <- sse
    }
    c(
      .dad_candidate(
        k,
        C,
        S,
        converged = converged,
        iterations = iter,
        message = if (converged) {
          "relative change below the tolerance"
        } else {
          "iteration limit reached"
        }
      ),
      list(sse = sse)
    )
  }

  from_scans <- run(unit_rows(pmax(
    D[.simplisma_indices(D, k), , drop = FALSE],
    0
  )))
  if (k == 1L) {
    return(from_scans)
  }
  C <- shape_profiles(pmax(D[, .simplisma_indices(t(D), k), drop = FALSE], 0))
  from_wavelengths <- run(unit_rows(.nnls_matrix(C, D)))

  sse <- c(from_scans$sse, from_wavelengths$sse)
  tied <- abs(diff(sse)) / max(min(sse), sse_floor) < 0.05
  if (!tied) {
    return(list(from_scans, from_wavelengths)[[which.min(sse)]])
  }
  closest <- function(fit) {
    max(.spectral_cosine_matrix(fit$S)[upper.tri(diag(k))])
  }
  if (closest(from_wavelengths) <= closest(from_scans)) {
    from_wavelengths
  } else {
    from_scans
  }
}

#' Refit profiles with one maximum each and every spectrum held fixed
#'
#' Each profile in turn is fitted to what the others leave, then made unimodal
#' by the same step as in the first MCR-ALS fit. That step is not an exact
#' least-squares projection, so a cycle can raise the error a little. The best
#' cycle is returned.
#' @noRd
.dad_refit_unimodal <- function(D, S, C, max_iter, tol) {
  k <- nrow(S)
  sse_floor <- max(sum(D^2) * .Machine$double.eps, .Machine$double.xmin)
  overlap <- tcrossprod(S)
  target <- tcrossprod(D, S)
  C <- apply(C, 2L, .unimodal_pava)
  best <- C
  best_sse <- sum((D - C %*% S)^2)
  converged <- FALSE
  for (iter in seq_len(max_iter)) {
    for (j in seq_len(k)) {
      others <- C[, -j, drop = FALSE] %*% overlap[-j, j]
      C[, j] <- .unimodal_pava(
        drop(target[, j] - others) / overlap[j, j]
      )
    }
    sse <- sum((D - C %*% S)^2)
    converged <- best_sse - sse <= tol * max(best_sse, sse_floor)
    if (sse < best_sse) {
      best <- C
      best_sse <- sse
    }
    if (converged) {
      break
    }
  }
  .dad_candidate(
    k,
    best,
    S,
    converged = converged,
    iterations = iter,
    message = "unimodal fit with fixed spectra"
  )
}

#' Refit shapes with every spectrum held fixed
#'
#' Only one height per component is free, so the error for given profiles is a
#' small non-negative least-squares problem.
#' @noRd
.dad_refit_native <- function(
  D,
  times,
  S,
  shape,
  start_C,
  max_iter,
  tol,
  unimodality = FALSE
) {
  k <- nrow(S)
  if (is.na(shape)) {
    C <- t(.nnls_matrix(t(S), t(D)))
    if (unimodality) {
      return(.dad_refit_unimodal(D, S, C, max_iter, tol))
    }
    return(.dad_candidate(k, C, S, converged = TRUE, message = "linear fit"))
  }
  model <- create_peak_model(shape)
  bounds <- .dad_shape_bounds(model, times)
  heights <- function(C) {
    G <- crossprod(C) * tcrossprod(S)
    b <- rowSums(crossprod(C, D) * S)
    # A Cholesky factor turns the normal equations back into least squares.
    root <- tryCatch(chol(G), error = function(e) NULL)
    if (is.null(root)) {
      root <- chol(G + diag(max(diag(G)) * 1e-10, k))
    }
    drop(.nnls_matrix(root, matrix(backsolve(root, b, transpose = TRUE))))
  }
  fit <- .dad_optimize_shapes(
    D,
    times,
    model,
    bounds,
    .dad_start_from_profiles(start_C, times, model, bounds),
    function(C) heights(C) * S,
    max_iter,
    tol
  )
  params <- lapply(seq_len(k), function(j) {
    c(list(height = sqrt(sum(fit$S[j, ]^2))), fit$params[[j]])[
      model$param_names
    ]
  })
  .dad_candidate(
    k,
    fit$C,
    fit$S,
    params,
    fit$converged,
    fit$iterations,
    fit$message
  )
}
