# ==============================================================================
# Linear algebra and evidence statistics shared by the DAD/PDA functions
# ==============================================================================

#' Active-set Lawson-Hanson non-negative least squares: min ||A x - b||_2^2 s.t. x >= 0
#' @noRd
.nnls_vec <- function(A, b, max_iter = NULL, tol = 1e-10) {
  n <- nrow(A)
  p <- ncol(A)
  if (p == 0L) {
    return(numeric())
  }
  a_scale <- max(abs(A))
  b_scale <- max(abs(b))
  if (
    !is.finite(a_scale) ||
      a_scale <= 0 ||
      !is.finite(b_scale) ||
      b_scale <= 0
  ) {
    return(numeric(p))
  }
  A <- A / a_scale
  b <- b / b_scale

  if (p == 1L) {
    denom <- sum(A[, 1L]^2)
    val <- if (denom > 0) sum(A[, 1L] * b) / denom else 0
    return(max(0, val) * (b_scale / a_scale))
  }
  if (is.null(max_iter)) {
    max_iter <- max(5L * p, 50L)
  }

  x <- numeric(p)
  passive <- logical(p)
  AtA <- crossprod(A)
  Atb <- as.numeric(crossprod(A, b))
  iter <- 0L

  while (iter < max_iter) {
    iter <- iter + 1L
    w <- Atb - as.numeric(AtA %*% x)
    w[passive] <- -Inf
    j_max <- which.max(w)
    if (!is.finite(w[j_max]) || w[j_max] <= tol) {
      break
    }
    passive[j_max] <- TRUE

    inner <- 0L
    while (any(passive) && inner < max_iter) {
      inner <- inner + 1L
      idx <- which(passive)
      G <- AtA[idx, idx, drop = FALSE]
      rhs <- Atb[idx]
      z_sub <- tryCatch(
        solve(G, rhs),
        error = function(e) {
          # Tiny Tikhonov stabilization for near-singular candidate columns
          diag_scale <- max(diag(G), 1e-12) * 1e-10
          solve(G + diag(diag_scale, length(idx)), rhs)
        }
      )
      z <- numeric(p)
      z[idx] <- z_sub

      if (all(z[idx] > 0)) {
        x <- z
        break
      }

      neg <- idx[z[idx] <= 0]
      denom <- x[neg] - z[neg]
      alpha_vals <- ifelse(denom > 0, x[neg] / denom, 0)
      alpha <- min(alpha_vals)
      x <- x + alpha * (z - x)
      x[x < tol] <- 0
      passive[x <= tol] <- FALSE
    }
  }
  pmax(x, 0) * (b_scale / a_scale)
}

#' Non-negative least squares for every column of D
#'
#' The NNLS optimum is the ordinary least-squares solution on some subset of
#' components. With few components it is exact, and much faster, to try every
#' subset on all columns at once.
#' @noRd
.nnls_matrix <- function(C, D) {
  k <- ncol(C)
  w <- ncol(D)
  if (k > 5L) {
    return(vapply(seq_len(w), function(j) .nnls_vec(C, D[, j]), numeric(k)))
  }
  S <- matrix(0, nrow = k, ncol = w)
  norms <- sqrt(colSums(C^2))
  live <- which(is.finite(norms) & norms > 0)
  if (length(live) == 0L) {
    return(S)
  }
  unit <- sweep(C[, live, drop = FALSE], 2L, norms[live], `/`)
  G <- crossprod(unit)
  B <- crossprod(unit, D)
  X <- .nnls_solve_subset(G, B)
  done <- if (is.null(X)) logical(w) else colSums(X < 0) == 0L
  if (any(done)) {
    S[live, done] <- X[, done] / norms[live]
  }
  todo <- which(!done)
  if (length(todo) > 0L && length(live) > 0L) {
    B_left <- B[, todo, drop = FALSE]
    best_gain <- numeric(length(todo))
    best <- matrix(0, nrow = length(live), ncol = length(todo))
    for (bits in seq_len(2^length(live) - 1L)) {
      pick <- which(bitwAnd(bits, 2^(seq_along(live) - 1L)) > 0L)
      b <- B_left[pick, , drop = FALSE]
      x <- .nnls_solve_subset(G[pick, pick, drop = FALSE], b)
      if (is.null(x)) {
        next
      }
      gain <- colSums(x * b)
      better <- colSums(x < 0) == 0L & gain > best_gain
      if (any(better)) {
        best[, better] <- 0
        best[pick, better] <- x[, better]
        best_gain[better] <- gain[better]
      }
    }
    S[live, todo] <- best / norms[live]
  }
  S
}

.nnls_solve_subset <- function(G, B) {
  if (nrow(G) == 1L) {
    return(B / G[1L])
  }
  if (rcond(G) < 1e-13) {
    return(NULL)
  }
  solve(G, B)
}

#' Non-decreasing isotonic regression via Pool Adjacent Violators (PAVA)
#' @noRd
.pava_increasing <- function(y) {
  n <- length(y)
  if (n <= 1L) {
    return(y)
  }
  val <- y
  wt <- rep(1, n)
  start <- seq_len(n)
  end <- seq_len(n)
  m <- n

  i <- 1L
  while (i < m) {
    if (val[i] > val[i + 1L]) {
      new_wt <- wt[i] + wt[i + 1L]
      val[i] <- (val[i] * wt[i] + val[i + 1L] * wt[i + 1L]) / new_wt
      wt[i] <- new_wt
      end[i] <- end[i + 1L]
      # Shift remaining blocks left
      if (i + 1L < m) {
        keep <- seq.int(i + 2L, m)
        val[keep - 1L] <- val[keep]
        wt[keep - 1L] <- wt[keep]
        start[keep - 1L] <- start[keep]
        end[keep - 1L] <- end[keep]
      }
      m <- m - 1L
      if (i > 1L) {
        i <- i - 1L
      }
    } else {
      i <- i + 1L
    }
  }

  out <- numeric(n)
  for (b in seq_len(m)) {
    out[start[b]:end[b]] <- val[b]
  }
  out
}

#' Exact projection onto non-negative unimodal cone via PAVA
#' @noRd
.unimodal_pava <- function(y) {
  y <- pmax(y, 0)
  n <- length(y)
  if (n <= 2L) {
    return(y)
  }
  apex <- which.max(y)
  left <- if (apex > 1L) .pava_increasing(y[seq_len(apex)]) else y[1L]
  right <- if (apex < n) {
    rev(.pava_increasing(rev(y[seq.int(apex, n)])))
  } else {
    y[n]
  }
  out <- numeric(n)
  out[seq_len(apex)] <- left
  if (apex < n) {
    out[seq.int(apex + 1L, n)] <- right[-1L]
  }
  out[apex] <- max(left[apex], right[1L])
  pmax(out, 0)
}

#' SIMPLISMA purest-scan initialization for spectral/elution decomposition
#' @noRd
.simplisma_indices <- function(D, k, noise_offset = 0.05) {
  n_t <- nrow(D)
  if (k >= n_t) {
    return(seq_len(n_t))
  }
  row_norms <- sqrt(rowSums(D^2))
  max_norm <- max(row_norms)
  if (!is.finite(max_norm) || max_norm <= 0) {
    return(round(seq(1, n_t, length.out = k)))
  }
  alpha <- noise_offset * max_norm
  D_norm <- D / pmax(row_norms, 1e-12)

  chosen <- integer(k)
  # First pure variable: highest weighted signal intensity
  chosen[1L] <- which.max(row_norms)

  if (k == 1L) {
    return(chosen)
  }

  for (comp in seq.int(2L, k)) {
    basis <- D_norm[chosen[seq_len(comp - 1L)], , drop = FALSE]
    # Orthogonal complement energy of each candidate scan against already-chosen spectra
    qr_b <- qr(t(basis))
    Q <- qr.Q(qr_b)
    proj <- (D_norm %*% Q) %*% t(Q)
    orth_norm <- sqrt(pmax(rowSums((D_norm - proj)^2), 0))
    # Weight by signal magnitude so baseline noise scans are not picked
    score <- orth_norm * (row_norms / (row_norms + alpha))
    score[chosen[seq_len(comp - 1L)]] <- -Inf
    best <- which.max(score)
    if (!is.finite(score[best]) || score[best] <= 0) {
      remaining <- setdiff(seq_len(n_t), chosen[seq_len(comp - 1L)])
      best <- remaining[which.max(row_norms[remaining])]
    }
    chosen[comp] <- best
  }
  sort(chosen)
}

#' Pairwise cosine similarity matrix between row-vectors of S
#' @noRd
.spectral_cosine_matrix <- function(S) {
  norms <- sqrt(rowSums(S^2))
  unit <- S / pmax(norms, 1e-300)
  M <- pmin(pmax(tcrossprod(unit), -1), 1)
  diag(M) <- 1
  M
}

.trapezoid <- function(x, y) {
  sum(diff(x) * (y[-1L] + y[-length(y)]) / 2)
}

#' Noise standard deviation at each wavelength
#'
#' With a quiet time range, use the scatter about a straight line there.
#' Otherwise take fourth differences in time, which cancel most of a smooth
#' peak, or what is left after removing the leading singular vectors when that is
#' smaller over the whole array. Choosing per wavelength would favor the estimate
#' that happens to be low. First differences would count the slope of a peak as noise.
#' @noRd
.dad_wavelength_noise <- function(mat, times, noise_time_range = NULL) {
  if (!is.null(noise_time_range)) {
    .dad_check_range(noise_time_range, "noise_time_range")
    keep <- times >= noise_time_range[1] & times <= noise_time_range[2]
    if (sum(keep) < 5L) {
      cli::cli_abort(
        "{.arg noise_time_range} must cover at least 5 scans, not {sum(keep)}."
      )
    }
    quiet <- mat[keep, , drop = FALSE]
    fit <- stats::lm.fit(cbind(1, times[keep] - mean(times[keep])), quiet)
    return(unname(sqrt(
      colSums(as.matrix(fit$residuals)^2) / (sum(keep) - 2L)
    )))
  }
  n_t <- nrow(mat)
  n_w <- ncol(mat)
  order <- min(4L, n_t - 2L)
  if (order < 1L) {
    return(rep(0, n_w))
  }
  d <- diff(mat, differences = order)
  noise <- apply(d, 2L, stats::mad) / sqrt(choose(2 * order, order))
  spare <- 5L
  if (n_t >= 4L * spare && n_w >= 2L * spare + 2L) {
    s <- svd(mat, nu = spare, nv = spare)
    edge <- sqrt(n_t) + sqrt(n_w)
    # Remove only what rises above the noise: the next vectors hold the largest
    # noise, and taking them out would make the rest look too quiet.
    for (pass in 1:3) {
      r <- sum(s$d[seq_len(spare)] > 1.2 * sqrt(mean(noise^2)) * edge)
      at <- seq_len(max(r, 1L))
      left <- mat -
        s$u[, at, drop = FALSE] %*% (s$d[at] * t(s$v[, at, drop = FALSE]))
      dof <- (n_t - r) * (n_w - r) / (as.double(n_t) * n_w)
      other <- apply(left, 2L, stats::mad) / sqrt(dof)
      if (sum(other^2) >= sum(noise^2)) {
        break
      }
      noise <- other
    }
  }
  unname(noise)
}

#' Noise used for weighting, never exactly zero
#' @noRd
.dad_noise_floor <- function(noise_sd, mat) {
  floor <- max(1e-7 * max(abs(mat)), .Machine$double.xmin)
  noise_sd[!is.finite(noise_sd)] <- 0
  pmax(noise_sd, floor)
}

#' Count spectrally distinct components without assuming a peak shape
#'
#' Singular values of the noise-scaled matrix are compared with the largest one
#' expected from noise alone. `low` needs a clear excess and `high` a slight
#' one; when they differ, the data do not settle the count. Real detectors are
#' not exactly linear, so below half a percent of the main signal an excess is
#' only a possibility.
#' @noRd
.dad_rank <- function(mat, noise_sd, multiplier = 3) {
  scaled <- sweep(mat, 2L, .dad_noise_floor(noise_sd, mat), `/`)
  d <- svd(scaled, nu = 0L, nv = 0L)$d
  edge <- sqrt(nrow(mat)) + sqrt(ncol(mat))
  list(
    low = max(1L, sum(d > max(multiplier * edge, 5e-3 * d[1L]))),
    high = max(1L, sum(d > max(multiplier / 2 * edge, 1e-3 * d[1L]))),
    ratio = d / edge,
    singular_values = d
  )
}

#' How much correlated residuals inflate the variance of a fitted value
#'
#' Random residuals give 1. A misfit leaves lobes that span many scans and
#' wavelengths, and each lobe carries little more information than one reading.
#' @noRd
.dad_residual_inflation <- function(R) {
  total <- sum(R^2)
  if (!is.finite(total) || total <= 0) {
    return(1)
  }
  along <- function(m) {
    n <- nrow(m)
    sum_rho <- 0
    for (lag in seq_len(n - 1L)) {
      rho <- sum(m[-seq_len(lag), ] * m[seq_len(n - lag), ]) / total
      # Stop where the correlation is lost in chance.
      if (rho < 2 / sqrt(length(m))) {
        break
      }
      sum_rho <- sum_rho + rho
    }
    1 + 2 * sum_rho
  }
  along(R) * along(t(R))
}

#' How far component areas can move when only non-negativity is known
#'
#' For each pair that overlaps in time, moves as much of one component into the other as both the
#' spectra and the profiles allow before going negative by more than twice the
#' noise. Returns the lowest and highest area of each component.
#'
#' `profile_area` holds the areas under the profiles. `response[i, j]` is the
#' response of spectrum `j` where component `i` is reported: see
#' [.dad_response_at()]. A move mixes the spectra, so what component `i` gains
#' depends on the spectrum of `j`.
#' @noRd
.dad_area_range <- function(
  C,
  S,
  profile_area,
  response,
  noise_sd,
  max_overlap = 0
) {
  areas <- profile_area * diag(response)
  low <- high <- areas
  moves <- .dad_split_moves(C, S, noise_sd, max_overlap)
  for (m in seq_len(nrow(moves))) {
    i <- moves$from[m]
    j <- moves$to[m]
    up <- moves$up[m] * profile_area[i]
    down <- moves$down[m] * profile_area[i]
    high[i] <- max(high[i], areas[i] + up * response[i, j])
    low[j] <- min(low[j], areas[j] - up * response[j, j])
    low[i] <- min(low[i], areas[i] - down * response[i, j])
    high[j] <- max(high[j], areas[j] + down * response[j, j])
  }
  list(low = pmax(low, 0), high = high)
}

#' Response of every spectrum where each component is reported
#'
#' At the channels in `at`, one per component, or added up over all of them.
#' @noRd
.dad_response_at <- function(S, at = NULL) {
  k <- nrow(S)
  if (is.null(at)) {
    matrix(rowSums(S), k, k, byrow = TRUE)
  } else {
    t(S[, at, drop = FALSE])
  }
}

#' Largest moves of one component into another that keep both non-negative
#' @noRd
.dad_split_moves <- function(C, S, noise_sd, max_overlap) {
  k <- ncol(C)
  overlap <- .dad_profile_overlap(C)
  pairs <- which(overlap > max_overlap & diag(k) == 0, arr.ind = TRUE)
  sigma_c <- sqrt(mean(noise_sd^2)) / sqrt(rowSums(S^2))
  sigma_s <- outer(1 / sqrt(colSums(C^2)), noise_sd)
  largest_ratio <- function(numerator, denominator, tol_n, tol_d) {
    use <- denominator > 3 * tol_d
    if (!any(use)) {
      return(0)
    }
    max(0, min((numerator[use] + 2 * tol_n[use]) / denominator[use]))
  }
  move <- function(m) {
    i <- pairs[m, 1L]
    j <- pairs[m, 2L]
    c(
      # S_i gains up * S_j, which takes up * C_i away from C_j.
      up = largest_ratio(
        C[, j],
        C[, i],
        rep(sigma_c[j], nrow(C)),
        sigma_c[i]
      ),
      # S_i loses down * S_j, which gives down * C_i to C_j.
      down = largest_ratio(S[i, ], S[j, ], sigma_s[i, ], sigma_s[j, ])
    )
  }
  size <- vapply(seq_len(nrow(pairs)), move, c(up = 0, down = 0))
  tibble::tibble(
    from = unname(pairs[, 1L]),
    to = unname(pairs[, 2L]),
    up = size["up", ],
    down = size["down", ]
  )
}

#' Share of the smaller profile that lies under the larger one
#' @noRd
.dad_profile_overlap <- function(C) {
  k <- ncol(C)
  out <- diag(k)
  total <- colSums(C)
  for (i in seq_len(k)) {
    for (j in seq_len(k)) {
      if (i != j && min(total[c(i, j)]) > 0) {
        out[i, j] <- sum(pmin(C[, i], C[, j])) / min(total[c(i, j)])
      }
    }
  }
  out
}

#' Standard error of component areas when the peak shape is right
#'
#' Linearizes the fit in the shape parameters and all spectra at once. The
#' spectra drop out of the normal equations in closed form, so only a small
#' matrix is inverted. `change[[i]]` holds the derivatives of profile `i`.
#' `response` is as in [.dad_area_range()], and `n_channels` counts the channels
#' added up in it.
#' @noRd
.dad_area_se <- function(
  C,
  S,
  change,
  weights,
  sigma,
  response,
  n_channels
) {
  k <- ncol(C)
  owner <- rep(seq_len(k), vapply(change, ncol, integer(1)))
  dC <- do.call(cbind, change)
  G <- crossprod(C)
  if (rcond(G) < 1e-13) {
    return(rep(Inf, k))
  }
  inner <- solve(G)
  cross <- crossprod(dC, C)
  H <- tcrossprod(S)[owner, owner] *
    (crossprod(dC) - cross %*% inner %*% t(cross))
  scale <- sqrt(pmax(diag(H), 0))
  live <- scale > 1e-8 * max(scale, 1e-300)
  basis <- eigen(
    H[live, live, drop = FALSE] / outer(scale[live], scale[live]),
    symmetric = TRUE
  )
  keep <- basis$values > 1e-10
  area <- drop(crossprod(weights, C))
  slope <- drop(crossprod(weights, dC))
  vapply(
    seq_len(k),
    function(i) {
      pull <- ifelse(owner == i, slope * response[i, i], 0) -
        drop(cross %*% inner[, i]) * area[i] * response[i, owner]
      along <- crossprod(basis$vectors[, keep], pull[live] / scale[live])
      sigma *
        sqrt(
          n_channels *
            area[i]^2 *
            inner[i, i] +
            sum(along^2 / basis$values[keep])
        )
    },
    numeric(1)
  )
}

.trapezoid_weights <- function(x) {
  step <- diff(x)
  (c(step, 0) + c(0, step)) / 2
}
