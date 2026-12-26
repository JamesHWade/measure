# ==============================================================================
# 2D DAD/PDA Spectral Purity, Evolving Factor Analysis & Multi-Component
# Chromatographic Deconvolution (MOCCA2 / Empower PDA / MCR-ALS)
#
# Provides:
# - measure_dad_purity(): noise-calibrated spectral angle vs purity threshold,
#   SVD / Gavish-Donoho rank estimation, and Fixed-Size Moving Window EFA
# - measure_dad_deconvolve(): MOCCA2-grade variable-projection parametric
#   deconvolution (BEMG/EMG/Fraser-Suzuki/Bi-Gaussian/Gaussian + NNLS spectra)
#   and constrained MCR-ALS (SIMPLISMA init + NNLS + PAVA unimodality)
# ==============================================================================

# ------------------------------------------------------------------------------
# Internal linear algebra & chemometric primitives (zero external dependencies)
# ------------------------------------------------------------------------------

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

#' Solve min_{S >= 0} ||D - C %*% S||_F^2 column-by-column via NNLS
#' @noRd
.nnls_matrix <- function(C, D) {
  k <- ncol(C)
  w <- ncol(D)
  S <- matrix(0, nrow = k, ncol = w)
  for (j in seq_len(w)) {
    S[, j] <- .nnls_vec(C, D[, j])
  }
  S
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

#' Coerce matrix or measure_acquisition DAD array to validated (times, wavelengths, matrix)
#' @noRd
.extract_dad_matrix <- function(
  data,
  times = NULL,
  wavelengths = NULL,
  array_id = NULL,
  time_axis = 1L,
  time_range = NULL,
  wavelength_range = NULL,
  blank = NULL,
  baseline = c("none", "linear", "arpls", "als"),
  baseline_lambda = 1e5
) {
  baseline <- rlang::arg_match(baseline)
  saturated_mat <- NULL
  time_unit <- NA_character_
  wavelength_unit <- NA_character_
  value_unit <- NA_character_

  if (inherits(data, "measure_acquisition")) {
    arrays <- data$arrays
    if (nrow(arrays) == 0L) {
      cli::cli_abort(
        "The supplied {.cls measure_acquisition} contains no 2D arrays."
      )
    }
    idx <- if (is.null(array_id)) {
      if (nrow(arrays) > 1L) {
        cli::cli_abort(
          "Multiple arrays exist in {.arg data}; specify {.arg array_id}."
        )
      }
      1L
    } else {
      m <- match(array_id, arrays$array_id)
      if (is.na(m)) {
        cli::cli_abort("Array {.val {array_id}} not found in {.arg data}.")
      }
      m
    }
    arr <- arrays$.measures[[idx]]
    sat <- arrays$.saturated[[idx]]
    dim_units <- attr(arr, "dim_units", exact = TRUE)
    wl_axis <- 3L - as.integer(time_axis)
    if (length(dim_units) == 2L) {
      time_unit <- dim_units[[time_axis]]
      wavelength_unit <- dim_units[[wl_axis]]
    }
    stream_pos <- match(arrays$stream_id[[idx]], data$streams$stream_id)
    if (!is.na(stream_pos)) {
      value_unit <- data$streams$value_unit[[stream_pos]]
    }
    t_raw <- as.numeric(arr[[paste0("location_", time_axis)]])
    w_raw <- as.numeric(arr[[paste0("location_", wl_axis)]])
    v_raw <- as.numeric(arr$value)

    times <- sort(unique(t_raw))
    wavelengths <- sort(unique(w_raw))
    mat <- matrix(NA_real_, nrow = length(times), ncol = length(wavelengths))
    saturated_mat <- matrix(
      FALSE,
      nrow = length(times),
      ncol = length(wavelengths)
    )
    ti <- match(t_raw, times)
    wi <- match(w_raw, wavelengths)
    cell_key <- (ti - 1L) * length(wavelengths) + wi
    if (anyDuplicated(cell_key)) {
      cli::cli_abort(
        "The DAD array contains duplicate (time, wavelength) coordinate pairs; deduplicate or aggregate coordinates before analysis."
      )
    }
    mat[cbind(ti, wi)] <- v_raw
    if (length(sat) == length(v_raw)) {
      saturated_mat[cbind(ti, wi)] <- isTRUE_vec <- !is.na(sat) &
        as.logical(sat)
    }
    if (anyNA(mat)) {
      cli::cli_abort(
        "The DAD array has missing cells on the time x wavelength grid; interpolate or crop to a complete grid first."
      )
    }
  } else if (is.matrix(data) && is.numeric(data)) {
    mat <- data
    if (is.null(times)) {
      rn <- suppressWarnings(as.numeric(rownames(mat)))
      times <- if (length(rn) == nrow(mat) && all(is.finite(rn))) {
        rn
      } else {
        seq_len(nrow(mat))
      }
    }
    if (is.null(wavelengths)) {
      cn <- suppressWarnings(as.numeric(colnames(mat)))
      wavelengths <- if (length(cn) == ncol(mat) && all(is.finite(cn))) {
        cn
      } else {
        seq_len(ncol(mat))
      }
    }
  } else {
    cli::cli_abort(
      "{.arg data} must be a numeric time x wavelength matrix or a {.cls measure_acquisition} object."
    )
  }

  if (length(times) != nrow(mat) || !all(is.finite(times))) {
    cli::cli_abort(
      "{.arg times} must be finite with length equal to `nrow(data)`."
    )
  }
  if (length(wavelengths) != ncol(mat) || !all(is.finite(wavelengths))) {
    cli::cli_abort(
      "{.arg wavelengths} must be finite with length equal to `ncol(data)`."
    )
  }
  if (!all(is.finite(mat))) {
    cli::cli_abort("DAD matrix contains missing or non-finite values.")
  }

  # Ensure ascending order on both axes
  t_ord <- order(times)
  w_ord <- order(wavelengths)
  times <- times[t_ord]
  wavelengths <- wavelengths[w_ord]
  mat <- mat[t_ord, w_ord, drop = FALSE]
  if (!is.null(saturated_mat)) {
    saturated_mat <- saturated_mat[t_ord, w_ord, drop = FALSE]
  }

  # Optional explicit blank subtraction (grid-checked before cropping)
  blank_subtracted <- FALSE
  if (!is.null(blank)) {
    if (!is.matrix(blank) || !is.numeric(blank)) {
      cli::cli_abort(
        "{.arg blank} must be a numeric matrix matching {.arg data}."
      )
    }
    if (!identical(dim(blank), dim(mat))) {
      cli::cli_abort(
        "{.arg blank} dimensions ({nrow(blank)} x {ncol(blank)}) must match {.arg data} ({nrow(mat)} x {ncol(mat)})."
      )
    }
    if (!all(is.finite(blank))) {
      cli::cli_abort("{.arg blank} contains missing or non-finite values.")
    }
    mat <- mat - blank[t_ord, w_ord, drop = FALSE]
    blank_subtracted <- TRUE
  }

  # Crop to requested time/wavelength windows
  if (!is.null(time_range)) {
    if (
      length(time_range) != 2L ||
        !all(is.finite(time_range)) ||
        time_range[1] >= time_range[2]
    ) {
      cli::cli_abort(
        "{.arg time_range} must be an increasing finite pair `c(min, max)`."
      )
    }
    keep_t <- times >= time_range[1] & times <= time_range[2]
    if (sum(keep_t) < 3L) {
      cli::cli_abort(
        "Fewer than 3 time points remain within {.arg time_range}."
      )
    }
    times <- times[keep_t]
    mat <- mat[keep_t, , drop = FALSE]
    if (!is.null(saturated_mat)) {
      saturated_mat <- saturated_mat[keep_t, , drop = FALSE]
    }
  }
  if (!is.null(wavelength_range)) {
    if (
      length(wavelength_range) != 2L ||
        !all(is.finite(wavelength_range)) ||
        wavelength_range[1] >= wavelength_range[2]
    ) {
      cli::cli_abort(
        "{.arg wavelength_range} must be an increasing finite pair `c(min, max)`."
      )
    }
    keep_w <- wavelengths >= wavelength_range[1] &
      wavelengths <= wavelength_range[2]
    if (sum(keep_w) < 2L) {
      cli::cli_abort(
        "Fewer than 2 wavelengths remain within {.arg wavelength_range}."
      )
    }
    wavelengths <- wavelengths[keep_w]
    mat <- mat[, keep_w, drop = FALSE]
    if (!is.null(saturated_mat)) {
      saturated_mat <- saturated_mat[, keep_w, drop = FALSE]
    }
  }

  # Optional per-wavelength baseline correction (explicitly distinct from blank subtraction)
  if (!identical(baseline, "none")) {
    n_t <- nrow(mat)
    for (j in seq_len(ncol(mat))) {
      yj <- mat[, j]
      if (identical(baseline, "linear")) {
        b_line <- yj[1L] +
          (yj[n_t] - yj[1L]) * (times - times[1L]) / (times[n_t] - times[1L])
        mat[, j] <- yj - b_line
      } else if (identical(baseline, "arpls")) {
        mat[, j] <- yj -
          .arpls_baseline(
            yj,
            lambda = baseline_lambda,
            max_iter = 50L,
            tol = 1e-5
          )
      } else if (identical(baseline, "als")) {
        mat[, j] <- yj -
          .als_baseline(yj, lambda = baseline_lambda, p = 0.01, max_iter = 50L)
      }
    }
  }

  list(
    times = times,
    wavelengths = wavelengths,
    matrix = mat,
    saturated = saturated_mat,
    blank_subtracted = blank_subtracted,
    baseline = baseline,
    units = list(
      time = time_unit,
      wavelength = wavelength_unit,
      value = value_unit
    )
  )
}

#' Estimate per-wavelength noise SD from quiet scans or first-difference MAD
#' @noRd
.dad_wavelength_noise <- function(mat, times, noise_time_range = NULL) {
  n_w <- ncol(mat)
  if (!is.null(noise_time_range)) {
    keep <- times >= noise_time_range[1] & times <= noise_time_range[2]
    if (sum(keep) >= 3L) {
      return(apply(mat[keep, , drop = FALSE], 2L, stats::sd))
    }
  }
  vapply(
    seq_len(n_w),
    function(j) {
      s <- .chrom_mad_noise(mat[, j])
      if (is.finite(s) && s > 0) s else 0
    },
    numeric(1)
  )
}

# ------------------------------------------------------------------------------
# measure_dad_purity()
# ------------------------------------------------------------------------------

#' Assess DAD/PDA Chromatographic Spectral Purity and Local Rank (EFA)
#'
#' Evaluates spectral homogeneity across a 2D time \eqn{\times} wavelength
#' diode-array detector (DAD/PDA) peak window using noise-calibrated spectral
#' angle vs. purity threshold curves, SVD rank estimation, and Fixed-Size
#' Moving Window Evolving Factor Analysis (FSMW-EFA).
#'
#' @param data A numeric time \eqn{\times} wavelength absorbance matrix (rows =
#'   time, columns = wavelength), or a [measure_acquisition()] containing a 2D
#'   DAD array.
#' @param times Numeric vector of retention times (rows of `data`). Inferred
#'   from `rownames(data)` or row indices if omitted for a matrix.
#' @param wavelengths Numeric vector of wavelengths in nm (columns of `data`).
#'   Inferred from `colnames(data)` or column indices if omitted for a matrix.
#' @param array_id Optional array ID when `data` is a `measure_acquisition`.
#' @param time_axis Axis index (`1` or `2`) representing retention time in a
#'   `measure_acquisition` array. Default is `1L`.
#' @param time_range Optional length-2 numeric vector `c(min, max)` cropping
#'   retention time.
#' @param wavelength_range Optional length-2 numeric vector `c(min, max)`
#'   cropping wavelength.
#' @param blank Optional numeric blank matrix of identical dimensions to `data`
#'   for explicit blank subtraction prior to cropping.
#' @param baseline Per-wavelength baseline correction applied after cropping:
#'   `"none"` (default), `"linear"`, `"arpls"`, or `"als"`.
#' @param baseline_lambda Smoothness penalty for `"arpls"` or `"als"` baseline.
#' @param noise_time_range Optional length-2 numeric vector defining a quiet
#'   baseline stretch used to measure per-wavelength noise. When `NULL`, robust
#'   first-difference MAD noise is estimated per wavelength.
#' @param noise_multiplier Multiplier \eqn{z} applied to baseline noise when
#'   computing the purity angle threshold (default `3.0`).
#' @param angle_floor Minimum optical-drift floor in degrees added in
#'   quadrature to the noise threshold (default `0.2`).
#' @param min_signal_frac Fraction of peak maximum norm above which scans are
#'   evaluated for the summary purity decision (default `0.1`).
#' @param efa_window Integer window size (number of consecutive scans) for
#'   Fixed-Size Moving Window EFA (default `5L`).
#'
#' @return An object of class `measure_dad_purity` containing:
#' - `is_spectrally_homogeneous`: Logical (`TRUE` when `max_purity_ratio <= 1`
#'   and `estimated_rank <= 1`). Never proves chemical purity on its own.
#' - `purity_angle`: Maximum spectral angle (degrees) within the core peak
#'   region (`norm >= min_signal_frac * max_norm`).
#' - `purity_threshold`: Noise-calibrated threshold (degrees) at the scan with
#'   the worst purity ratio.
#' - `max_purity_ratio`: Maximum `spectral_angle / purity_threshold` within the
#'   core peak region (`> 1` indicates detectable spectral heterogeneity).
#' - `estimated_rank`: Estimated number of spectrally distinct components from
#'   singular values exceeding the Marchenko-Pastur noise edge.
#' - `singular_values`: Leading singular values of the peak matrix.
#' - `variance_explained_1`: Fraction of variance explained by rank 1.
#' - `reference_spectrum`: Unit-norm apex reference spectrum.
#' - `profile`: Tibble per scan with `time`, `total_absorbance`,
#'   `spectral_norm`, `spectral_angle`, `purity_threshold`, `purity_ratio`,
#'   `in_core`, and `efa_sv1`, `efa_sv2`, `efa_sv3`.
#' - `noise_sd`: Per-wavelength noise standard deviations.
#' - `saturated_scans`: Integer count of scans with flagged saturation.
#' - `caveat`: Explicit limitation statement (spectral homogeneity does not
#'   establish chemical purity).
#'
#' @references
#' Keller, H. R., & Massart, D. L. (1991). Peak purity control in liquid
#' chromatography with photodiode-array detection by a fixed size moving window
#' evolving factor analysis. *Analytica Chimica Acta*, 246(2), 379-390.
#'
#' Haas, C. P., et al. (2024). MOCCA2: automated chromatogram analysis with
#' bi-exponentially modified Gaussian deconvolution. *Digital Discovery*, 3.
#'
#' @family dad-analysis
#' @seealso [measure_dad_deconvolve()]
#' @export
measure_dad_purity <- function(
  data,
  times = NULL,
  wavelengths = NULL,
  array_id = NULL,
  time_axis = 1L,
  time_range = NULL,
  wavelength_range = NULL,
  blank = NULL,
  baseline = c("none", "linear", "arpls", "als"),
  baseline_lambda = 1e5,
  noise_time_range = NULL,
  noise_multiplier = 3.0,
  angle_floor = 0.2,
  min_signal_frac = 0.1,
  efa_window = 5L
) {
  baseline <- rlang::arg_match(baseline)
  ext <- .extract_dad_matrix(
    data = data,
    times = times,
    wavelengths = wavelengths,
    array_id = array_id,
    time_axis = time_axis,
    time_range = time_range,
    wavelength_range = wavelength_range,
    blank = blank,
    baseline = baseline,
    baseline_lambda = baseline_lambda
  )

  D <- ext$matrix
  t_vec <- ext$times
  w_vec <- ext$wavelengths
  n_t <- nrow(D)
  n_w <- ncol(D)

  noise_sd <- if (!is.null(noise_time_range) && !is.null(time_range)) {
    ext_noise <- .extract_dad_matrix(
      data = data,
      times = times,
      wavelengths = wavelengths,
      array_id = array_id,
      time_axis = time_axis,
      time_range = noise_time_range,
      wavelength_range = wavelength_range,
      blank = blank,
      baseline = "none"
    )
    .dad_wavelength_noise(
      ext_noise$matrix,
      ext_noise$times,
      noise_time_range = noise_time_range
    )
  } else {
    .dad_wavelength_noise(
      D,
      t_vec,
      noise_time_range = noise_time_range
    )
  }
  noise_norm <- sqrt(sum(noise_sd^2))

  row_norms <- sqrt(rowSums(D^2))
  total_abs <- rowSums(pmax(D, 0))
  max_norm <- max(row_norms)

  # Apex reference spectrum: average of scans >= 90% of apex norm
  apex_mask <- max_norm > 0 & row_norms >= 0.9 * max_norm & row_norms > 0
  if (any(apex_mask)) {
    ref_raw <- colMeans(D[apex_mask, , drop = FALSE])
    ref_norm <- sqrt(sum(ref_raw^2))
    ref_spec <- if (is.finite(ref_norm) && ref_norm > 0) {
      ref_raw / ref_norm
    } else {
      rep(0, n_w)
    }
  } else {
    ref_norm <- 0
    ref_spec <- rep(0, n_w)
  }

  # Spectral angle (degrees) and noise-calibrated purity threshold per scan
  cos_vals <- if (ref_norm > 0) {
    as.numeric(D %*% ref_spec) / pmax(row_norms, 1e-300)
  } else {
    rep(NA_real_, n_t)
  }
  cos_vals <- pmin(pmax(cos_vals, -1), 1)
  angles_deg <- ifelse(row_norms > 0, acos(cos_vals) * (180 / pi), NA_real_)

  # Noise threshold in degrees: atan(z * ||sigma|| / ||d_i||) in quadrature with floor
  noise_deg <- if (noise_norm > 0) {
    atan((noise_multiplier * noise_norm) / pmax(row_norms, 1e-300)) *
      (180 / pi) *
      sqrt(1 + (row_norms / max(ref_norm, 1e-300))^2)
  } else {
    rep(0, n_t)
  }
  thresh_deg <- sqrt(noise_deg^2 + angle_floor^2)
  purity_ratio <- angles_deg / thresh_deg

  in_core <- row_norms >= min_signal_frac * max_norm & row_norms > 0

  # SVD & noise-floor chemical rank estimation over core scans
  D_core <- D[in_core, , drop = FALSE]
  D_rank <- if (nrow(D_core) >= 2L && ncol(D_core) >= 2L) D_core else D
  sv <- svd(D_rank, nu = 0L, nv = 0L)$d
  var_exp_1 <- if (sum(sv^2) > 0) sv[1L]^2 / sum(sv^2) else NA_real_

  # Noise-whitened Marchenko-Pastur rank estimation over core scans:
  # Dividing each wavelength column by its baseline noise SD normalizes
  # heteroscedastic channel noise to unit variance so noisy channels cannot
  # inflate singular values and masquerade as extra chemical components.
  m_rank <- nrow(D_rank)
  pos_noise <- is.finite(noise_sd) & noise_sd > 0
  if (any(pos_noise)) {
    scale_floor <- max(
      1e-12 * max(abs(D_rank), na.rm = TRUE),
      .Machine$double.eps
    )
    w_sd <- ifelse(pos_noise, pmax(noise_sd, scale_floor), NA_real_)
    if (!all(pos_noise)) {
      w_sd[!pos_noise] <- max(stats::median(w_sd[pos_noise]), scale_floor)
    }
    D_white <- sweep(D_rank, 2L, w_sd, `/`)
    sv_white <- svd(D_white, nu = 0L, nv = 0L)$d
    mp_edge <- max(
      noise_multiplier * (sqrt(m_rank) + sqrt(n_w)),
      1e-3 * sv_white[1L]
    )
    est_rank <- max(1L, sum(sv_white > mp_edge))
  } else {
    est_rank <- max(1L, sum(sv > 1e-3 * sv[1L]))
  }

  # Fixed-Size Moving Window Evolving Factor Analysis (FSMW-EFA)
  efa_win <- max(3L, min(as.integer(efa_window), n_t))
  half_w <- floor(efa_win / 2L)
  efa_sv <- matrix(NA_real_, nrow = n_t, ncol = 3L)
  for (i in seq_len(n_t)) {
    lo <- max(1L, i - half_w)
    hi <- min(n_t, lo + efa_win - 1L)
    lo <- max(1L, hi - efa_win + 1L)
    sub_D <- D[lo:hi, , drop = FALSE]
    d_sub <- svd(sub_D, nu = 0L, nv = 0L)$d
    m_take <- min(3L, length(d_sub))
    efa_sv[i, seq_len(m_take)] <- d_sub[seq_len(m_take)]
  }

  core_ratios <- purity_ratio[in_core]
  if (length(core_ratios) > 0L && any(is.finite(core_ratios))) {
    worst_core_idx <- which(in_core)[which.max(core_ratios)]
    max_ratio <- purity_ratio[worst_core_idx]
    max_angle <- max(angles_deg[in_core], na.rm = TRUE)
    worst_thresh <- thresh_deg[worst_core_idx]
  } else {
    max_ratio <- NA_real_
    max_angle <- NA_real_
    worst_thresh <- NA_real_
  }

  is_homogeneous <- is.finite(max_ratio) && max_ratio <= 1.0 && est_rank <= 1L
  sat_count <- if (!is.null(ext$saturated)) {
    sum(rowSums(ext$saturated) > 0L)
  } else {
    0L
  }

  profile_tbl <- tibble::tibble(
    time = t_vec,
    total_absorbance = total_abs,
    spectral_norm = row_norms,
    spectral_angle = angles_deg,
    purity_threshold = thresh_deg,
    purity_ratio = purity_ratio,
    in_core = in_core,
    efa_sv1 = efa_sv[, 1L],
    efa_sv2 = efa_sv[, 2L],
    efa_sv3 = efa_sv[, 3L]
  )

  structure(
    list(
      is_spectrally_homogeneous = is_homogeneous,
      purity_angle = max_angle,
      purity_threshold = worst_thresh,
      max_purity_ratio = max_ratio,
      estimated_rank = est_rank,
      singular_values = sv,
      variance_explained_1 = var_exp_1,
      reference_spectrum = stats::setNames(ref_spec, as.character(w_vec)),
      wavelengths = w_vec,
      profile = profile_tbl,
      noise_sd = stats::setNames(noise_sd, as.character(w_vec)),
      saturated_scans = sat_count,
      blank_subtracted = ext$blank_subtracted,
      baseline = ext$baseline,
      units = ext$units,
      caveat = paste(
        "Spectral homogeneity does not prove chemical purity;",
        "coeluting compounds with identical UV spectra or UV-transparent",
        "interferents remain unidentifiable."
      )
    ),
    class = "measure_dad_purity"
  )
}

#' @export
print.measure_dad_purity <- function(x, ...) {
  cat("<measure_dad_purity>\n")
  cat(
    "  Status:              ",
    if (isTRUE(x$is_spectrally_homogeneous)) {
      "spectrally homogeneous (rank 1)"
    } else {
      paste0("spectrally heterogeneous (estimated rank ", x$estimated_rank, ")")
    },
    "\n",
    sep = ""
  )
  cat(
    "  Max purity angle:    ",
    round(x$purity_angle, 3),
    " deg (threshold: ",
    round(x$purity_threshold, 3),
    " deg, max ratio: ",
    round(x$max_purity_ratio, 3),
    ")\n",
    sep = ""
  )
  cat(
    "  Rank-1 variance:     ",
    round(100 * x$variance_explained_1, 3),
    "%\n",
    sep = ""
  )
  if (x$saturated_scans > 0L) {
    cat("  Saturated scans:     ", x$saturated_scans, "\n", sep = "")
  }
  invisible(x)
}

#' @export
tidy.measure_dad_purity <- function(x, ...) {
  x$profile
}

# ------------------------------------------------------------------------------
# measure_dad_deconvolve()
# ------------------------------------------------------------------------------

#' 2D DAD/PDA Multi-Component Chromatographic Deconvolution
#'
#' Resolves overlapping peaks in a 2D time \eqn{\times} wavelength diode-array
#' detector (DAD/PDA) window into pure component elution profiles and
#' non-negative UV-Vis component spectra using either MOCCA2-style variable-
#' projection parametric deconvolution or constrained MCR-ALS.
#'
#' @inheritParams measure_dad_purity
#' @param n_components Number of components to resolve: a positive integer or
#'   `"auto"` (default) to select automatically up to `max_components` using
#'   explained-variance, noise-floor, and spectral-identifiability criteria.
#' @param max_components Maximum number of components tested when
#'   `n_components = "auto"`. Default is `4L`.
#' @param method Deconvolution algorithm: `"parametric"` (default, MOCCA2
#'   variable projection with parametric elution profiles and Lawson-Hanson NNLS
#'   component spectra) or `"mcr_als"` (SIMPLISMA-initialized Alternating Least
#'   Squares with non-negativity and optional unimodality).
#' @param shape Chromatographic peak shape model for `method = "parametric"`:
#'   `"bemg"` (default, Bi-Exponentially Modified Gaussian), `"emg"`,
#'   `"fraser_suzuki"`, `"bigaussian"`, or `"gaussian"`.
#' @param unimodality Logical. Apply exact PAVA unimodality constraint to
#'   elution profiles when `method = "mcr_als"`? Default is `TRUE`.
#' @param r2_threshold Target explained variance (\eqn{R^2}) stopping threshold
#'   for automatic component selection (default `0.995`).
#' @param min_r2 Minimum \eqn{R^2} required to classify a fit as resolved
#'   (default `0.90`).
#' @param max_spectral_cosine Maximum pairwise cosine similarity between
#'   resolved component UV spectra above which components are flagged as
#'   `"unresolved_collinear"` (default `0.995`).
#' @param max_iter Maximum optimizer / ALS iterations (default `300L`).
#' @param tol Convergence tolerance (default `1e-6`).
#'
#' @return An object of class `measure_dad_deconvolution` containing:
#' - `status`: One of `"single_component"`, `"resolved"`,
#'   `"unresolved_collinear"`, or `"failed"`.
#' - `n_components`: Number of resolved components.
#' - `method`, `shape`: Algorithm and profile model used.
#' - `components`: Tibble with one row per component (`component_id`,
#'   `apex_time`, `total_area`, `relative_area`, `fwhm`, `max_wavelength`,
#'   `params`).
#' - `profiles`: Numeric matrix (`time x component`) of non-negative elution
#'   profiles scaled so `profiles %*% spectra` reconstructs the DAD matrix.
#' - `spectra`: Numeric matrix (`component x wavelength`) of unit-L2-norm
#'   non-negative pure component UV spectra.
#' - `wavelength_areas`: Numeric matrix (`component x wavelength`) of
#'   integrated component areas at each wavelength.
#' - `times`, `wavelengths`: Axis vectors.
#' - `reconstruction`, `residuals`: Reconstructed and residual DAD matrices.
#' - `r_squared`, `rmse`: Overall 2D fit diagnostics.
#' - `spectral_cosine`: Pairwise cosine similarity matrix of resolved spectra.
#' - `purity`: Embedded [measure_dad_purity()] diagnostic summary.
#' - `warnings`, `caveat`: Explicit warnings and chemical-identifiability caveat.
#'
#' @references
#' Haas, C. P., et al. (2024). MOCCA2: automated chromatogram analysis with
#' bi-exponentially modified Gaussian deconvolution. *Digital Discovery*, 3.
#'
#' Jaumot, J., de Juan, A., & Tauler, R. (2015). MCR-ALS GUI 2.0: New features
#' and applications. *Chemometrics and Intelligent Laboratory Systems*, 140,
#' 1-12.
#'
#' @family dad-analysis
#' @seealso [measure_dad_purity()], [bemg_peak_model()]
#' @export
measure_dad_deconvolve <- function(
  data,
  times = NULL,
  wavelengths = NULL,
  array_id = NULL,
  time_axis = 1L,
  time_range = NULL,
  wavelength_range = NULL,
  blank = NULL,
  baseline = c("none", "linear", "arpls", "als"),
  baseline_lambda = 1e5,
  n_components = "auto",
  max_components = 4L,
  method = c("parametric", "mcr_als"),
  shape = c("bemg", "emg", "fraser_suzuki", "bigaussian", "gaussian"),
  unimodality = TRUE,
  r2_threshold = 0.995,
  min_r2 = 0.90,
  max_spectral_cosine = 0.995,
  max_iter = 300L,
  tol = 1e-6
) {
  baseline <- rlang::arg_match(baseline)
  method <- rlang::arg_match(method)
  shape <- rlang::arg_match(shape)

  auto_k <- identical(n_components, "auto")
  if (!auto_k) {
    if (
      !is.numeric(n_components) ||
        length(n_components) != 1L ||
        !is.finite(n_components) ||
        n_components < 1 ||
        n_components != floor(n_components)
    ) {
      cli::cli_abort(
        "{.arg n_components} must be a positive integer or {.val auto}."
      )
    }
    n_components <- as.integer(n_components)
  }
  max_components <- as.integer(max_components)
  if (max_components < 1L) {
    cli::cli_abort("{.arg max_components} must be at least 1.")
  }

  ext <- .extract_dad_matrix(
    data = data,
    times = times,
    wavelengths = wavelengths,
    array_id = array_id,
    time_axis = time_axis,
    time_range = time_range,
    wavelength_range = wavelength_range,
    blank = blank,
    baseline = baseline,
    baseline_lambda = baseline_lambda
  )

  D <- ext$matrix
  t_vec <- ext$times
  w_vec <- ext$wavelengths
  n_t <- nrow(D)
  n_w <- ncol(D)
  ss_tot <- sum((D - mean(D))^2)
  sse_floor <- max(sum(D^2) * .Machine$double.eps, .Machine$double.xmin)
  ss_energy <- sum(D^2)
  if (!is.finite(ss_energy) || ss_energy <= 0) {
    cli::cli_abort("DAD matrix contains no positive signal energy.")
  }

  purity <- measure_dad_purity(
    data = D,
    times = t_vec,
    wavelengths = w_vec,
    baseline = "none"
  )
  if (!is.null(ext$saturated)) {
    purity$saturated_scans <- sum(rowSums(ext$saturated) > 0L)
  }
  purity$blank_subtracted <- ext$blank_subtracted
  noise_floor <- sqrt(mean(purity$noise_sd^2))

  fit_for_k <- function(k) {
    if (identical(method, "parametric")) {
      .dad_fit_parametric(
        D = D,
        times = t_vec,
        k = k,
        shape = shape,
        max_iter = as.integer(max_iter),
        tol = tol
      )
    } else {
      .dad_fit_mcr_als(
        D = D,
        times = t_vec,
        k = k,
        unimodality = isTRUE(unimodality),
        max_iter = as.integer(max_iter),
        tol = tol
      )
    }
  }

  warnings_out <- character()
  if (purity$saturated_scans > 0L) {
    warnings_out <- c(
      warnings_out,
      paste0(
        purity$saturated_scans,
        " scan(s) are flagged as saturated; deconvolved areas may be underestimated."
      )
    )
  }

  if (!auto_k) {
    best <- fit_for_k(n_components)
  } else {
    k_limit <- min(max_components, n_t - 1L, n_w)
    best <- NULL
    for (k in seq_len(k_limit)) {
      cand <- fit_for_k(k)
      if (is.null(cand)) {
        break
      }
      if (is.null(best)) {
        best <- cand
      } else {
        # Accept higher k only if it meaningfully reduces residual SSE and
        # does not produce collinear / degenerate component spectra.
        s_norms_c <- sqrt(rowSums(cand$S^2))
        degenerate_c <- any(s_norms_c <= 1e-6 * max(s_norms_c, 1e-300))
        cos_mat <- .spectral_cosine_matrix(cand$S)
        off_diag <- if (k > 1L) cos_mat[upper.tri(cos_mat)] else 0
        sse_gain <- (best$sse - cand$sse) / max(best$sse, 1e-300)
        if (degenerate_c || max(off_diag) > max_spectral_cosine) {
          warnings_out <- c(
            warnings_out,
            paste0(
              "Stopped at k = ",
              best$k,
              " because k = ",
              k,
              " produced collinear or degenerate component spectra (max cosine = ",
              round(max(off_diag), 4),
              ")."
            )
          )
          break
        }
        r2_gain <- if (is.finite(cand$r_squared) && is.finite(best$r_squared)) {
          cand$r_squared - best$r_squared
        } else {
          0
        }
        if (sse_gain < 0.05 && r2_gain < 0.002) {
          break
        }
        best <- cand
      }

      # Stop early if fit already meets threshold and noise floor
      if (
        (!is.finite(best$r_squared) || best$r_squared >= r2_threshold) &&
          (best$k >= purity$estimated_rank || best$rmse <= 1.5 * noise_floor)
      ) {
        break
      }
    }
  }

  if (is.null(best)) {
    cli::cli_abort("DAD deconvolution failed to produce a valid solution.")
  }

  # Order components by apex retention time
  C_mat <- best$C
  S_mat <- best$S
  k_final <- ncol(C_mat)
  apex_times <- vapply(
    seq_len(k_final),
    function(j) t_vec[which.max(C_mat[, j])],
    numeric(1)
  )
  comp_ord <- order(apex_times)
  C_mat <- C_mat[, comp_ord, drop = FALSE]
  S_mat <- S_mat[comp_ord, , drop = FALSE]
  params_list <- if (!is.null(best$params)) {
    best$params[comp_ord]
  } else {
    rep(list(NULL), k_final)
  }

  # Normalize each spectrum row to unit L2 norm; absorb scale into C_mat
  raw_spec_norms <- sqrt(rowSums(S_mat^2))
  for (j in seq_len(k_final)) {
    s_norm <- raw_spec_norms[j]
    if (s_norm > 0) {
      S_mat[j, ] <- S_mat[j, ] / s_norm
      C_mat[, j] <- C_mat[, j] * s_norm
    }
  }

  recon <- C_mat %*% S_mat
  res_mat <- D - recon
  sse <- sum(res_mat^2)
  r2 <- if (ss_tot > 0) 1 - sse / ss_tot else NA_real_
  rmse <- sqrt(sse / length(D))

  # Compute trapezoidal areas per component (total absorbance & per-wavelength)
  dt <- diff(t_vec)
  trapz_col <- function(v) sum(dt * (v[-1L] + v[-length(v)]) / 2)
  profile_areas <- vapply(
    seq_len(k_final),
    function(j) trapz_col(C_mat[, j]),
    numeric(1)
  )
  # Per-wavelength area = profile_area_j * S_mat[j, w]
  wl_areas <- outer(profile_areas, rep(1, n_w)) * S_mat
  colnames(wl_areas) <- as.character(w_vec)
  rownames(wl_areas) <- paste0("C", seq_len(k_final))

  # Total absorbance area (sum across wavelengths, or L1 spectral integral)
  total_areas <- unname(rowSums(wl_areas))
  rel_areas <- if (sum(total_areas) > 0) {
    unname(total_areas / sum(total_areas))
  } else {
    rep(NA_real_, k_final)
  }

  # Component FWHM and lambda_max
  comp_apex <- vapply(
    seq_len(k_final),
    function(j) t_vec[which.max(C_mat[, j])],
    numeric(1)
  )
  comp_lmax <- vapply(
    seq_len(k_final),
    function(j) w_vec[which.max(S_mat[j, ])],
    numeric(1)
  )
  comp_fwhm <- vapply(
    seq_len(k_final),
    function(j) {
      yj <- C_mat[, j]
      idx_max <- which.max(yj)
      hm <- 0.5 * yj[idx_max]
      if (!is.finite(hm) || hm <= 0) {
        return(NA_real_)
      }
      lc <- .find_crossing(
        t_vec[seq_len(idx_max)],
        yj[seq_len(idx_max)],
        hm,
        side = "left"
      )
      rc <- .find_crossing(
        t_vec[idx_max:n_t],
        yj[idx_max:n_t],
        hm,
        side = "right"
      )
      if (all(is.finite(c(lc, rc))) && rc >= lc) rc - lc else NA_real_
    },
    numeric(1)
  )

  cos_mat <- .spectral_cosine_matrix(S_mat)
  rownames(cos_mat) <- colnames(cos_mat) <- paste0("C", seq_len(k_final))
  max_off_cos <- if (k_final > 1L) max(cos_mat[upper.tri(cos_mat)]) else 0
  has_degenerate <- k_final > 1L &&
    (any(raw_spec_norms <= 1e-6 * max(raw_spec_norms, 1e-300)) ||
      !all(is.finite(rel_areas)) ||
      any(rel_areas < 1e-4))

  status <- if (!is.finite(r2) || r2 < min_r2) {
    "failed"
  } else if (
    k_final > 1L && (max_off_cos > max_spectral_cosine || has_degenerate)
  ) {
    warnings_out <- c(
      warnings_out,
      paste0(
        "Resolved component spectra are collinear or degenerate (max cosine = ",
        round(max_off_cos, 4),
        "); 2D spectral decomposition is not uniquely identifiable."
      )
    )
    "unresolved_collinear"
  } else if (k_final == 1L) {
    "single_component"
  } else {
    "resolved"
  }

  colnames(C_mat) <- paste0("C", seq_len(k_final))
  rownames(S_mat) <- paste0("C", seq_len(k_final))
  colnames(S_mat) <- as.character(w_vec)

  comp_tbl <- tibble::tibble(
    component_id = paste0("C", seq_len(k_final)),
    apex_time = comp_apex,
    total_area = total_areas,
    relative_area = rel_areas,
    fwhm = comp_fwhm,
    max_wavelength = comp_lmax,
    model_shape = rep(
      if (identical(method, "parametric")) shape else "mcr_als",
      k_final
    ),
    params = params_list
  )

  structure(
    list(
      status = status,
      n_components = k_final,
      method = method,
      shape = if (identical(method, "parametric")) shape else NA_character_,
      components = comp_tbl,
      profiles = C_mat,
      spectra = S_mat,
      wavelength_areas = wl_areas,
      times = t_vec,
      wavelengths = w_vec,
      reconstruction = recon,
      residuals = res_mat,
      r_squared = r2,
      rmse = rmse,
      spectral_cosine = cos_mat,
      purity = purity,
      warnings = unique(warnings_out),
      blank_subtracted = ext$blank_subtracted,
      baseline = ext$baseline,
      units = ext$units,
      caveat = paste(
        "High explained variance does not prove chemical purity or a uniquely",
        "identifiable decomposition; coeluting species with identical spectra",
        "or UV-transparent interferents cannot be separated by DAD alone."
      )
    ),
    class = "measure_dad_deconvolution"
  )
}

#' Pairwise cosine similarity matrix between row-vectors of S
#' @noRd
.spectral_cosine_matrix <- function(S) {
  k <- nrow(S)
  norms <- sqrt(rowSums(S^2))
  S_unit <- S / pmax(norms, 1e-300)
  M <- S_unit %*% t(S_unit)
  M <- pmin(pmax(M, -1), 1)
  diag(M) <- 1
  M
}

#' Variable-projection parametric 2D DAD deconvolution (MOCCA2 architecture)
#' @noRd
.dad_fit_parametric <- function(D, times, k, shape, max_iter, tol) {
  n_t <- nrow(D)
  t_range <- range(times)
  t_span <- diff(t_range)
  ss_tot <- sum((D - mean(D))^2)

  # Stage 1: Dual-SIMPLISMA MCR-ALS separates the 2D DAD matrix into k unmixed
  # 1D elution profiles (discovering hidden shoulders via spectral contrast).
  mcr_warm <- .dad_fit_mcr_als(
    D = D,
    times = times,
    k = k,
    unimodality = TRUE,
    max_iter = 60L,
    tol = 1e-5
  )
  apex_warm <- vapply(
    seq_len(k),
    function(j) times[which.max(mcr_warm$C[, j])],
    numeric(1)
  )
  w_ord <- order(apex_warm)
  C_warm <- mcr_warm$C[, w_ord, drop = FALSE]

  model_obj <- create_peak_model(shape)

  # Build parameter packing (height fixed to 1 because S carries the scale!)
  free_names <- setdiff(model_obj$param_names, "height")
  n_free <- length(free_names)
  min_w <- max(t_span / 200, 1e-4)

  lower_one <- numeric(n_free)
  upper_one <- numeric(n_free)
  names(lower_one) <- names(upper_one) <- free_names

  for (nm in free_names) {
    if (nm == "center") {
      lower_one[nm] <- t_range[1]
      upper_one[nm] <- t_range[2]
    } else if (nm %in% c("width", "width_left", "width_right")) {
      lower_one[nm] <- min_w
      upper_one[nm] <- t_span * 0.5
    } else if (nm %in% c("tau", "tau_left", "tau_right")) {
      lower_one[nm] <- 0
      upper_one[nm] <- t_span * 0.6
    } else if (nm == "asymmetry") {
      lower_one[nm] <- -1.2
      upper_one[nm] <- 1.2
    }
  }

  theta0 <- numeric(k * n_free)
  lower <- rep(lower_one, k)
  upper <- rep(upper_one, k)

  # Stage 2: Fit each unmixed 1D elution profile with the parametric model so
  # joint 2D variable-projection starts right on top of the true shape & center.
  for (j in seq_len(k)) {
    off <- (j - 1L) * n_free
    cj <- C_warm[, j]
    cnorm <- sqrt(sum(cj^2))
    cj_unit <- if (cnorm > 0) cj / cnorm else cj
    idx_m <- which.max(cj_unit)
    guess <- peak_model_initial_guess(model_obj, times, cj_unit, idx_m)

    p0 <- stats::setNames(numeric(n_free), free_names)
    for (nm in free_names) {
      val <- guess[[nm]]
      if (is.null(val) || !is.finite(val)) {
        val <- 0.5 * (lower_one[nm] + upper_one[nm])
      }
      p0[nm] <- min(max(val, lower_one[nm]), upper_one[nm])
    }

    fit_1d <- tryCatch(
      stats::optim(
        par = p0,
        fn = function(par_j) {
          pj <- as.list(stats::setNames(par_j, free_names))
          pj$height <- 1
          v <- peak_model_value(model_obj, times, pj)
          v[!is.finite(v)] <- 0
          vn <- sqrt(sum(v^2))
          if (vn <= 1e-12) {
            return(sum(cj_unit^2))
          }
          v <- v / vn
          sum((cj_unit - sum(cj_unit * v) * v)^2)
        },
        method = "L-BFGS-B",
        lower = lower_one,
        upper = upper_one,
        control = list(maxit = 60L, factr = 1e6)
      ),
      error = function(e) NULL
    )
    theta0[off + seq_len(n_free)] <- if (!is.null(fit_1d)) fit_1d$par else p0
  }

  build_C <- function(theta) {
    C <- matrix(0, nrow = n_t, ncol = k)
    for (j in seq_len(k)) {
      off <- (j - 1L) * n_free
      pj <- as.list(stats::setNames(theta[off + seq_len(n_free)], free_names))
      pj$height <- 1
      col_val <- peak_model_value(model_obj, times, pj)
      col_val[!is.finite(col_val)] <- 0
      # Normalize profile column to unit L2 norm for well-conditioned NNLS
      cnorm <- sqrt(sum(col_val^2))
      C[, j] <- if (cnorm > 1e-12) col_val / cnorm else 0
    }
    C
  }

  d_energy <- max(sum(D^2), .Machine$double.xmin)

  obj_fn <- function(theta) {
    C <- build_C(theta)
    S <- .nnls_matrix(C, D)
    R <- D - C %*% S
    sum(R^2) / d_energy
  }

  opt <- tryCatch(
    stats::optim(
      par = theta0,
      fn = obj_fn,
      method = "L-BFGS-B",
      lower = lower,
      upper = upper,
      control = list(maxit = max_iter, factr = max(1e2, tol * 1e11))
    ),
    error = function(e) NULL
  )
  if (is.null(opt)) {
    return(NULL)
  }

  theta_hat <- opt$par
  C_hat <- build_C(theta_hat)
  S_hat <- .nnls_matrix(C_hat, D)
  recon <- C_hat %*% S_hat
  sse <- sum((D - recon)^2)
  r2 <- if (ss_tot > 0) 1 - sse / ss_tot else NA_real_

  params_list <- lapply(seq_len(k), function(j) {
    off <- (j - 1L) * n_free
    pj <- as.list(stats::setNames(theta_hat[off + seq_len(n_free)], free_names))
    pj_unit <- pj
    pj_unit$height <- 1
    col_val <- peak_model_value(model_obj, times, pj_unit)
    col_val[!is.finite(col_val)] <- 0
    cnorm <- sqrt(sum(col_val^2))
    pj$height <- if (cnorm > 1e-12) sqrt(sum(S_hat[j, ]^2)) / cnorm else 0
    pj
  })

  list(
    k = k,
    C = C_hat,
    S = S_hat,
    params = params_list,
    sse = sse,
    r_squared = r2,
    rmse = sqrt(sse / length(D))
  )
}

#' Constrained MCR-ALS (dual scan/wavelength SIMPLISMA init + NNLS + PAVA unimodality)
#'
#' Initializes from both purest scans (row-SIMPLISMA) and purest wavelengths
#' (column-SIMPLISMA). In LC-DAD with heavily coeluting tails, selective
#' wavelengths often exist even when no pure retention scan exists; comparing
#' both initializations avoids rotational mixing of overlapping elution tails.
#' @noRd
.dad_fit_mcr_als <- function(
  D,
  times,
  k,
  unimodality = TRUE,
  max_iter = 300L,
  tol = 1e-6
) {
  n_t <- nrow(D)
  n_w <- ncol(D)
  ss_tot <- sum((D - mean(D))^2)
  sse_floor <- max(sum(D^2) * .Machine$double.eps, .Machine$double.xmin)

  run_als_from_S <- function(S_init) {
    S <- S_init
    prev_sse <- Inf
    C <- matrix(0, nrow = n_t, ncol = k)
    for (iter in seq_len(max_iter)) {
      C <- t(.nnls_matrix(t(S), t(D)))
      if (isTRUE(unimodality)) {
        for (j in seq_len(k)) {
          C[, j] <- .unimodal_pava(C[, j])
        }
      }
      S <- .nnls_matrix(C, D)
      for (j in seq_len(k)) {
        sn <- sqrt(sum(S[j, ]^2))
        if (sn > 0) {
          S[j, ] <- S[j, ] / sn
          C[, j] <- C[, j] * sn
        }
      }
      sse <- sum((D - C %*% S)^2)
      if (
        is.finite(prev_sse) &&
          abs(prev_sse - sse) / max(prev_sse, sse_floor) < tol
      ) {
        break
      }
      prev_sse <- sse
    }
    sse <- sum((D - C %*% S)^2)
    r2 <- if (ss_tot > 0) 1 - sse / ss_tot else NA_real_
    list(
      k = k,
      C = C,
      S = S,
      params = NULL,
      sse = sse,
      r_squared = r2,
      rmse = sqrt(sse / length(D))
    )
  }

  run_als_from_C <- function(C_init) {
    C <- C_init
    if (isTRUE(unimodality)) {
      for (j in seq_len(k)) {
        C[, j] <- .unimodal_pava(C[, j])
      }
    }
    S <- .nnls_matrix(C, D)
    for (j in seq_len(k)) {
      sn <- sqrt(sum(S[j, ]^2))
      if (sn > 0) {
        S[j, ] <- S[j, ] / sn
      } else {
        S[j, ] <- rep(1 / sqrt(n_w), n_w)
      }
    }
    run_als_from_S(S)
  }

  # Init 1: purest scans (row-SIMPLISMA)
  scan_idx <- .simplisma_indices(D, k)
  S_scan <- pmax(D[scan_idx, , drop = FALSE], 0)
  for (j in seq_len(k)) {
    sn <- sqrt(sum(S_scan[j, ]^2))
    S_scan[j, ] <- if (sn > 0) S_scan[j, ] / sn else rep(1 / sqrt(n_w), n_w)
  }
  fit_scan <- run_als_from_S(S_scan)

  if (k == 1L || n_w < k) {
    return(fit_scan)
  }

  # Init 2: purest wavelengths (column-SIMPLISMA -> pure elution profiles)
  wl_idx <- .simplisma_indices(t(D), k)
  C_wl <- pmax(D[, wl_idx, drop = FALSE], 0)
  fit_wl <- run_als_from_C(C_wl)

  # Prefer the solution with lower SSE; when SSE is virtually tied (within
  # rotational-ambiguity tolerance), prefer sharper/more distinct spectra
  # (lower off-diagonal spectral cosine), avoiding rotational mixing.
  rel_diff <- abs(fit_wl$sse - fit_scan$sse) /
    max(min(fit_wl$sse, fit_scan$sse), sse_floor)
  if (rel_diff < 0.05) {
    cos_scan <- max(.spectral_cosine_matrix(fit_scan$S)[upper.tri(diag(k))])
    cos_wl <- max(.spectral_cosine_matrix(fit_wl$S)[upper.tri(diag(k))])
    if (cos_wl <= cos_scan) fit_wl else fit_scan
  } else if (fit_wl$sse <= fit_scan$sse) {
    fit_wl
  } else {
    fit_scan
  }
}

#' @export
print.measure_dad_deconvolution <- function(x, ...) {
  cat("<measure_dad_deconvolution>\n")
  cat("  Status:     ", x$status, "\n", sep = "")
  cat(
    "  Method:     ",
    x$method,
    if (!is.na(x$shape)) paste0(" (", x$shape, ")") else "",
    "\n",
    sep = ""
  )
  cat("  Components: ", x$n_components, "\n", sep = "")
  cat(
    "  Fit:        R2 = ",
    round(x$r_squared, 5),
    ", RMSE = ",
    signif(x$rmse, 4),
    "\n",
    sep = ""
  )
  if (length(x$warnings) > 0L) {
    cat("  Warnings:   ", length(x$warnings), "\n", sep = "")
  }
  print(x$components[, setdiff(names(x$components), "params"), drop = FALSE])
  invisible(x)
}

#' @export
summary.measure_dad_deconvolution <- function(object, ...) {
  list(
    status = object$status,
    n_components = object$n_components,
    method = object$method,
    shape = object$shape,
    r_squared = object$r_squared,
    rmse = object$rmse,
    max_spectral_cosine = if (object$n_components > 1L) {
      max(object$spectral_cosine[upper.tri(object$spectral_cosine)])
    } else {
      NA_real_
    },
    purity_homogeneous = object$purity$is_spectrally_homogeneous,
    estimated_rank = object$purity$estimated_rank,
    components = object$components[,
      setdiff(names(object$components), "params"),
      drop = FALSE
    ],
    warnings = object$warnings,
    caveat = object$caveat
  )
}

#' @export
tidy.measure_dad_deconvolution <- function(
  x,
  type = c("components", "profiles", "spectra"),
  ...
) {
  type <- rlang::arg_match(type)
  if (identical(type, "components")) {
    return(x$components)
  }
  if (identical(type, "profiles")) {
    out <- lapply(seq_len(x$n_components), function(j) {
      tibble::tibble(
        component_id = paste0("C", j),
        time = x$times,
        intensity = x$profiles[, j]
      )
    })
    return(dplyr::bind_rows(out))
  }
  out <- lapply(seq_len(x$n_components), function(j) {
    tibble::tibble(
      component_id = paste0("C", j),
      wavelength = x$wavelengths,
      absorbance = x$spectra[j, ]
    )
  })
  dplyr::bind_rows(out)
}
