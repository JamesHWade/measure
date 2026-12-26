# ==============================================================================
# Cluster-Based Peak Deconvolution, AICc Model Selection, and Rider Skimming
#
# - Partition chromatograms into independent peak clusters for O(sum k_c^3)
#   local deconvolution instead of monolithic global optimization
# - Small-sample corrected AIC (AICc) automatic peak-shape selection across
#   Gaussian, EMG, BEMG, Fraser-Suzuki, and Bi-Gaussian models
# - Tangent and exponential rider-peak skimming for minor peaks eluting on the
#   tail of major peaks (conserving total integrated chromatographic area)
# ==============================================================================

.auto_deconv_candidates <- c(
  "gaussian",
  "emg",
  "bemg",
  "fraser_suzuki",
  "bigaussian"
)

#' Partition peaks into overlapping/adjacent local clusters
#'
#' Two adjacent peaks are grouped into the same cluster when their intervals
#' overlap or touch with a valley that stays elevated above baseline (above
#' `valley_fraction` of the smaller peak's height), or when their gap is
#' strictly within a positive `cluster_gap`. Baseline-resolved peaks whose
#' shared boundary drops to baseline are kept in separate clusters.
#' @noRd
.partition_peak_clusters <- function(
  peaks_tbl,
  x = NULL,
  y = NULL,
  cluster_gap = 0,
  valley_fraction = 0.01
) {
  n <- nrow(peaks_tbl)
  if (n == 0L) {
    return(integer())
  }
  if (n == 1L) {
    return(1L)
  }

  ord <- order(peaks_tbl$location)
  loc <- peaks_tbl$location[ord]
  lb <- pmin(peaks_tbl$left_base[ord], peaks_tbl$right_base[ord])
  rb <- pmax(peaks_tbl$left_base[ord], peaks_tbl$right_base[ord])

  # Fall back to peak locations if any bounds are missing
  bad_lb <- !is.finite(lb)
  bad_rb <- !is.finite(rb)
  lb[bad_lb] <- loc[bad_lb]
  rb[bad_rb] <- loc[bad_rb]

  has_signal <- !is.null(x) && !is.null(y) && length(x) >= 3L
  if (has_signal) {
    valid_xy <- is.finite(x) & is.finite(y)
    sx <- x[valid_xy]
    sy <- y[valid_xy]
    sord <- order(sx)
    sx <- sx[sord]
    sy <- sy[sord]
    y_floor <- min(sy)
  }

  cluster_ord <- integer(n)
  current_cluster <- 1L
  cluster_ord[1L] <- current_cluster
  current_right <- rb[1L]

  for (k in seq.int(2L, n)) {
    same_cluster <- FALSE
    if (cluster_gap > 0 && lb[k] <= current_right + cluster_gap) {
      same_cluster <- TRUE
    } else if (lb[k] <= current_right) {
      if (!has_signal) {
        same_cluster <- TRUE
      } else {
        # Check whether the valley between the previous peak and peak k stays
        # elevated above baseline; if it drops to baseline, keep separate clusters.
        between <- which(sx >= loc[k - 1L] & sx <= loc[k])
        if (length(between) == 0L) {
          same_cluster <- TRUE
        } else {
          y_valley <- min(sy[between]) - y_floor
          h_prev <- peaks_tbl$height[ord[k - 1L]] - y_floor
          h_curr <- peaks_tbl$height[ord[k]] - y_floor
          h_min <- min(h_prev, h_curr)
          same_cluster <- !is.finite(h_min) ||
            h_min <= 0 ||
            y_valley > valley_fraction * h_min
        }
      }
    }

    if (same_cluster) {
      cluster_ord[k] <- current_cluster
      current_right <- max(current_right, rb[k])
    } else {
      current_cluster <- current_cluster + 1L
      cluster_ord[k] <- current_cluster
      current_right <- rb[k]
    }
  }

  cluster_id <- integer(n)
  cluster_id[ord] <- cluster_ord
  cluster_id
}

#' Small-sample corrected AIC for nonlinear least-squares peak fit
#' @noRd
.deconv_aicc <- function(sse, n_obs, n_params) {
  if (!is.finite(sse) || sse < 0 || n_obs <= 2L) {
    return(Inf)
  }
  # Variance parameter counts as +1 in Gaussian likelihood
  k <- n_params + 1
  mse <- max(sse / n_obs, .Machine$double.eps^2)
  aic <- n_obs * log(mse) + 2 * k
  denom <- max(n_obs - k - 1, 1)
  aic + (2 * k * (k + 1)) / denom
}

#' Fit one peak group (cluster or whole chromatogram) with one or more candidate models
#' @noRd
.fit_peak_group <- function(
  x,
  y,
  peaks_tbl,
  candidate_models,
  optimizer,
  max_iter,
  tol,
  n_starts,
  constrain_positions,
  smart_init,
  row_idx
) {
  n_peaks <- nrow(peaks_tbl)
  n_obs <- length(x)

  fit_one_spec <- function(model_spec) {
    if (is.character(model_spec)) {
      models <- lapply(seq_len(n_peaks), function(i) {
        create_peak_model(model_spec)
      })
      spec_name <- model_spec
    } else {
      models <- lapply(seq_len(n_peaks), function(i) model_spec)
      spec_name <- model_spec$name
    }

    if (smart_init) {
      peak_indices <- vapply(
        peaks_tbl$location,
        function(loc) which.min(abs(x - loc)),
        integer(1)
      )
      init_params <- initialize_peak_params(
        x,
        y,
        n_peaks = n_peaks,
        models = models,
        peak_indices = peak_indices,
        smooth = length(x) >= 15L
      )
    } else {
      init_params <- lapply(seq_len(n_peaks), function(i) {
        width <- abs(peaks_tbl$right_base[i] - peaks_tbl$left_base[i]) / 4
        width <- max(width, diff(range(x)) / 100)
        params <- list(
          height = peaks_tbl$height[i],
          center = peaks_tbl$location[i],
          width = width
        )
        if (models[[i]]$name == "emg") {
          params$tau <- width * 0.5
        } else if (models[[i]]$name == "bemg") {
          params$tau_left <- width * 0.25
          params$tau_right <- width * 0.5
        } else if (models[[i]]$name == "fraser_suzuki") {
          params$asymmetry <- 0.1
        } else if (models[[i]]$name == "bigaussian") {
          params$width_left <- width
          params$width_right <- width
          params$width <- NULL
        } else if (models[[i]]$name == "lorentzian") {
          params$gamma <- width
          params$width <- NULL
        }
        params
      })
    }

    opt_result <- tryCatch(
      optimize_deconvolution(
        x = x,
        y = y,
        models = models,
        init_params = init_params,
        optimizer = optimizer,
        max_iter = max_iter,
        tol = tol,
        constrain_positions = constrain_positions,
        n_starts = n_starts
      ),
      error = function(e) NULL
    )
    if (is.null(opt_result)) {
      return(NULL)
    }

    n_params <- sum(vapply(models, function(m) m$n_params, integer(1)))
    sse <- sum(opt_result$residuals^2, na.rm = TRUE)
    list(
      model_name = spec_name,
      models = models,
      opt_result = opt_result,
      aicc = .deconv_aicc(sse, n_obs, n_params),
      sse = sse
    )
  }

  if (length(candidate_models) == 1L) {
    return(fit_one_spec(candidate_models[[1L]]))
  }

  fits <- lapply(candidate_models, fit_one_spec)
  valid <- !vapply(fits, is.null, logical(1))
  if (!any(valid)) {
    return(NULL)
  }
  fits <- fits[valid]
  best_idx <- which.min(vapply(fits, function(f) f$aicc, numeric(1)))
  fits[[best_idx]]
}

#' Apply tangent or exponential rider-peak skimming during observed integration
#' @noRd
.apply_rider_skimming <- function(
  location,
  value,
  peaks,
  areas,
  area_basis,
  skim = c("tangent", "exponential"),
  skim_ratio = 10,
  baseline_type = "local"
) {
  skim <- rlang::arg_match(skim)
  n <- nrow(peaks)
  if (n < 2L) {
    return(list(areas = areas, area_basis = area_basis))
  }

  ord <- order(peaks$location)
  valid_xy <- is.finite(location) & is.finite(value)
  sx <- location[valid_xy]
  sy <- value[valid_xy]
  sord <- order(sx)
  sx <- sx[sord]
  sy <- sy[sord]
  if (length(sx) < 5L) {
    return(list(areas = areas, area_basis = area_basis))
  }

  # Estimate global/local baseline height for each peak
  peak_heights <- vapply(
    seq_len(n),
    function(i) {
      prof <- .peak_local_profile(
        sx,
        sy,
        peaks$location[i],
        peaks$left_base[i],
        peaks$right_base[i]
      )
      if (!is.null(prof)) prof$apex_height else peaks$height[i]
    },
    numeric(1)
  )

  # Identify riders eluting on the trailing tail of a larger parent peak
  dx_med <- stats::median(diff(sx))
  for (k in seq.int(2L, n)) {
    i_rider <- ord[k]
    if (!identical(area_basis[i_rider], "observed_signal")) {
      next
    }

    # Find nearest preceding non-rider parent whose tail touches this rider
    i_parent <- ord[k - 1L]
    if (!identical(area_basis[i_parent], "observed_signal")) {
      next
    }

    h_parent <- peak_heights[i_parent]
    h_rider <- peak_heights[i_rider]
    if (
      !is.finite(h_parent) ||
        !is.finite(h_rider) ||
        h_rider <= 0 ||
        h_parent / h_rider < skim_ratio
    ) {
      next
    }

    p_left <- min(peaks$left_base[i_parent], peaks$right_base[i_parent])
    p_right <- max(peaks$left_base[i_parent], peaks$right_base[i_parent])
    r_left <- min(peaks$left_base[i_rider], peaks$right_base[i_rider])
    r_right <- max(peaks$left_base[i_rider], peaks$right_base[i_rider])

    if (!all(is.finite(c(p_left, p_right, r_left, r_right)))) {
      next
    }

    # Require parent and rider integration intervals to touch or overlap
    if (r_left > p_right + 2 * dx_med) {
      next
    }

    # Valley is at the junction between parent and rider
    xv <- r_left
    xr <- r_right
    if (xr <= xv) {
      next
    }

    idx_r <- which(sx >= xv & sx <= xr)
    if (length(idx_r) < 3L) {
      next
    }
    rx <- sx[idx_r]
    ry <- sy[idx_r]

    # Outer baseline across the parent+rider envelope
    y_outer_left <- .peak_signal_at(sx, sy, p_left)
    y_outer_right <- .peak_signal_at(sx, sy, xr)
    outer_base <- function(x_eval) {
      if (identical(baseline_type, "none")) {
        rep(0, length(x_eval))
      } else if (identical(baseline_type, "global")) {
        env_idx <- which(sx >= p_left & sx <= xr)
        rep(min(sy[env_idx]), length(x_eval))
      } else {
        y_outer_left +
          (y_outer_right - y_outer_left) * (x_eval - p_left) / (xr - p_left)
      }
    }

    base_r <- outer_base(rx)
    signal_above <- pmax(ry - base_r, 0)
    yv_above <- signal_above[1L]

    # Rider only needs skimming if the valley is genuinely elevated above baseline
    if (!is.finite(yv_above) || yv_above <= 0.01 * h_rider) {
      next
    }

    # Locate the rider's apex index within rx, then find the classical
    # Empower/ChemStation skim touchpoint x_t > x_apex where the skim curve
    # meets the parent's decaying tail tangentially from below.
    apex_r_idx <- which.min(abs(rx - peaks$location[i_rider]))
    after_apex <- which(seq_along(rx) > apex_r_idx & rx > xv)
    if (length(after_apex) < 1L) {
      next
    }

    if (identical(skim, "tangent")) {
      # Minimum chord slope (most negative) from (xv, yv_above) to (x_i, y_i)
      chord_slopes <- (signal_above[after_apex] - yv_above) /
        (rx[after_apex] - xv)
      touch_idx <- after_apex[which.min(chord_slopes)]
      xt <- rx[touch_idx]
      yt <- signal_above[touch_idx]
      skim_above <- signal_above
      in_skim <- seq_len(touch_idx)
      skim_above[in_skim] <- yv_above +
        (yt - yv_above) * (rx[in_skim] - xv) / (xt - xv)
    } else {
      # Exponential touchpoint: minimum log-slope from (xv, yv_above) to (x_i, y_i)
      # over points where the parent tail remains positive above baseline.
      pos_after <- after_apex[signal_above[after_apex] > 1e-6 * yv_above]
      if (length(pos_after) >= 1L) {
        log_slopes <- (log(signal_above[pos_after]) - log(yv_above)) /
          (rx[pos_after] - xv)
        best_pos <- which.min(log_slopes)
        touch_idx <- pos_after[best_pos]
        lambda_est <- -log_slopes[best_pos]
      } else {
        touch_idx <- length(rx)
        lambda_est <- -log(0.01) / (xr - xv)
      }
      if (!is.finite(lambda_est) || lambda_est <= 0) {
        # Fallback if tail rises: straight line to touchpoint
        xt <- rx[touch_idx]
        yt <- signal_above[touch_idx]
        skim_above <- signal_above
        in_skim <- seq_len(touch_idx)
        skim_above[in_skim] <- yv_above +
          (yt - yv_above) * (rx[in_skim] - xv) / (xt - xv)
      } else {
        skim_above <- signal_above
        in_skim <- seq_len(touch_idx)
        skim_above[in_skim] <- yv_above * exp(-lambda_est * (rx[in_skim] - xv))
      }
    }

    rider_integrand <- pmax(signal_above - skim_above, 0)
    tail_integrand <- pmax(pmin(signal_above, skim_above), 0)

    trapz <- function(xx, yy) {
      sum(diff(xx) * (yy[-1L] + yy[-length(yy)]) / 2)
    }

    rider_area <- trapz(rx, rider_integrand)
    transferred_tail <- trapz(rx, tail_integrand)

    # Parent's original area on [p_left, p_right] used local baseline to yv
    # if baseline_type == "local"; recompute parent on [p_left, xv] against
    # outer_base plus transferred tail under rider so total envelope area is conserved!
    idx_p <- which(sx >= p_left & sx <= xv)
    if (length(idx_p) >= 2L) {
      px <- sx[idx_p]
      py_above <- pmax(sy[idx_p] - outer_base(px), 0)
      areas[i_parent] <- trapz(px, py_above) + transferred_tail
    } else {
      areas[i_parent] <- areas[i_parent] + transferred_tail
    }

    areas[i_rider] <- rider_area
    basis_label <- paste0(skim, "_skim")
    area_basis[i_rider] <- basis_label
    area_basis[i_parent] <- basis_label
  }

  list(areas = areas, area_basis = area_basis)
}
