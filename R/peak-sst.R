# ==============================================================================
# Compendial Chromatographic Peak System Suitability (USP <621> / EP 2.2.46)
#
# Computes peak-level chromatographic system suitability descriptors directly
# from signal curves and detected/fitted peak tables:
# - Widths at 5%, 10%, 50% (FWHM), and tangent baseline width
# - USP <621> / harmonized EP 2.2.46 tailing (symmetry) factor Tf = W_0.05 / (2*f)
# - Asymmetry factor As = b_0.10 / a_0.10 at 10% height
# - Theoretical plates: harmonized half-height N = 5.54*(tR/W_0.5)^2,
#   tangent N = 16*(tR/W_b)^2, and Foley-Dorsey N_FD for asymmetric peaks
# - Adjacent-peak resolution Rs (harmonized half-height) and peak-to-valley ratio p/v
# - Retention factor k' and selectivity alpha (when dead_time is supplied)
# - Compendial USP/EP S/N = 2H/h and robust first-difference MAD S/N
# - Flat-top / ceiling detector saturation flagging
# ==============================================================================

.peak_sst_properties <- c(
  "prominence",
  "fwhm",
  "width_05",
  "width_10",
  "width_base",
  "tailing_factor",
  "asymmetry",
  "plates",
  "plates_tangent",
  "plates_foley_dorsey",
  "resolution",
  "peak_valley_ratio",
  "retention_factor",
  "selectivity",
  "snr",
  "snr_mad",
  "saturated"
)

.expand_peak_properties <- function(properties) {
  if (!is.character(properties) || length(properties) == 0L) {
    cli::cli_abort("{.arg properties} must be a non-empty character vector.")
  }
  if ("sst" %in% properties) {
    properties <- c(setdiff(properties, "sst"), .peak_sst_properties)
  }
  invalid <- setdiff(properties, .peak_sst_properties)
  if (length(invalid) > 0L) {
    cli::cli_abort(
      c(
        "Unknown peak properties requested: {.val {invalid}}.",
        "i" = "Supported properties: {.val {c(.peak_sst_properties, 'sst')}}"
      )
    )
  }
  unique(properties)
}

#' Compute Compendial Chromatographic Peak System Suitability Metrics
#'
#' Calculates peak-level chromatographic system suitability descriptors aligned
#' with harmonized USP <621> and European Pharmacopoeia (EP) 2.2.46 definitions,
#' plus Foley-Dorsey asymmetric plate counts, robust MAD signal-to-noise ratio,
#' and detector saturation checks.
#'
#' @param location Numeric vector of elution axis coordinates (e.g., retention
#'   time in minutes or elution volume in mL).
#' @param value Numeric vector of detector signal values (same length as
#'   `location`).
#' @param peaks A `peaks_tbl` or data frame with required columns `location`,
#'   `left_base`, and `right_base` (and optional `height`, `fit_model`,
#'   `fit_params`).
#' @param properties Character vector of properties to compute. Use `"sst"`
#'   (default) to compute all supported system suitability descriptors, or
#'   select any subset of `"prominence"`, `"fwhm"`, `"width_05"`, `"width_10"`,
#'   `"width_base"`, `"tailing_factor"`, `"asymmetry"`, `"plates"`,
#'   `"plates_tangent"`, `"plates_foley_dorsey"`, `"resolution"`,
#'   `"peak_valley_ratio"`, `"retention_factor"`, `"selectivity"`, `"snr"`,
#'   `"snr_mad"`, and `"saturated"`.
#' @param dead_time Optional finite positive column dead time (\eqn{t_0}) in
#'   the same units as `location`. Required for non-`NA` `retention_factor`
#'   (\eqn{k'}) and `selectivity` (\eqn{\alpha}).
#' @param noise_window Optional length-2 numeric vector `c(min, max)` defining
#'   a peak-free baseline region used to measure peak-to-peak baseline noise
#'   \eqn{h} for USP/EP `snr` (\eqn{2H/h}). When `NULL`, the quietest peak-free
#'   baseline span of at least \eqn{5 \times W_{0.5}} is used if available.
#' @param saturation_tolerance Non-negative relative tolerance used to detect
#'   clipped flat-top plateaus near the peak apex. Default is `1e-6`.
#'
#' @return The input `peaks` table augmented with the requested property columns.
#'
#' @details
#' Formulas follow USP General Chapter <621> (Chromatography, harmonized with
#' EP 2.2.46 and JP 2.01):
#'
#' - **Width at fraction \eqn{\alpha}** (`fwhm` at 0.50, `width_10` at 0.10,
#'   `width_05` at 0.05): Linear interpolation on the local-baseline-corrected
#'   peak (or exact root-finding on the fitted component when deconvolved).
#' - **USP Tailing / EP Symmetry Factor** (`tailing_factor`):
#'   \deqn{T_f = \frac{W_{0.05}}{2 f_{0.05}}}
#'   where \eqn{f_{0.05}} is the leading half-width at 5% peak height.
#' - **Asymmetry Factor** (`asymmetry`):
#'   \deqn{A_s = \frac{b_{0.10}}{a_{0.10}}}
#'   at 10% peak height, where \eqn{a_{0.10}} and \eqn{b_{0.10}} are the leading
#'   and tailing half-widths.
#' - **Theoretical Plates** (`plates`):
#'   \deqn{N = 5.54 \left(\frac{t_R}{W_{0.5}}\right)^2}
#'   with baseline-tangent plates `plates_tangent` \eqn{= 16(t_R/W_b)^2} and
#'   Foley-Dorsey asymmetric plates `plates_foley_dorsey`
#'   \deqn{N_{\mathrm{FD}} = \frac{41.7 (t_R / W_{0.10})^2}{A_s + 1.25}}
#' - **Resolution** (`resolution`): Harmonized half-height resolution relative
#'   to the immediately preceding peak (ordered by `location`),
#'   \deqn{R_s = \frac{1.18 (t_{R,i} - t_{R,i-1})}{W_{0.5,i} + W_{0.5,i-1}}}
#'   (`NA` for the earliest peak).
#' - **Peak-to-Valley Ratio** (`peak_valley_ratio`): \eqn{p/v = H_p / H_v}
#'   between adjacent peaks, where \eqn{H_p} is the baseline-corrected height
#'   of the smaller peak and \eqn{H_v} is the baseline-corrected signal at the
#'   intervening valley minimum (`Inf` when the valley touches baseline).
#' - **Retention Factor & Selectivity**: \eqn{k' = (t_R - t_0)/t_0} and
#'   \eqn{\alpha = k'_i / k'_{i-1}}.
#' - **Signal-to-Noise**: `snr` is the USP/EP peak-to-peak ratio \eqn{2H/h};
#'   `snr_mad` is \eqn{H / \hat{\sigma}_{\mathrm{MAD}}} using the robust
#'   first-difference noise estimate
#'   \eqn{\hat{\sigma}_{\mathrm{MAD}} = \mathrm{MAD}(\Delta y) / (\sqrt{2}\cdot 0.67448975)}.
#' - **Detector Saturation** (`saturated`): Flags peaks whose observed apex
#'   contains a flat-top plateau of at least 3 consecutive points within
#'   `saturation_tolerance * peak_height` of the apex maximum.
#'
#' @references
#' USP General Chapter <621> Chromatography (harmonized with Ph. Eur. 2.2.46).
#'
#' Foley, J. P., & Dorsey, J. G. (1983). Equations for calculation of
#' chromatographic figures of merit for ideal and skewed peaks.
#' *Analytical Chemistry*, 55(4), 730-737.
#'
#' @family peak-operations
#' @seealso [step_measure_peaks_properties()], [measure_system_suitability()]
#' @export
measure_peak_sst <- function(
  location,
  value,
  peaks,
  properties = "sst",
  dead_time = NULL,
  noise_window = NULL,
  saturation_tolerance = 1e-6
) {
  if (
    !is.numeric(location) ||
      !is.numeric(value) ||
      length(location) != length(value)
  ) {
    cli::cli_abort(
      "{.arg location} and {.arg value} must be numeric vectors of equal length."
    )
  }
  if (!is.data.frame(peaks)) {
    cli::cli_abort("{.arg peaks} must be a data frame or {.cls peaks_tbl}.")
  }
  required_cols <- c("location", "left_base", "right_base")
  missing_cols <- setdiff(required_cols, names(peaks))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      "{.arg peaks} is missing required column{?s}: {.val {missing_cols}}."
    )
  }

  .validate_sst_args(dead_time, noise_window, saturation_tolerance)
  props <- .expand_peak_properties(properties)

  .add_peak_properties(
    peaks = peaks,
    measures = list(location = location, value = value),
    properties = props,
    dead_time = dead_time,
    noise_window = noise_window,
    saturation_tolerance = saturation_tolerance
  )
}

#' @noRd
.validate_sst_args <- function(dead_time, noise_window, saturation_tolerance) {
  if (!is.null(dead_time)) {
    if (
      !is.numeric(dead_time) ||
        length(dead_time) != 1L ||
        !is.finite(dead_time) ||
        dead_time <= 0
    ) {
      cli::cli_abort(
        "{.arg dead_time} must be a single positive finite number."
      )
    }
  }
  if (!is.null(noise_window)) {
    if (
      !is.numeric(noise_window) ||
        length(noise_window) != 2L ||
        !all(is.finite(noise_window)) ||
        noise_window[1] >= noise_window[2]
    ) {
      cli::cli_abort(
        "{.arg noise_window} must be an increasing finite numeric pair `c(min, max)`."
      )
    }
  }
  if (
    !is.numeric(saturation_tolerance) ||
      length(saturation_tolerance) != 1L ||
      !is.finite(saturation_tolerance) ||
      saturation_tolerance < 0
  ) {
    cli::cli_abort(
      "{.arg saturation_tolerance} must be a single non-negative finite number."
    )
  }
  invisible(NULL)
}

#' Extract local-baseline-corrected profile of one observed peak
#' @noRd
.peak_local_profile <- function(
  location,
  value,
  peak_location,
  left_base,
  right_base
) {
  if (!all(is.finite(c(peak_location, left_base, right_base)))) {
    return(NULL)
  }
  lo <- min(left_base, right_base)
  hi <- max(left_base, right_base)
  if (lo == hi) {
    return(NULL)
  }

  region_idx <- which(location >= lo & location <= hi)
  if (length(region_idx) < 2L) {
    return(NULL)
  }

  region_x <- sort(unique(c(lo, location[region_idx], peak_location, hi)))
  region_y <- .peak_signal_at(location, value, region_x)
  boundary_y <- .peak_signal_at(location, value, c(lo, hi))
  baseline_y <- boundary_y[1] +
    (boundary_y[2] - boundary_y[1]) * (region_x - lo) / (hi - lo)
  corrected_y <- region_y - baseline_y

  peak_idx <- which.max(corrected_y)
  peak_height <- corrected_y[peak_idx]
  if (!is.finite(peak_height) || peak_height <= 0) {
    return(NULL)
  }

  list(
    x = region_x,
    y = corrected_y,
    raw_y = region_y,
    baseline_y = baseline_y,
    apex_idx = peak_idx,
    apex_x = region_x[peak_idx],
    apex_height = peak_height
  )
}

#' Compute left/right half-widths at a given height fraction (observed peak)
#' @noRd
.peak_half_widths_observed <- function(profile, fraction) {
  if (is.null(profile)) {
    return(c(left = NA_real_, right = NA_real_, width = NA_real_))
  }
  target <- profile$apex_height * fraction
  peak_idx <- profile$apex_idx
  n <- length(profile$x)

  left_cross <- .find_crossing(
    profile$x[seq_len(peak_idx)],
    profile$y[seq_len(peak_idx)],
    target,
    side = "left"
  )
  right_cross <- .find_crossing(
    profile$x[peak_idx:n],
    profile$y[peak_idx:n],
    target,
    side = "right"
  )

  if (!all(is.finite(c(left_cross, right_cross))) || right_cross < left_cross) {
    return(c(left = NA_real_, right = NA_real_, width = NA_real_))
  }
  a <- profile$apex_x - left_cross
  b <- right_cross - profile$apex_x
  if (a < 0 || b < 0) {
    return(c(left = NA_real_, right = NA_real_, width = NA_real_))
  }
  c(left = a, right = b, width = right_cross - left_cross)
}

#' Compute left/right half-widths at a given height fraction (fitted peak model)
#' @noRd
.peak_half_widths_fitted <- function(
  model,
  params,
  apex_location,
  location,
  fraction
) {
  domain <- range(location[is.finite(location)])
  if (
    length(domain) != 2L || !all(is.finite(domain)) || domain[1] == domain[2]
  ) {
    return(c(left = NA_real_, right = NA_real_, width = NA_real_))
  }
  apex_location <- min(max(apex_location, domain[1]), domain[2])
  if (apex_location == domain[1] || apex_location == domain[2]) {
    return(c(left = NA_real_, right = NA_real_, width = NA_real_))
  }
  apex_height <- peak_model_value(model, apex_location, params)
  if (!is.finite(apex_height) || apex_height <= 0) {
    return(c(left = NA_real_, right = NA_real_, width = NA_real_))
  }
  target <- apex_height * fraction
  fn <- function(x) peak_model_value(model, x, params) - target

  # Expand search bracket slightly beyond observed domain if a wide tail
  # crosses 5% height outside the recorded range, keeping domain as default.
  span <- domain[2] - domain[1]
  lo <- domain[1]
  hi <- domain[2]
  if (is.finite(fn(lo)) && fn(lo) > 0) {
    lo <- domain[1] - span
  }
  if (is.finite(fn(hi)) && fn(hi) > 0) {
    hi <- domain[2] + span
  }
  left_val <- fn(lo)
  right_val <- fn(hi)
  if (
    !is.finite(left_val) ||
      !is.finite(right_val) ||
      left_val > 0 ||
      right_val > 0
  ) {
    return(c(left = NA_real_, right = NA_real_, width = NA_real_))
  }

  left_cross <- tryCatch(
    stats::uniroot(
      fn,
      c(lo, apex_location),
      tol = .Machine$double.eps^0.75
    )$root,
    error = function(e) NA_real_
  )
  right_cross <- tryCatch(
    stats::uniroot(
      fn,
      c(apex_location, hi),
      tol = .Machine$double.eps^0.75
    )$root,
    error = function(e) NA_real_
  )
  if (!all(is.finite(c(left_cross, right_cross))) || right_cross < left_cross) {
    return(c(left = NA_real_, right = NA_real_, width = NA_real_))
  }
  c(
    left = apex_location - left_cross,
    right = right_cross - apex_location,
    width = right_cross - left_cross
  )
}

#' Estimate inflection-point tangent baseline width W_b
#' @noRd
.peak_tangent_width <- function(
  profile,
  component = NULL,
  apex_location = NA_real_,
  location = NULL
) {
  if (!is.null(component)) {
    # Evaluate fitted model on fine grid around FWHM to locate inflection points
    hw50 <- .peak_half_widths_fitted(
      component$model,
      component$params,
      apex_location,
      location,
      0.5
    )
    if (!is.finite(hw50[["width"]]) || hw50[["width"]] <= 0) {
      return(NA_real_)
    }
    x_grid <- seq(
      apex_location - 3 * hw50[["width"]],
      apex_location + 3 * hw50[["width"]],
      length.out = 401L
    )
    y_grid <- peak_model_value(component$model, x_grid, component$params)
    peak_idx <- which.max(y_grid)
    profile <- list(x = x_grid, y = y_grid, apex_idx = peak_idx)
  }

  if (is.null(profile) || length(profile$x) < 5L) {
    return(NA_real_)
  }
  x <- profile$x
  y <- profile$y
  peak_idx <- profile$apex_idx
  n <- length(x)
  if (peak_idx <= 2L || peak_idx >= n - 1L) {
    return(NA_real_)
  }

  # Estimate local slopes with a small symmetric linear regression window scaled
  # to peak width so high-frequency detector noise does not bias inflection points.
  half_h <- max(y, na.rm = TRUE) * 0.5
  n_fwhm <- sum(y >= half_h, na.rm = TRUE)
  half_win <- max(1L, min(15L, as.integer(floor(n_fwhm / 8))))

  slopes <- rep(NA_real_, n)
  smooth_y <- rep(NA_real_, n)
  for (idx in seq_len(n)) {
    lo_i <- max(1L, idx - half_win)
    hi_i <- min(n, idx + half_win)
    if (hi_i - lo_i < 2L) {
      next
    }
    xw <- x[lo_i:hi_i]
    yw <- y[lo_i:hi_i]
    xc <- xw - x[idx]
    xm <- mean(xc)
    denom <- sum((xc - xm)^2)
    if (denom > 0) {
      ym <- mean(yw)
      slopes[idx] <- sum((xc - xm) * (yw - ym)) / denom
      smooth_y[idx] <- ym - slopes[idx] * xm
    }
  }

  left_seg <- seq_len(peak_idx - 1L)
  right_seg <- seq.int(peak_idx + 1L, n)
  left_seg <- left_seg[is.finite(slopes[left_seg])]
  right_seg <- right_seg[is.finite(slopes[right_seg])]
  if (length(left_seg) == 0L || length(right_seg) == 0L) {
    return(NA_real_)
  }

  left_infl <- left_seg[which.max(slopes[left_seg])]
  right_infl <- right_seg[which.min(slopes[right_seg])]

  s_left <- slopes[left_infl]
  s_right <- slopes[right_infl]
  if (
    !is.finite(s_left) || !is.finite(s_right) || s_left <= 0 || s_right >= 0
  ) {
    return(NA_real_)
  }

  # Baseline intercepts where tangent line hits y = 0
  x_left_int <- x[left_infl] - smooth_y[left_infl] / s_left
  x_right_int <- x[right_infl] - smooth_y[right_infl] / s_right
  wb <- x_right_int - x_left_int
  if (!is.finite(wb) || wb <= 0) NA_real_ else wb
}

#' Robust first-difference MAD noise estimate
#' @noRd
.chrom_mad_noise <- function(value) {
  v <- value[is.finite(value)]
  if (length(v) < 4L) {
    return(NA_real_)
  }
  dv <- diff(v)
  # For Gaussian white noise, diff has sd = sqrt(2) * sigma,
  # and MAD(dv) / qnorm(0.75) = sqrt(2) * sigma.
  stats::median(abs(dv - stats::median(dv))) / (sqrt(2) * stats::qnorm(0.75))
}

#' Compendial peak-to-peak baseline noise h
#' @noRd
.chrom_peak_to_peak_noise <- function(
  location,
  value,
  peaks,
  noise_window = NULL,
  fwhm = NULL
) {
  valid <- is.finite(location) & is.finite(value)
  x <- location[valid]
  y <- value[valid]
  ord <- order(x)
  x <- x[ord]
  y <- y[ord]
  if (length(x) < 3L) {
    return(NA_real_)
  }

  if (!is.null(noise_window)) {
    in_win <- x >= noise_window[1] & x <= noise_window[2]
    if (sum(in_win) < 3L) {
      return(NA_real_)
    }
    xw <- x[in_win]
    yw <- y[in_win]
    # Remove linear baseline drift over the declared noise window per USP <621>
    fit <- stats::lm.fit(cbind(1, xw - mean(xw)), yw)
    res <- fit$residuals
    return(diff(range(res)))
  }

  # Auto-locate peak-free baseline intervals
  in_peak <- rep(FALSE, length(x))
  for (i in seq_len(nrow(peaks))) {
    lb <- peaks$left_base[i]
    rb <- peaks$right_base[i]
    if (is.finite(lb) && is.finite(rb)) {
      in_peak <- in_peak | (x >= min(lb, rb) & x <= max(lb, rb))
    }
  }
  free <- !in_peak
  if (sum(free) < 5L) {
    return(NA_real_)
  }

  # Target window width: >= 5 * median(FWHM) when available (USP <621>/EP 2.2.46)
  finite_fwhm <- if (!is.null(fwhm)) {
    fwhm[is.finite(fwhm) & fwhm > 0]
  } else {
    numeric()
  }
  min_span <- if (length(finite_fwhm) > 0L) {
    5 * stats::median(finite_fwhm)
  } else {
    0
  }

  runs <- rle(free)
  ends <- cumsum(runs$lengths)
  starts <- ends - runs$lengths + 1L
  best_h <- Inf

  for (k in which(runs$values)) {
    idx <- starts[k]:ends[k]
    if (length(idx) < 5L) {
      next
    }
    seg_x <- x[idx]
    seg_y <- y[idx]
    seg_span <- seg_x[length(seg_x)] - seg_x[1]
    if (seg_span < min_span && min_span > 0) {
      next
    }
    fit <- stats::lm.fit(cbind(1, seg_x - mean(seg_x)), seg_y)
    h_seg <- diff(range(fit$residuals))
    if (is.finite(h_seg) && h_seg < best_h) {
      best_h <- h_seg
    }
  }

  # If no single peak-free stretch met 5 * FWHM, fall back to the longest
  # peak-free stretch with >= 5 points.
  if (!is.finite(best_h)) {
    free_runs <- which(runs$values & runs$lengths >= 5L)
    if (length(free_runs) == 0L) {
      return(NA_real_)
    }
    k <- free_runs[which.max(runs$lengths[free_runs])]
    idx <- starts[k]:ends[k]
    fit <- stats::lm.fit(cbind(1, x[idx] - mean(x[idx])), y[idx])
    best_h <- diff(range(fit$residuals))
  }

  if (is.finite(best_h) && best_h > 0) best_h else NA_real_
}

#' Detect flat-top saturation plateau near a peak apex
#' @noRd
.peak_is_saturated <- function(
  location,
  value,
  left_base,
  right_base,
  saturation_tolerance = 1e-6
) {
  if (!all(is.finite(c(left_base, right_base)))) {
    return(NA)
  }
  lo <- min(left_base, right_base)
  hi <- max(left_base, right_base)
  idx <- which(location >= lo & location <= hi & is.finite(value))
  if (length(idx) < 3L) {
    return(FALSE)
  }
  ord <- order(location[idx])
  y <- value[idx[ord]]
  y_max <- max(y)
  y_min <- min(y)
  span <- y_max - y_min
  if (!is.finite(span) || span <= 0) {
    return(TRUE)
  }
  tol <- saturation_tolerance * span
  at_ceiling <- abs(y_max - y) <= tol
  runs <- rle(at_ceiling)
  any(runs$values & runs$lengths >= 3L)
}
