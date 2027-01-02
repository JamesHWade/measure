# ==============================================================================
# Spectral homogeneity of a DAD/PDA peak window
# ==============================================================================

#' Check a DAD peak for more than one spectrum
#'
#' `measure_dad_purity()` asks whether the spectrum changes across a peak. It
#' compares every scan with the spectrum at the apex, counts spectrally distinct
#' components, and runs an evolving factor analysis in a moving window.
#'
#' A peak with one spectrum throughout is *spectrally homogeneous*. That does not
#' show it is chemically pure. Two compounds with the same spectrum, or one that
#' does not absorb, look homogeneous however much they overlap.
#'
#' @param data A result of [measure_dad_prepare()], a numeric matrix, or a
#'   [measure_acquisition()].
#' @param ... For a matrix or an acquisition, arguments for
#'   [measure_dad_prepare()], such as `times`, `wavelengths`, `blank` or
#'   `baseline`.
#' @param time_range,wavelength_range Optional increasing pairs that select the
#'   peak. They apply after preparation, so a baseline sees the whole run.
#' @param noise_time_range Optional time pair with no peaks. The noise at each
#'   wavelength is then the scatter about a straight line in that stretch.
#'   Otherwise it comes from differences between neighboring scans, which is too
#'   low for a detector that smooths its output.
#' @param noise_multiplier How many times the noise a difference must reach.
#' @param angle_floor Smallest angle, in degrees, that counts as a difference.
#' @param min_signal_frac Scans below this fraction of the largest signal are
#'   left out of the decision.
#' @param efa_window Number of scans in the moving window.
#'
#' @return A `measure_dad_purity` object, a list with
#'
#'   * `is_spectrally_homogeneous`: `TRUE` when no scan differs from the apex by
#'     more than the noise allows and not even a slight sign of a second
#'     component was found.
#'   * `purity_angle`, `purity_threshold`, `max_purity_ratio`: the largest angle
#'     to the apex spectrum in degrees, the threshold at the worst scan, and the
#'     largest ratio of angle to threshold.
#'   * `estimated_rank`, `possible_rank`: spectrally distinct components with a
#'     clear excess over the noise, and with a slight one.
#'   * `singular_values`, `variance_explained_1`, `reference_spectrum`,
#'     `noise_sd`, `wavelengths`.
#'   * `profile`: one row per scan, with the angle, its threshold and the three
#'     leading singular values of the moving window.
#'   * `saturated_scans`, `saturation_assessed`: the number of saturated scans,
#'     and whether every reading was checked.
#'   * `units`, `operations`, `caveat`.
#'
#' @references
#' Keller, H. R., & Massart, D. L. (1991). Peak purity control in liquid
#' chromatography with photodiode-array detection by a fixed size moving window
#' evolving factor analysis. *Analytica Chimica Acta*, 246(2), 379-390.
#'
#' @family dad-analysis
#' @examples
#' times <- seq(0, 4, by = 0.02)
#' wavelengths <- seq(220, 320, by = 4)
#' set.seed(1)
#' two <- outer(dnorm(times, 1.9, 0.12), dnorm(wavelengths, 250, 12)) +
#'   outer(dnorm(times, 2.1, 0.12), dnorm(wavelengths, 280, 12)) +
#'   rnorm(length(times) * length(wavelengths), sd = 1e-4)
#' measure_dad_purity(two, times = times, wavelengths = wavelengths)
#' @export
measure_dad_purity <- function(
  data,
  ...,
  time_range = NULL,
  wavelength_range = NULL,
  noise_time_range = NULL,
  noise_multiplier = 3,
  angle_floor = 0.2,
  min_signal_frac = 0.1,
  efa_window = 5L
) {
  rlang::check_number_decimal(noise_multiplier, min = 0)
  rlang::check_number_decimal(angle_floor, min = 0)
  rlang::check_number_decimal(min_signal_frac, min = 0, max = 1)
  rlang::check_number_whole(efa_window, min = 3)
  signal <- .dad_as_signal(data, ...)
  cut <- .dad_cut_window(signal, time_range, wavelength_range, noise_time_range)
  .dad_purity(
    cut$signal,
    cut$noise_sd,
    noise_multiplier,
    angle_floor,
    min_signal_frac,
    efa_window
  )
}

.dad_as_signal <- function(data, ..., call = rlang::caller_env()) {
  if (inherits(data, "measure_dad_signal")) {
    if (...length() > 0L) {
      cli::cli_abort(
        "{.arg data} is already prepared, so {.arg ...} must be empty.",
        call = call
      )
    }
    return(data)
  }
  measure_dad_prepare(data, ...)
}

#' Cut a peak window out of a prepared run, with the noise of the whole run
#' @noRd
.dad_cut_window <- function(
  signal,
  time_range,
  wavelength_range,
  noise_time_range,
  call = rlang::caller_env()
) {
  noise <- if (!is.null(noise_time_range)) {
    keep <- .dad_in_range(
      signal$wavelengths,
      wavelength_range,
      "wavelength_range",
      call
    )
    .dad_wavelength_noise(
      signal$matrix[, keep, drop = FALSE],
      signal$times,
      noise_time_range
    )
  }
  if (!is.null(time_range) || !is.null(wavelength_range)) {
    signal <- .dad_crop(signal, time_range, wavelength_range, "window", call)
  }
  list(
    signal = signal,
    noise_sd = noise %||% .dad_wavelength_noise(signal$matrix, signal$times)
  )
}

.dad_purity <- function(
  signal,
  noise_sd,
  noise_multiplier = 3,
  angle_floor = 0.2,
  min_signal_frac = 0.1,
  efa_window = 5L
) {
  D <- signal$matrix
  n_t <- nrow(D)
  norms <- sqrt(rowSums(D^2))
  top <- max(norms)
  degrees <- 180 / pi

  near_apex <- top > 0 & norms >= 0.9 * top
  reference <- if (top > 0) {
    colMeans(D[near_apex, , drop = FALSE])
  } else {
    numeric(ncol(D))
  }
  reference_norm <- sqrt(sum(reference^2))
  if (reference_norm > 0) {
    reference <- reference / reference_norm
  }

  cosine <- drop(D %*% reference) / pmax(norms, 1e-300)
  angle <- acos(pmin(pmax(cosine, -1), 1)) * degrees
  angle[norms <= 0 | reference_norm <= 0] <- NA_real_
  noise_norm <- sqrt(sum(noise_sd^2))
  noise_angle <- atan(noise_multiplier * noise_norm / pmax(norms, 1e-300)) *
    degrees *
    sqrt(1 + (norms / max(reference_norm, 1e-300))^2)
  threshold <- sqrt(noise_angle^2 + angle_floor^2)
  ratio <- angle / threshold
  in_core <- norms >= min_signal_frac * top & norms > 0

  core <- if (sum(in_core) >= 2L) D[in_core, , drop = FALSE] else D
  values <- svd(core, nu = 0L, nv = 0L)$d
  rank <- .dad_rank(core, noise_sd, noise_multiplier)

  window <- min(as.integer(efa_window), n_t)
  evolving <- t(vapply(
    seq_len(n_t),
    function(i) {
      first <- min(max(1L, i - window %/% 2L), n_t - window + 1L)
      rows <- seq.int(first, length.out = window)
      svd(D[rows, , drop = FALSE], nu = 0L, nv = 0L)$d[1:3]
    },
    numeric(3)
  ))

  worst <- which(in_core)[which.max(ratio[in_core])]
  at_worst <- function(v) if (length(worst) == 1L) v[worst] else NA_real_
  labels <- as.character(signal$wavelengths)
  structure(
    list(
      is_spectrally_homogeneous = isTRUE(at_worst(ratio) <= 1) &&
        rank$high <= 1L,
      purity_angle = if (length(worst) == 1L) {
        max(angle[in_core], na.rm = TRUE)
      } else {
        NA_real_
      },
      purity_threshold = at_worst(threshold),
      max_purity_ratio = at_worst(ratio),
      estimated_rank = rank$low,
      possible_rank = rank$high,
      singular_values = values,
      variance_explained_1 = if (sum(values^2) > 0) {
        values[1L]^2 / sum(values^2)
      } else {
        NA_real_
      },
      reference_spectrum = stats::setNames(reference, labels),
      wavelengths = signal$wavelengths,
      profile = tibble::tibble(
        time = signal$times,
        total_absorbance = rowSums(pmax(D, 0)),
        spectral_norm = norms,
        spectral_angle = angle,
        purity_threshold = threshold,
        purity_ratio = ratio,
        in_core = in_core,
        efa_sv1 = evolving[, 1L],
        efa_sv2 = evolving[, 2L],
        efa_sv3 = evolving[, 3L]
      ),
      noise_sd = stats::setNames(noise_sd, labels),
      saturated_scans = sum(rowSums(signal$saturated, na.rm = TRUE) > 0L),
      saturation_assessed = !anyNA(signal$saturated),
      units = signal$units,
      operations = signal$operations,
      caveat = paste(
        "Spectral homogeneity does not prove chemical purity. Compounds with",
        "the same spectrum, or with no absorbance, cannot be seen here."
      )
    ),
    class = "measure_dad_purity"
  )
}

#' @export
print.measure_dad_purity <- function(x, ...) {
  cat("<measure_dad_purity>\n")
  cat(
    "  Spectra:          ",
    if (isTRUE(x$is_spectrally_homogeneous)) {
      "homogeneous (this does not show chemical purity)"
    } else if (x$estimated_rank <= 1L && isTRUE(x$max_purity_ratio <= 1)) {
      "a weak second spectrum is possible"
    } else {
      "more than one spectrum across the peak"
    },
    "\n",
    sep = ""
  )
  cat(
    "  Distinct spectra: ",
    x$estimated_rank,
    if (x$possible_rank > x$estimated_rank) {
      paste0(" clear, ", x$possible_rank, " possible")
    },
    "\n",
    sep = ""
  )
  cat(
    "  Largest angle:    ",
    signif(x$purity_angle, 3),
    " degrees (threshold ",
    signif(x$purity_threshold, 3),
    " at the worst scan, ratio ",
    signif(x$max_purity_ratio, 3),
    ")\n",
    sep = ""
  )
  cat(
    "  Saturation:       ",
    if (x$saturated_scans > 0L) {
      paste(x$saturated_scans, "saturated scans")
    } else if (x$saturation_assessed) {
      "checked, none"
    } else {
      "not assessed"
    },
    "\n",
    sep = ""
  )
  invisible(x)
}

#' @export
tidy.measure_dad_purity <- function(x, ...) {
  x$profile
}
