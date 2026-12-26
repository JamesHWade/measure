# ==============================================================================
# Frequency-Domain FT-NMR Referencing & Multiplet/Integral Extraction
#
# Provides physically sound FT-NMR post-FFT operations that respect the
# Fourier-transform frequency axis:
# - measure_nmr_solvent_shifts(): IUPAC/Fulmer (2010) residual solvent/TMS lock shifts
# - measure_reference_nmr(): Strictly rigid scalar chemical-shift referencing
#   preserving exact J-couplings (Hz), lineshapes, and quantitative integrals
# - measure_nmr_extract_multiplets(): Hz-space multiplet clustering, first-order
#   J-coupling estimation, and quantitative relative integration
# ==============================================================================

.nmr_solvent_table <- tibble::tibble(
  solvent = c(
    "TMS",
    "CDCl3",
    "DMSO-d6",
    "CD3OD",
    "D2O",
    "CD3CN",
    "acetone-d6",
    "C6D6",
    "CD2Cl2",
    "THF-d8",
    "toluene-d8",
    "pyridine-d5"
  ),
  shift_1h_ppm = c(
    0.00,
    7.26,
    2.50,
    3.31,
    4.79,
    1.94,
    2.05,
    7.16,
    5.32,
    1.72,
    2.08,
    8.74
  ),
  shift_13c_ppm = c(
    0.00,
    77.16,
    39.52,
    49.00,
    NA_real_,
    1.32,
    29.84,
    128.06,
    53.84,
    67.21,
    20.43,
    150.35
  ),
  water_1h_ppm = c(
    NA_real_,
    1.56,
    3.33,
    4.87,
    4.79,
    2.13,
    2.84,
    0.40,
    1.52,
    2.46,
    0.43,
    4.92
  )
)

.nmr_normalize_solvent_name <- function(solvent) {
  if (
    is.null(solvent) || !rlang::is_string(solvent) || !nzchar(trimws(solvent))
  ) {
    return(NA_character_)
  }
  key <- gsub("[^a-z0-9]", "", tolower(trimws(solvent)))
  aliases <- c(
    tms = "TMS",
    cdcl3 = "CDCl3",
    chloroformd = "CDCl3",
    chloroform = "CDCl3",
    dmsod6 = "DMSO-d6",
    dmso = "DMSO-d6",
    cd3od = "CD3OD",
    meod = "CD3OD",
    meodd4 = "CD3OD",
    methanold4 = "CD3OD",
    d2o = "D2O",
    water = "D2O",
    cd3cn = "CD3CN",
    acetonitriled3 = "CD3CN",
    acetoned6 = "acetone-d6",
    acetone = "acetone-d6",
    c6d6 = "C6D6",
    benzened6 = "C6D6",
    cd2cl2 = "CD2Cl2",
    dcm = "CD2Cl2",
    thfd8 = "THF-d8",
    thf = "THF-d8",
    toluened8 = "toluene-d8",
    toluene = "toluene-d8",
    pyridined5 = "pyridine-d5",
    pyridine = "pyridine-d5"
  )
  if (key %in% names(aliases)) {
    return(unname(aliases[[key]]))
  }
  NA_character_
}

.nmr_parabolic_apex <- function(x, y, idx) {
  n <- length(y)
  if (idx <= 1L || idx >= n) {
    return(list(ppm = x[idx], value = y[idx]))
  }
  y1 <- y[idx - 1L]
  y2 <- y[idx]
  y3 <- y[idx + 1L]
  denom <- y1 - 2 * y2 + y3
  if (!is.finite(denom) || abs(denom) < 1e-12) {
    return(list(ppm = x[idx], value = y2))
  }
  delta <- 0.5 * (y1 - y3) / denom
  delta <- max(-0.5, min(0.5, delta))
  step <- if (delta >= 0) x[idx + 1L] - x[idx] else x[idx] - x[idx - 1L]
  ppm_apex <- x[idx] + delta * step
  val_apex <- y2 - 0.25 * (y1 - y3) * delta
  list(ppm = as.numeric(ppm_apex), value = as.numeric(val_apex))
}

#' Standard NMR residual solvent and TMS chemical-shift reference table
#'
#' Returns the standard residual solvent and TMS lock shifts in ppm for
#' \eqn{^1\text{H}} and \eqn{^{13}\text{C}} NMR spectroscopy following Fulmer
#' et al. (2010), together with typical residual water chemical shifts in
#' \eqn{^1\text{H}} NMR.
#'
#' @return A tibble with columns `solvent`, `shift_1h_ppm`, `shift_13c_ppm`,
#'   and `water_1h_ppm`.
#'
#' @references
#' Fulmer, G. R., et al. (2010). NMR Chemical Shifts of Trace Impurities:
#' Common Laboratory Solvents, Organics, and Gases in Deuterated Solvents
#' Relevant to the Organometallic Chemist. *Organometallics*, 29(9), 2176-2179.
#'
#' @examples
#' measure_nmr_solvent_shifts()
#'
#' @seealso [measure_reference_nmr()], [measure_nmr_extract_multiplets()]
#' @export
measure_nmr_solvent_shifts <- function() {
  .nmr_solvent_table
}

#' Rigidly reference a 1D FT-NMR chemical-shift axis
#'
#' Applies a strictly rigid scalar chemical-shift offset
#' (\eqn{\delta' = \delta + \Delta\delta_0}) to a 1D NMR spectrum
#' ([measure_nmr_fid_result][measure_process_nmr_fid()], [measure_record()], or
#' [new_measure_tbl()]). Unlike nonlinear time-warping alignment, rigid
#' referencing preserves all inter-line frequency differences
#' (\eqn{J}-couplings in Hz), Lorentzian lineshapes, and peak integrals
#' identically.
#'
#' The shift \eqn{\Delta\delta_0} can be determined in three ways:
#' 1. Explicit additive offset via `shift_ppm`.
#' 2. Explicit observed-to-target peak lock via `observed_ppm` and `target_ppm`
#'    (\eqn{\Delta\delta_0 = \text{target} - \text{observed}}).
#' 3. Automatic lock-peak search around a standard residual solvent or TMS
#'    resonance (`solvent`, e.g., `"CDCl3"`, `"DMSO-d6"`, `"TMS"`) or custom
#'    `target_ppm` within `±search_window_ppm`, refined by parabolic sub-bin
#'    apex interpolation.
#'
#' @param x A `measure_nmr_fid_result` (from [measure_process_nmr_fid()]), a
#'   `measure_record`, or a `measure_tbl`.
#' @param solvent Optional solvent or internal reference name (e.g. `"CDCl3"`,
#'   `"DMSO-d6"`, `"TMS"`). Defaults to `x$acqus$solvent` when `x` is a
#'   `measure_nmr_fid_result` and neither `shift_ppm` nor `target_ppm` is
#'   supplied.
#' @param nucleus Nucleus (`"1H"` or `"13C"`). Inferred from `x$acqus$nucleus`
#'   when available; defaults to `"1H"`.
#' @param target_ppm Optional explicit target chemical shift (in ppm) for the
#'   reference signal (overrides `solvent` table lookup).
#' @param observed_ppm Optional explicit observed chemical shift (in ppm) of
#'   the reference peak. When omitted and `shift_ppm` is `NULL`, the strongest
#'   local peak within `target_ppm ± search_window_ppm` is located and refined
#'   by parabolic sub-bin interpolation.
#' @param search_window_ppm Half-width in ppm around `target_ppm` searched for
#'   the reference peak when `observed_ppm` is `NULL`. Defaults to `0.35` ppm
#'   for `"1H"` and `2.0` ppm for `"13C"`.
#' @param shift_ppm Optional explicit additive shift in ppm applied directly
#'   without searching (`ppm_new = ppm_old + shift_ppm`).
#'
#' @return An object of the same class as `x` with the rigidly shifted chemical
#'   shift axis and an attached `reference_info` attribute (and updated
#'   `$decisions`, `$provenance`, and `$decision_sha256` when `x` is a
#'   `measure_nmr_fid_result`).
#'
#' @examples
#' fid_dir <- system.file("extdata", "aspirin-bruker-1h", package = "measure")
#' raw_rec <- measure_read_bruker_fid(
#'   fid_dir, "aspirin", "scan-01", "1h-fid", "bruker-aspirin"
#' )
#' res <- measure_process_nmr_fid(raw_rec, acqus = fid_dir, zf_size = 32768L)
#' ref <- measure_reference_nmr(res, solvent = "CDCl3")
#' attr(ref, "reference_info")
#'
#' @seealso [measure_nmr_solvent_shifts()], [measure_process_nmr_fid()],
#'   [measure_nmr_extract_multiplets()]
#' @export
measure_reference_nmr <- function(
  x,
  solvent = NULL,
  nucleus = NULL,
  target_ppm = NULL,
  observed_ppm = NULL,
  search_window_ppm = NULL,
  shift_ppm = NULL
) {
  call <- rlang::current_env()

  if (inherits(x, "measure_nmr_fid_result")) {
    spec <- x$spectrum
    nuc <- nucleus %||% x$acqus$nucleus %||% "1H"
    solv <- solvent %||% x$acqus$solvent
  } else if (is_measure_record(x)) {
    validate_measure_record(x)
    if (nrow(x$curves) == 0L) {
      cli::cli_abort("{.arg x} has no curves to reference.", call = call)
    }
    spec <- x$curves$.measures[[1L]]
    nuc <- nucleus %||% "1H"
    solv <- solvent
  } else if (is_measure_tbl(x)) {
    spec <- x
    nuc <- nucleus %||% "1H"
    solv <- solvent
  } else {
    cli::cli_abort(
      "{.arg x} must be a {.cls measure_nmr_fid_result}, {.cls measure_record}, or {.cls measure_tbl}.",
      call = call
    )
  }

  nuc <- toupper(trimws(as.character(nuc)))
  if (!(nuc %in% c("1H", "13C"))) {
    cli::cli_abort(
      "{.arg nucleus} must be {.val 1H} or {.val 13C}.",
      call = call
    )
  }

  if (!is.null(shift_ppm)) {
    if (
      !is.numeric(shift_ppm) ||
        length(shift_ppm) != 1L ||
        !is.finite(shift_ppm)
    ) {
      cli::cli_abort(
        "{.arg shift_ppm} must be a single finite number.",
        call = call
      )
    }
    delta <- as.numeric(shift_ppm)
    ref_info <- list(
      method = "explicit_shift",
      solvent = solv %||% NA_character_,
      nucleus = nuc,
      observed_ppm = NA_real_,
      target_ppm = NA_real_,
      shift_ppm = delta
    )
  } else {
    if (is.null(target_ppm)) {
      canon <- .nmr_normalize_solvent_name(solv)
      if (is.na(canon)) {
        cli::cli_abort(
          "Supply {.arg shift_ppm}, {.arg target_ppm}, or a supported {.arg solvent} from {.fn measure_nmr_solvent_shifts}.",
          call = call
        )
      }
      row <- .nmr_solvent_table[
        .nmr_solvent_table$solvent == canon,
        ,
        drop = FALSE
      ]
      target_ppm <- if (identical(nuc, "1H")) {
        row$shift_1h_ppm[[1L]]
      } else {
        row$shift_13c_ppm[[1L]]
      }
      if (is.na(target_ppm)) {
        cli::cli_abort(
          "Solvent {.val {canon}} has no standard {nuc} reference shift; supply {.arg target_ppm} explicitly.",
          call = call
        )
      }
      solv <- canon
    } else if (
      !is.numeric(target_ppm) ||
        length(target_ppm) != 1L ||
        !is.finite(target_ppm)
    ) {
      cli::cli_abort(
        "{.arg target_ppm} must be a single finite number.",
        call = call
      )
    }

    if (is.null(observed_ppm)) {
      win <- search_window_ppm %||% if (identical(nuc, "1H")) 0.35 else 2.0
      if (
        !is.numeric(win) || length(win) != 1L || !is.finite(win) || win <= 0
      ) {
        cli::cli_abort(
          "{.arg search_window_ppm} must be a single positive finite number.",
          call = call
        )
      }
      idx <- which(
        spec$location >= (target_ppm - win) &
          spec$location <= (target_ppm + win) &
          is.finite(spec$value)
      )
      if (length(idx) < 3L) {
        cli::cli_abort(
          "No spectral points found within {target_ppm} +/- {win} ppm to locate the reference lock peak.",
          call = call
        )
      }
      best_local <- idx[which.max(spec$value[idx])]
      apex <- .nmr_parabolic_apex(spec$location, spec$value, best_local)
      observed_ppm <- apex$ppm
      method <- "lock_peak_search"
    } else {
      if (
        !is.numeric(observed_ppm) ||
          length(observed_ppm) != 1L ||
          !is.finite(observed_ppm)
      ) {
        cli::cli_abort(
          "{.arg observed_ppm} must be a single finite number.",
          call = call
        )
      }
      method <- "explicit_lock_pair"
    }

    delta <- as.numeric(target_ppm) - as.numeric(observed_ppm)
    ref_info <- list(
      method = method,
      solvent = solv %||% NA_character_,
      nucleus = nuc,
      observed_ppm = as.numeric(observed_ppm),
      target_ppm = as.numeric(target_ppm),
      shift_ppm = delta
    )
  }

  if (inherits(x, "measure_nmr_fid_result")) {
    out <- x
    out$spectrum <- new_measure_tbl(
      location = x$spectrum$location + delta,
      value = x$spectrum$value
    )
    out$record$curves$.measures <- new_measure_list(lapply(
      x$record$curves$.measures,
      function(m) {
        new_measure_tbl(location = m$location + delta, value = m$value)
      }
    ))
    out$decisions$reference_shift_ppm <-
      (out$decisions$reference_shift_ppm %||% 0) + delta
    out$decision_sha256 <- digest::digest(out$decisions, algo = "sha256")
    ref_row <- which(out$provenance$stage == "chemical_shift_referencing")
    if (length(ref_row) == 1L) {
      out$provenance$summary[[ref_row]] <- sprintf(
        "shift=%+.6f ppm (%s)",
        out$decisions$reference_shift_ppm,
        ref_info$method
      )
    }
    attr(out, "reference_info") <- ref_info
    return(out)
  }

  if (is_measure_record(x)) {
    out <- x
    out$curves$.measures <- new_measure_list(lapply(
      x$curves$.measures,
      function(m) {
        new_measure_tbl(location = m$location + delta, value = m$value)
      }
    ))
    attr(out, "reference_info") <- ref_info
    return(out)
  }

  out <- new_measure_tbl(location = x$location + delta, value = x$value)
  attr(out, "reference_info") <- ref_info
  out
}

.nmr_classify_multiplet <- function(line_ppm, line_heights, freq_mhz) {
  n_lines <- length(line_ppm)
  if (n_lines <= 1L) {
    return(list(multiplicity = "s", j_hz = numeric()))
  }
  ord <- order(line_ppm, decreasing = TRUE)
  p <- line_ppm[ord]
  h <- line_heights[ord]
  h_rel <- h / max(h, 1e-12)
  diffs_hz <- abs(diff(p)) * freq_mhz

  if (n_lines == 2L) {
    j_val <- round(diffs_hz[1L], 2)
    return(list(multiplicity = "d", j_hz = j_val))
  }

  if (n_lines == 3L) {
    j_mean <- mean(diffs_hz)
    j_tol <- max(0.6, 0.15 * j_mean)
    if (abs(diffs_hz[1L] - diffs_hz[2L]) <= j_tol) {
      # Check 1:2:1-like center dominance for true triplet vs overlapping dd
      if (h_rel[2L] >= 0.7 * max(h_rel[1L], h_rel[3L])) {
        return(list(multiplicity = "t", j_hz = round(j_mean, 2)))
      }
    }
    return(list(
      multiplicity = "m",
      j_hz = round(sort(diffs_hz, decreasing = TRUE), 2)
    ))
  }

  if (n_lines == 4L) {
    j_outer <- 0.5 * (diffs_hz[1L] + diffs_hz[3L])
    j_span <- abs(p[1L] - p[3L]) * freq_mhz
    j_span2 <- abs(p[2L] - p[4L]) * freq_mhz
    j_tol <- max(0.6, 0.15 * max(diffs_hz))
    # Quartet: 3 equal spacings (1:3:3:1)
    if (
      abs(diffs_hz[1L] - diffs_hz[2L]) <= j_tol &&
        abs(diffs_hz[2L] - diffs_hz[3L]) <= j_tol &&
        mean(h_rel[c(2L, 3L)]) > mean(h_rel[c(1L, 4L)])
    ) {
      return(list(multiplicity = "q", j_hz = round(mean(diffs_hz), 2)))
    }
    # Doublet of doublets: outer spacings match (J_small) and 1-3 / 2-4 match (J_large)
    if (
      abs(diffs_hz[1L] - diffs_hz[3L]) <= j_tol &&
        abs(j_span - j_span2) <= j_tol
    ) {
      j_pair <- sort(c(j_outer, 0.5 * (j_span + j_span2)), decreasing = TRUE)
      return(list(multiplicity = "dd", j_hz = round(j_pair, 2)))
    }
    return(list(
      multiplicity = "m",
      j_hz = round(sort(diffs_hz, decreasing = TRUE), 2)
    ))
  }

  # 5+ lines: check regular quintet / sextet / septet or symmetric dt/td
  j_mean <- mean(diffs_hz)
  j_tol <- max(0.7, 0.18 * j_mean)
  if (all(abs(diffs_hz - j_mean) <= j_tol)) {
    mult <- switch(
      as.character(n_lines),
      "5" = "quint",
      "6" = "sext",
      "7" = "sept",
      "m"
    )
    return(list(multiplicity = mult, j_hz = round(j_mean, 2)))
  }
  if (n_lines == 6L) {
    # Doublet of triplets or triplet of doublets: symmetric outer gaps
    if (abs(diffs_hz[1L] - diffs_hz[5L]) <= j_tol) {
      j1 <- 0.5 * (diffs_hz[1L] + diffs_hz[5L])
      j2 <- abs(p[1L] - p[3L]) * freq_mhz
      return(list(
        multiplicity = "td",
        j_hz = round(sort(c(j1, j2), decreasing = TRUE), 2)
      ))
    }
  }
  list(multiplicity = "m", j_hz = numeric())
}

.nmr_default_exclusions <- function(solvent, nucleus) {
  canon <- .nmr_normalize_solvent_name(solvent)
  if (is.na(canon)) {
    return(list())
  }
  row <- .nmr_solvent_table[.nmr_solvent_table$solvent == canon, , drop = FALSE]
  if (identical(nucleus, "1H")) {
    out <- list()
    s1 <- row$shift_1h_ppm[[1L]]
    if (is.finite(s1) && canon != "TMS") {
      out[[length(out) + 1L]] <- list(
        lo_ppm = s1 - 0.04,
        hi_ppm = s1 + 0.04,
        label = paste0(canon, "_residual")
      )
    }
    # Always exclude TMS if present around 0.00
    out[[length(out) + 1L]] <- list(
      lo_ppm = -0.08,
      hi_ppm = 0.08,
      label = "TMS"
    )
    return(out)
  }
  s13 <- row$shift_13c_ppm[[1L]]
  if (is.finite(s13) && canon != "TMS") {
    return(list(list(
      lo_ppm = s13 - 1.5,
      hi_ppm = s13 + 1.5,
      label = paste0(canon, "_solvent")
    )))
  }
  list()
}

#' Extract FT-NMR multiplets, scalar J-couplings, and quantitative integrals
#'
#' Performs physical frequency-domain peak picking, Hz-space multiplet
#' grouping, first-order scalar coupling (\eqn{J}, Hz) estimation, and
#' quantitative trapezoidal integration on a processed 1D FT-NMR spectrum
#' ([measure_nmr_fid_result][measure_process_nmr_fid()], [measure_record()], or
#' [new_measure_tbl()]).
#'
#' Grouping and coupling calculations operate in exact frequency units
#' (\eqn{\Delta\nu = \Delta\delta \cdot \nu_0} in Hz) rather than index or
#' warped coordinates, preserving field-invariant \eqn{J}-couplings across
#' spectrometers.
#'
#' @param x A `measure_nmr_fid_result`, `measure_record`, or `measure_tbl`.
#' @param frequency_mhz Spectrometer observe frequency in MHz (`SFO1`/`BF1`).
#'   Inferred automatically from `x$acqus$bf1_mhz` for
#'   `measure_nmr_fid_result`; required when `x` has no acquisition metadata.
#' @param nucleus Observe nucleus: `"1H"` or `"13C"`. Inferred from
#'   `x$acqus$nucleus` when available; defaults to `"1H"`.
#' @param solvent Optional solvent name used when `exclude_intervals = "auto"`.
#' @param exclude_intervals Optional excluded spectral intervals: `NULL` (no
#'   exclusions), `"auto"` (exclude standard residual solvent + TMS windows),
#'   or a data frame / list of `list(lo_ppm = ..., hi_ppm = ...)`.
#' @param snr_threshold Minimum peak signal-to-noise ratio above baseline noise
#'   (estimated via MAD of first differences). Defaults to `10`.
#' @param min_relative_height Minimum peak height as a fraction of the tallest
#'   non-excluded peak. Defaults to `0.02`.
#' @param cluster_hz Maximum separation in Hz between adjacent lines assigned
#'   to the same multiplet (for `"1H"`). Defaults to `22` Hz. For `"13C"`,
#'   lines are not merged into spin multiplets by default (`cluster_hz = 0`).
#' @param integration_pad_hz Half-width padding in Hz added on each side of a
#'   multiplet's outermost lines when computing its local integral bounds.
#'   Defaults to `12` Hz for `"1H"` and `5` Hz for `"13C"`.
#' @param reference_protons Optional known total proton count used to scale
#'   `rel_integral` across all extracted multiplets. When `NULL`, `rel_integral`
#'   is normalized so the median multiplet area equals `1.0`.
#'
#' @return A tibble with one row per extracted multiplet/peak and columns:
#'   - `multiplet_id`: Integer index (ordered downfield to upfield).
#'   - `center_ppm`: Intensity-weighted multiplet center in ppm.
#'   - `lo_ppm`, `hi_ppm`: Integration bounds in ppm.
#'   - `n_lines`: Number of resolved fine-structure lines.
#'   - `multiplicity`: Estimated first-order multiplicity (`"s"`, `"d"`, `"t"`,
#'     `"q"`, `"dd"`, `"td"`, `"quint"`, `"sext"`, `"sept"`, `"m"`).
#'   - `j_hz`: List-column of estimated scalar couplings in Hz.
#'   - `j_hz_label`: Formatted coupling summary (e.g. `"7.8, 1.6"` or `NA`).
#'   - `area`: Local endpoint-baseline-corrected trapezoidal area.
#'   - `rel_integral`: Relative quantitative integral.
#'   - `max_height`: Maximum peak intensity in the multiplet.
#'   - `snr`: Peak signal-to-noise ratio.
#'   - `lines`: List-column of per-line tibbles (`ppm`, `height`, `snr`).
#'
#' @examples
#' fid_dir <- system.file("extdata", "aspirin-bruker-1h", package = "measure")
#' raw_rec <- measure_read_bruker_fid(
#'   fid_dir, "aspirin", "scan-01", "1h-fid", "bruker-aspirin"
#' )
#' res <- measure_process_nmr_fid(
#'   raw_rec, acqus = fid_dir, zf_size = 32768L,
#'   digital_filter_method = "exact_phase",
#'   first_point_scale = 0.5,
#'   baseline_method = "arpls"
#' )
#' measure_nmr_extract_multiplets(res, exclude_intervals = "auto")
#'
#' @seealso [measure_process_nmr_fid()], [measure_reference_nmr()],
#'   [measure_export_nmr_evidence()]
#' @export
measure_nmr_extract_multiplets <- function(
  x,
  frequency_mhz = NULL,
  nucleus = NULL,
  solvent = NULL,
  exclude_intervals = NULL,
  snr_threshold = 10,
  min_relative_height = 0.02,
  cluster_hz = NULL,
  integration_pad_hz = NULL,
  reference_protons = NULL
) {
  call <- rlang::current_env()

  if (inherits(x, "measure_nmr_fid_result")) {
    spec <- x$spectrum
    freq <- frequency_mhz %||% x$acqus$bf1_mhz %||% x$acqus$sfo1_mhz
    nuc <- nucleus %||% x$acqus$nucleus %||% "1H"
    solv <- solvent %||% x$acqus$solvent
  } else if (is_measure_record(x)) {
    validate_measure_record(x)
    spec <- x$curves$.measures[[1L]]
    freq <- frequency_mhz
    nuc <- nucleus %||% "1H"
    solv <- solvent
  } else if (is_measure_tbl(x)) {
    spec <- x
    freq <- frequency_mhz
    nuc <- nucleus %||% "1H"
    solv <- solvent
  } else {
    cli::cli_abort(
      "{.arg x} must be a {.cls measure_nmr_fid_result}, {.cls measure_record}, or {.cls measure_tbl}.",
      call = call
    )
  }

  if (
    is.null(freq) ||
      !is.numeric(freq) ||
      length(freq) != 1L ||
      !is.finite(freq) ||
      freq <= 0
  ) {
    cli::cli_abort(
      "{.arg frequency_mhz} must be a single positive finite spectrometer frequency in MHz.",
      call = call
    )
  }
  nuc <- toupper(trimws(as.character(nuc)))
  if (!(nuc %in% c("1H", "13C"))) {
    cli::cli_abort(
      "{.arg nucleus} must be {.val 1H} or {.val 13C}.",
      call = call
    )
  }
  if (is.null(cluster_hz)) {
    cluster_hz <- if (identical(nuc, "1H")) 22 else 0
  }
  if (is.null(integration_pad_hz)) {
    integration_pad_hz <- if (identical(nuc, "1H")) 12 else 5
  }

  # Sort strictly descending in ppm (standard NMR convention)
  ord <- order(spec$location, decreasing = TRUE)
  ppm <- as.numeric(spec$location[ord])
  val <- as.numeric(spec$value[ord])
  n <- length(ppm)

  # Robust high-frequency noise estimate from first differences
  d1 <- diff(val)
  noise_sd <- stats::mad(d1, center = 0, constant = 1.4826) / sqrt(2)
  if (!is.finite(noise_sd) || noise_sd <= 0) {
    noise_sd <- max(stats::sd(val) * 1e-4, .Machine$double.eps)
  }

  # Build exclusion mask
  excl <- if (identical(exclude_intervals, "auto")) {
    .nmr_default_exclusions(solv, nuc)
  } else {
    .nmr_export_normalize_intervals(exclude_intervals)
  }
  masked <- rep(FALSE, n)
  for (iv in excl) {
    masked <- masked | (ppm >= iv$lo_ppm & ppm <= iv$hi_ppm)
  }

  unmasked_vals <- val[!masked & is.finite(val)]
  max_sig <- if (length(unmasked_vals) > 0L) max(unmasked_vals) else 0
  height_floor <- max(snr_threshold * noise_sd, min_relative_height * max_sig)

  # Local maxima detection with parabolic sub-bin refinement
  is_peak <- rep(FALSE, n)
  if (n >= 3L) {
    mid <- seq.int(2L, n - 1L)
    is_peak[mid] <- !masked[mid] &
      val[mid] >= height_floor &
      val[mid] > val[mid - 1L] &
      val[mid] >= val[mid + 1L]
  }
  peak_idx <- which(is_peak)

  empty_out <- tibble::tibble(
    multiplet_id = integer(),
    center_ppm = numeric(),
    lo_ppm = numeric(),
    hi_ppm = numeric(),
    n_lines = integer(),
    multiplicity = character(),
    j_hz = list(),
    j_hz_label = character(),
    area = numeric(),
    rel_integral = numeric(),
    max_height = numeric(),
    snr = numeric(),
    lines = list()
  )
  if (length(peak_idx) == 0L) {
    return(empty_out)
  }

  # Refine sub-bin peak positions & heights
  pk_ppm <- numeric(length(peak_idx))
  pk_val <- numeric(length(peak_idx))
  for (k in seq_along(peak_idx)) {
    ap <- .nmr_parabolic_apex(ppm, val, peak_idx[k])
    pk_ppm[k] <- ap$ppm
    pk_val[k] <- ap$value
  }
  # Suppress tiny shoulder duplicates within 0.35 Hz
  min_line_sep_ppm <- 0.35 / freq
  keep_pk <- rep(TRUE, length(pk_ppm))
  if (length(pk_ppm) > 1L) {
    for (k in seq_len(length(pk_ppm) - 1L)) {
      if (!keep_pk[k]) {
        next
      }
      if (abs(pk_ppm[k] - pk_ppm[k + 1L]) < min_line_sep_ppm) {
        if (pk_val[k] >= pk_val[k + 1L]) {
          keep_pk[k + 1L] <- FALSE
        } else {
          keep_pk[k] <- FALSE
        }
      }
    }
  }
  pk_ppm <- pk_ppm[keep_pk]
  pk_val <- pk_val[keep_pk]

  # Cluster adjacent lines in Hz (descending ppm order)
  n_pk <- length(pk_ppm)
  cluster_id <- integer(n_pk)
  cid <- 1L
  cluster_id[1L] <- cid
  if (n_pk > 1L) {
    for (k in 2L:n_pk) {
      gap_hz <- abs(pk_ppm[k - 1L] - pk_ppm[k]) * freq
      if (cluster_hz > 0 && gap_hz <= cluster_hz) {
        cluster_id[k] <- cid
      } else {
        cid <- cid + 1L
        cluster_id[k] <- cid
      }
    }
  }

  n_clust <- cid
  pad_ppm <- integration_pad_hz / freq
  center_ppm <- numeric(n_clust)
  lo_ppm <- numeric(n_clust)
  hi_ppm <- numeric(n_clust)
  n_lines <- integer(n_clust)
  multiplicity <- character(n_clust)
  j_list <- vector("list", n_clust)
  j_lbl <- character(n_clust)
  area <- numeric(n_clust)
  max_h <- numeric(n_clust)
  snr_vec <- numeric(n_clust)
  lines_list <- vector("list", n_clust)

  for (g in seq_len(n_clust)) {
    sel <- which(cluster_id == g)
    lp <- pk_ppm[sel]
    lh <- pk_val[sel]
    n_lines[g] <- length(sel)
    center_ppm[g] <- sum(lp * lh) / sum(lh)
    max_h[g] <- max(lh)
    snr_vec[g] <- max_h[g] / noise_sd
    lines_list[[g]] <- tibble::tibble(
      ppm = lp,
      height = lh,
      snr = lh / noise_sd
    )

    if (identical(nuc, "1H")) {
      cls <- .nmr_classify_multiplet(lp, lh, freq)
      multiplicity[g] <- cls$multiplicity
      j_list[[g]] <- cls$j_hz
      j_lbl[g] <- if (length(cls$j_hz) > 0L) {
        paste(sprintf("%.2f", cls$j_hz), collapse = ", ")
      } else {
        NA_character_
      }
    } else {
      multiplicity[g] <- "s"
      j_list[[g]] <- numeric()
      j_lbl[g] <- NA_character_
    }

    # Integration bounds clipped against neighboring clusters so intervals never overlap
    hi_b <- max(lp) + pad_ppm
    lo_b <- min(lp) - pad_ppm
    if (g > 1L) {
      prev_min <- min(pk_ppm[cluster_id == (g - 1L)])
      hi_b <- min(hi_b, 0.5 * (max(lp) + prev_min))
    }
    if (g < n_clust) {
      next_max <- max(pk_ppm[cluster_id == (g + 1L)])
      lo_b <- max(lo_b, 0.5 * (min(lp) + next_max))
    }
    lo_ppm[g] <- lo_b
    hi_ppm[g] <- hi_b

    reg_idx <- which(ppm >= lo_b & ppm <= hi_b)
    if (length(reg_idx) >= 2L) {
      x_reg <- rev(ppm[reg_idx])
      y_reg <- rev(val[reg_idx])
      # Local linear endpoint baseline removal for robust quantitative area
      bl_reg <- y_reg[1L] +
        (y_reg[length(y_reg)] - y_reg[1L]) *
          (x_reg - x_reg[1L]) /
          max(x_reg[length(x_reg)] - x_reg[1L], 1e-12)
      yy <- y_reg - bl_reg
      area[g] <- sum(0.5 * (yy[-1L] + yy[-length(yy)]) * diff(x_reg))
    } else {
      area[g] <- 0
    }
  }

  pos_area <- pmax(area, 0)
  total_area <- sum(pos_area)
  if (!is.null(reference_protons) && total_area > 0) {
    rel_int <- pos_area * (as.numeric(reference_protons) / total_area)
  } else {
    med_a <- stats::median(pos_area[pos_area > 0])
    rel_int <- if (is.finite(med_a) && med_a > 0) pos_area / med_a else pos_area
  }

  tibble::tibble(
    multiplet_id = seq_len(n_clust),
    center_ppm = center_ppm,
    lo_ppm = lo_ppm,
    hi_ppm = hi_ppm,
    n_lines = n_lines,
    multiplicity = multiplicity,
    j_hz = j_list,
    j_hz_label = j_lbl,
    area = area,
    rel_integral = rel_int,
    max_height = max_h,
    snr = snr_vec,
    lines = lines_list
  )
}
