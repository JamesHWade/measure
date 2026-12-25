# Export digest-pinned measured NMR evidence bundles bridging R measure objects
# (1D FID / processed spectra and 2D correlation planes) into measure-service (#290).

.nmr_export_check_scalar_string <- function(x, arg, allow_null = FALSE) {
  if (is.null(x)) {
    if (allow_null) {
      return(NULL)
    }
    cli::cli_abort("{.arg {arg}} must be a non-empty character scalar.")
  }
  if (!is.character(x) || length(x) != 1L || is.na(x) || !nzchar(trimws(x))) {
    cli::cli_abort("{.arg {arg}} must be a non-empty character scalar.")
  }
  trimws(x)
}

.nmr_export_normalize_intervals <- function(intervals) {
  if (is.null(intervals) || length(intervals) == 0L) {
    return(list())
  }
  if (is.data.frame(intervals)) {
    req <- c("lo_ppm", "hi_ppm")
    if (!all(req %in% names(intervals))) {
      cli::cli_abort(
        "Excluded interval data frames must include {.field lo_ppm} and {.field hi_ppm}."
      )
    }
    out <- vector("list", nrow(intervals))
    for (i in seq_len(nrow(intervals))) {
      lo <- as.numeric(intervals$lo_ppm[i])
      hi <- as.numeric(intervals$hi_ppm[i])
      if (!is.finite(lo) || !is.finite(hi)) {
        cli::cli_abort("Excluded interval bounds must be finite numbers.")
      }
      if (lo > hi) {
        tmp <- lo
        lo <- hi
        hi <- tmp
      }
      lbl <- if ("label" %in% names(intervals)) {
        as.character(intervals$label[i])
      } else {
        "excluded_solvent"
      }
      out[[i]] <- list(lo_ppm = lo, hi_ppm = hi, label = lbl)
    }
    return(out)
  }
  if (is.list(intervals)) {
    out <- vector("list", length(intervals))
    for (i in seq_along(intervals)) {
      item <- intervals[[i]]
      if (!is.list(item) || is.null(item$lo_ppm) || is.null(item$hi_ppm)) {
        cli::cli_abort(
          "Each excluded interval must be a list with {.field lo_ppm} and {.field hi_ppm}."
        )
      }
      lo <- as.numeric(item$lo_ppm)
      hi <- as.numeric(item$hi_ppm)
      if (!is.finite(lo) || !is.finite(hi)) {
        cli::cli_abort("Excluded interval bounds must be finite numbers.")
      }
      if (lo > hi) {
        tmp <- lo
        lo <- hi
        hi <- tmp
      }
      out[[i]] <- list(
        lo_ppm = lo,
        hi_ppm = hi,
        label = as.character(item$label %||% "excluded_solvent")
      )
    }
    return(out)
  }
  cli::cli_abort("Excluded intervals must be a list or data frame.")
}

.nmr_export_downsample_curve <- function(ppm, intensity, max_points) {
  n <- length(ppm)
  if (n <= max_points) {
    return(list(
      ppm = as.numeric(ppm),
      intensity = as.numeric(intensity),
      downsampled = FALSE,
      original_points = as.integer(n)
    ))
  }
  # Peak-preserving min-max bucket envelope decimation:
  # Always retain both endpoints (1 and n) and the local min and max of every
  # interior bucket so narrow resonances (even single-point impulses) are never
  # dropped while preserving strict ppm monotonicity and <= max_points length.
  if (max_points <= 3L) {
    interior <- seq.int(2L, n - 1L)
    peak_idx <- interior[which.max(abs(intensity[interior]))]
    idx <- sort(unique(c(1L, peak_idx, n)))
  } else {
    n_buckets <- as.integer(floor((max_points - 2L) / 2L))
    interior <- seq.int(2L, n - 1L)
    bucket_id <- as.integer(
      floor((seq_along(interior) - 1L) * n_buckets / length(interior))
    ) +
      1L
    kept <- integer(2L * n_buckets + 2L)
    pos <- 1L
    kept[pos] <- 1L
    pos <- pos + 1L
    starts <- match(seq_len(n_buckets), bucket_id)
    ends <- c(starts[-1L] - 1L, length(interior))
    for (b in seq_len(n_buckets)) {
      if (is.na(starts[b])) {
        next
      }
      seg <- interior[starts[b]:ends[b]]
      vals <- intensity[seg]
      i_min <- seg[which.min(vals)]
      i_max <- seg[which.max(vals)]
      if (i_min < i_max) {
        kept[pos] <- i_min
        kept[pos + 1L] <- i_max
        pos <- pos + 2L
      } else if (i_max < i_min) {
        kept[pos] <- i_max
        kept[pos + 1L] <- i_min
        pos <- pos + 2L
      } else {
        kept[pos] <- i_max
        pos <- pos + 1L
      }
    }
    kept[pos] <- n
    idx <- unique(kept[seq_len(pos)])
  }
  target_min <- min(max_points, 5L)
  if (length(idx) < target_min) {
    remaining <- setdiff(seq_len(n), idx)
    need <- target_min - length(idx)
    fill_pos <- unique(as.integer(round(seq(
      1,
      length(remaining),
      length.out = need
    ))))
    if (length(fill_pos) < need) {
      fill_pos <- seq_len(need)
    }
    idx <- sort(unique(c(idx, remaining[fill_pos])))
  }
  list(
    ppm = as.numeric(ppm[idx]),
    intensity = as.numeric(intensity[idx]),
    downsampled = TRUE,
    original_points = as.integer(n)
  )
}

.nmr_export_extract_parser_decl <- function(obj) {
  if (is.null(obj)) {
    return(NULL)
  }
  decl <- if (inherits(obj, "measure_record")) {
    measure_parser(obj)
  } else {
    NULL
  }
  if (is.null(decl)) {
    decl <- attr(obj, "measure_parser", exact = TRUE) %||%
      attr(obj, "measure_parser_declaration", exact = TRUE)
  }
  if (is.null(decl) && is.list(obj) && !is.null(obj$parser_declaration)) {
    decl <- obj$parser_declaration
  }
  if (is.null(decl)) {
    return(NULL)
  }
  if (is.list(decl)) {
    return(unclass(decl))
  }
  list(raw = as.character(decl))
}

.nmr_export_extract_source_sha <- function(obj) {
  if (is.null(obj) || !is.list(obj)) {
    return(NULL)
  }
  candidates <- list(
    obj$sources,
    if (is.list(obj$record)) obj$record$sources else NULL
  )
  for (tbl in candidates) {
    if (!is.data.frame(tbl) || nrow(tbl) == 0L) {
      next
    }
    col <- if ("source_sha256" %in% names(tbl)) {
      tbl$source_sha256
    } else if ("sha256" %in% names(tbl)) {
      tbl$sha256
    } else {
      NULL
    }
    if (!is.null(col)) {
      vals <- as.character(col)
      vals <- vals[!is.na(vals) & nzchar(trimws(vals))]
      if (length(vals) > 0L) {
        return(trimws(vals[1L]))
      }
    }
  }
  NULL
}

.nmr_export_check_frequency <- function(val, arg) {
  if (
    !is.numeric(val) ||
      length(val) != 1L ||
      !is.finite(val) ||
      val <= 1 ||
      val > 2000
  ) {
    cli::cli_abort(
      "{.arg {arg}} must be a finite numeric spectrometer frequency in MHz between 1 and 2000."
    )
  }
  as.numeric(val)
}

.nmr_export_build_1d_entry <- function(
  obj,
  nucleus,
  specimen_id,
  solvent_override = NULL,
  frequency_override = NULL,
  title = NULL,
  excluded_intervals = list(),
  downsample_max_points = 32768L
) {
  freq_arg <- if (identical(nucleus, "13C")) {
    "frequency_13c_mhz"
  } else {
    "frequency_1h_mhz"
  }

  if (inherits(obj, "measure_nmr_fid_result")) {
    spec_tbl <- obj$spectrum
    acqus <- obj$acqus
    rec <- obj$record
    nuc <- as.character(acqus$nucleus %||% nucleus)
    solv <- as.character(solvent_override %||% acqus$solvent %||% "CDCl3")
    raw_freq <- frequency_override %||% acqus$sfo1_mhz
    if (is.null(raw_freq)) {
      cli::cli_abort(
        "Spectrometer frequency missing from {.cls measure_nmr_fid_result}; supply {.arg {freq_arg}}."
      )
    }
    freq <- .nmr_export_check_frequency(raw_freq, freq_arg)
    src_sha <- .nmr_export_extract_source_sha(rec) %||%
      digest::digest(
        list(ppm = spec_tbl$location, intensity = spec_tbl$value),
        algo = "sha256"
      )
    pdecl <- .nmr_export_extract_parser_decl(rec)
    proc_settings <- c(
      obj$decisions,
      list(
        decision_sha256 = obj$decision_sha256,
        source_package = "measure"
      )
    )
    entry_title <- title %||%
      sprintf("%s 1D %s (processed raw FID)", specimen_id, nuc)
  } else if (inherits(obj, "measure_tbl") || is.data.frame(obj)) {
    if (!all(c("location", "value") %in% names(obj))) {
      cli::cli_abort(
        "1D spectrum data must be a {.cls measure_nmr_fid_result} or contain {.field location} and {.field value}."
      )
    }
    if (is.null(frequency_override)) {
      cli::cli_abort(
        "{.arg {freq_arg}} must be supplied when exporting a bare 1D {nucleus} spectrum without acquisition metadata."
      )
    }
    spec_tbl <- obj
    nuc <- nucleus
    solv <- as.character(solvent_override %||% "CDCl3")
    freq <- .nmr_export_check_frequency(frequency_override, freq_arg)
    src_sha <- digest::digest(
      list(ppm = spec_tbl$location, intensity = spec_tbl$value),
      algo = "sha256"
    )
    pdecl <- .nmr_export_extract_parser_decl(obj)
    proc_settings <- list(source_package = "measure")
    entry_title <- title %||% sprintf("%s 1D %s", specimen_id, nuc)
  } else {
    cli::cli_abort(
      "Expected a {.cls measure_nmr_fid_result} or {.cls measure_tbl} for 1D {nucleus} evidence."
    )
  }

  ppm_raw <- as.numeric(spec_tbl$location)
  int_raw <- as.numeric(spec_tbl$value)
  keep <- is.finite(ppm_raw) & is.finite(int_raw)
  ppm_raw <- ppm_raw[keep]
  int_raw <- int_raw[keep]
  if (length(ppm_raw) < 5L) {
    cli::cli_abort(
      "1D {nucleus} spectrum must contain at least 5 finite points."
    )
  }

  ds <- .nmr_export_downsample_curve(ppm_raw, int_raw, downsample_max_points)
  if (isTRUE(ds$downsampled)) {
    proc_settings$downsampled_from_points <- ds$original_points
    proc_settings$exported_points <- length(ds$ppm)
  }

  list(
    title = entry_title,
    specimen_id = specimen_id,
    nucleus = nuc,
    solvent = solv,
    frequency_mhz = freq,
    ppm = ds$ppm,
    intensity = ds$intensity,
    excluded_intervals = .nmr_export_normalize_intervals(excluded_intervals),
    processing_settings = proc_settings,
    source_sha256 = src_sha,
    parser_declaration = pdecl
  )
}

.nmr_export_build_2d_entry <- function(
  plane,
  specimen_id,
  solvent_override = NULL,
  aliquot_id = NULL,
  material_label = NULL,
  threshold_fraction = 0.05,
  peaks = NULL
) {
  if (!inherits(plane, "measure_nmr_2d")) {
    cli::cli_abort(
      "Each 2D entry in {.arg planes_2d} must be a {.cls measure_nmr_2d} object."
    )
  }
  spec <- plane$spec
  pks <- peaks %||%
    measure_nmr_2d_peaks(plane, threshold_fraction = threshold_fraction)

  cross_peaks <- vector("list", nrow(pks))
  for (i in seq_len(nrow(pks))) {
    cross_peaks[[i]] <- list(
      f2_ppm = as.numeric(pks$f2_ppm[i]),
      f1_ppm = as.numeric(pks$f1_ppm[i]),
      intensity = as.numeric(pks$intensity[i]),
      sign = if (is.na(pks$sign[i])) NULL else as.integer(pks$sign[i]),
      flag_t1_noise = isTRUE(pks$flag_t1_noise[i]),
      flag_edge_aliased = isTRUE(pks$flag_edge_aliased[i]),
      flag_competing_assignment = isTRUE(pks$flag_competing_assignment[i])
    )
  }

  acq <- plane$acquisition
  src_sha <- .nmr_export_extract_source_sha(acq) %||%
    digest::digest(cross_peaks, algo = "sha256")
  pdecl <- .nmr_export_extract_parser_decl(acq) %||%
    if (is.list(acq)) .nmr_export_extract_parser_decl(acq$record) else NULL

  list(
    title = sprintf(
      "%s 2D %s (%s/%s)",
      specimen_id,
      spec$experiment,
      spec$f2_nucleus,
      spec$f1_nucleus
    ),
    specimen_id = specimen_id,
    aliquot_id = aliquot_id,
    material_label = material_label,
    experiment = as.character(spec$experiment),
    f2_nucleus = as.character(spec$f2_nucleus),
    f1_nucleus = as.character(spec$f1_nucleus),
    sign_convention = as.character(spec$sign_convention),
    solvent = as.character(solvent_override %||% spec$solvent %||% "CDCl3"),
    f2_freq_mhz = as.numeric(spec$f2_freq_mhz),
    f1_freq_mhz = as.numeric(spec$f1_freq_mhz),
    status = "acquired",
    cross_peaks = cross_peaks,
    source_sha256 = src_sha,
    parser_declaration = pdecl
  )
}

#' Export a digest-pinned NMR evidence bundle for `measure-service`
#'
#' Serializes measured 1D NMR spectra (from [measure_process_nmr_fid()] or
#' `measure_tbl`) and/or measured 2D NMR planes (from [measure_read_bruker_2d()])
#' into a versioned `measure-nmr-evidence/1` JSON handoff bundle whose payloads
#' map directly to `measure-service` MCP registration requests
#' (`measurement_nmr_register_1d_spectrum` and
#' `measurement_nmr_register_2d_plane`), preserving `specimen_id`, `solvent`,
#' `source_sha256`, `decision_sha256`, `parser_declaration`, and 2D sign
#' conventions without manual transcription.
#'
#' @param specimen_id Non-empty character scalar identifying the physical
#'   specimen (enforced across every linked 1D and 2D artifact).
#' @param spectrum_1h Optional [measure_process_nmr_fid()] result or
#'   `measure_tbl` for 1D 1H NMR.
#' @param spectrum_13c Optional [measure_process_nmr_fid()] result or
#'   `measure_tbl` for 1D 13C NMR.
#' @param planes_2d Optional `measure_nmr_2d` object (from
#'   [measure_read_bruker_2d()]) or list of `measure_nmr_2d` objects.
#' @param solvent Optional solvent override (e.g., `"CDCl3"`, `"DMSO-d6"`).
#'   Defaults to the solvent parsed from the Bruker `acqus` / 2D metadata.
#' @param frequency_1h_mhz,frequency_13c_mhz Optional spectrometer frequencies in
#'   MHz for `spectrum_1h` and `spectrum_13c`. Defaults to `acqus$sfo1_mhz` for
#'   [measure_process_nmr_fid()] results; required when supplying a bare
#'   `measure_tbl` or data frame without acquisition metadata.
#' @param aliquot_id Optional aliquot identifier recorded on 2D planes.
#' @param material_label Optional descriptive label (never substitutes for
#'   `specimen_id` pairing).
#' @param excluded_1h_intervals,excluded_13c_intervals Optional list or data
#'   frame of excluded solvent intervals (`lo_ppm`, `hi_ppm`, `label`).
#' @param peaks_2d_threshold Relative peak-picking threshold in the open
#'   interval `(0, 1)` passed to [measure_nmr_2d_peaks()] when exporting 2D
#'   planes. Defaults to `0.05`.
#' @param downsample_max_points Maximum points per exported 1D spectrum
#'   (defaults to `32768L`, matching `measure-service` bounded MCP limits).
#' @param path Optional file path to write the JSON bundle.
#'
#' @return A list of class `measure_nmr_evidence_bundle` containing `schema`,
#'   `specimen_id`, `spectra_1d`, `planes_2d`, and `bundle_sha256`. When `path`
#'   is supplied, the bundle is also written to disk as JSON.
#' @export
measure_export_nmr_evidence <- function(
  specimen_id,
  spectrum_1h = NULL,
  spectrum_13c = NULL,
  planes_2d = NULL,
  solvent = NULL,
  frequency_1h_mhz = NULL,
  frequency_13c_mhz = NULL,
  aliquot_id = NULL,
  material_label = NULL,
  excluded_1h_intervals = NULL,
  excluded_13c_intervals = NULL,
  peaks_2d_threshold = 0.05,
  downsample_max_points = 32768L,
  path = NULL
) {
  specimen_id <- .nmr_export_check_scalar_string(specimen_id, "specimen_id")
  solvent <- .nmr_export_check_scalar_string(
    solvent,
    "solvent",
    allow_null = TRUE
  )
  aliquot_id <- .nmr_export_check_scalar_string(
    aliquot_id,
    "aliquot_id",
    allow_null = TRUE
  )
  material_label <- .nmr_export_check_scalar_string(
    material_label,
    "material_label",
    allow_null = TRUE
  )

  if (is.null(spectrum_1h) && is.null(spectrum_13c) && is.null(planes_2d)) {
    cli::cli_abort(
      "At least one of {.arg spectrum_1h}, {.arg spectrum_13c}, or {.arg planes_2d} must be supplied."
    )
  }

  if (
    !is.numeric(downsample_max_points) ||
      length(downsample_max_points) != 1L ||
      !is.finite(downsample_max_points) ||
      downsample_max_points != as.integer(downsample_max_points) ||
      downsample_max_points < 5 ||
      downsample_max_points > 32768
  ) {
    cli::cli_abort(
      "{.arg downsample_max_points} must be an integer between 5 and 32768."
    )
  }
  max_pts <- as.integer(downsample_max_points)

  if (
    !is.numeric(peaks_2d_threshold) ||
      length(peaks_2d_threshold) != 1L ||
      !is.finite(peaks_2d_threshold) ||
      peaks_2d_threshold <= 0 ||
      peaks_2d_threshold >= 1
  ) {
    cli::cli_abort(
      "{.arg peaks_2d_threshold} must be a finite numeric scalar in (0, 1)."
    )
  }

  spectra_1d <- stats::setNames(list(), character())
  if (!is.null(spectrum_1h)) {
    spectra_1d[["1H"]] <- .nmr_export_build_1d_entry(
      spectrum_1h,
      nucleus = "1H",
      specimen_id = specimen_id,
      solvent_override = solvent,
      frequency_override = frequency_1h_mhz,
      excluded_intervals = excluded_1h_intervals,
      downsample_max_points = max_pts
    )
  }
  if (!is.null(spectrum_13c)) {
    spectra_1d[["13C"]] <- .nmr_export_build_1d_entry(
      spectrum_13c,
      nucleus = "13C",
      specimen_id = specimen_id,
      solvent_override = solvent,
      frequency_override = frequency_13c_mhz,
      excluded_intervals = excluded_13c_intervals,
      downsample_max_points = max_pts
    )
  }

  planes_list <- list()
  if (!is.null(planes_2d)) {
    if (inherits(planes_2d, "measure_nmr_2d")) {
      planes_in <- list(planes_2d)
    } else if (is.list(planes_2d)) {
      planes_in <- planes_2d
    } else {
      cli::cli_abort(
        "{.arg planes_2d} must be a {.cls measure_nmr_2d} object or a list of them."
      )
    }
    planes_list <- unname(lapply(unname(planes_in), function(pl) {
      .nmr_export_build_2d_entry(
        pl,
        specimen_id = specimen_id,
        solvent_override = solvent,
        aliquot_id = aliquot_id,
        material_label = material_label,
        threshold_fraction = peaks_2d_threshold
      )
    }))
  }

  payload <- list(
    schema = "measure-nmr-evidence/1",
    observed_measurement = TRUE,
    specimen_id = specimen_id,
    material_label = material_label,
    spectra_1d = spectra_1d,
    planes_2d = planes_list
  )
  canonical_json <- jsonlite::toJSON(
    payload,
    auto_unbox = TRUE,
    null = "null",
    digits = 8
  )
  bundle_sha256 <- digest::digest(
    as.character(canonical_json),
    algo = "sha256",
    serialize = FALSE
  )
  payload$bundle_sha256 <- bundle_sha256

  if (!is.null(path)) {
    path <- .nmr_export_check_scalar_string(path, "path")
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    jsonlite::write_json(
      payload,
      path = path,
      auto_unbox = TRUE,
      null = "null",
      digits = 8,
      pretty = TRUE
    )
  }

  structure(payload, class = "measure_nmr_evidence_bundle")
}

#' @rdname measure_export_nmr_evidence
#' @param x A `measure_nmr_evidence_bundle` object.
#' @param ... Unused.
#' @export
print.measure_nmr_evidence_bundle <- function(x, ...) {
  cat("<measure_nmr_evidence_bundle>\n")
  cat(
    sprintf(
      "  Schema: %s | Specimen: %s\n",
      x$schema,
      x$specimen_id
    )
  )
  cat(
    sprintf(
      "  1D spectra: %d (%s) | 2D planes: %d\n",
      length(x$spectra_1d),
      if (length(x$spectra_1d) > 0L) {
        paste(names(x$spectra_1d), collapse = ", ")
      } else {
        "none"
      },
      length(x$planes_2d)
    )
  )
  cat("  Bundle SHA-256: ", x$bundle_sha256, "\n", sep = "")
  invisible(x)
}
