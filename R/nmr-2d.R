# ==============================================================================
# Routine 2D NMR Correlation Planes (COSY, HSQC, HMBC, NOESY) (#285)
#
# Builds on measure_nd_tbl (#154), measure_acquisition (#162), and
# measure_parser_declaration (#232) to represent, slice, project, pick
# cross-peaks on, and verify routine 2D solution-state NMR correlation planes.
# ==============================================================================

.nmr_2d_experiments <- c("COSY", "HSQC", "HMBC", "NOESY")

.nmr_2d_sign_conventions <- c(
  "unsigned",
  "phase_sensitive",
  "edited_ch_pos_ch2_neg",
  "edited_ch_neg_ch2_pos"
)

.bruker_parse_jcamp_params <- function(
  path,
  max_bytes = 4 * 1024^2,
  call = rlang::caller_env()
) {
  if (!rlang::is_string(path) || !file.exists(path)) {
    cli::cli_abort(
      "Bruker parameter file {.path {path}} does not exist.",
      call = call
    )
  }
  bytes <- .record_read_raw(path, max_bytes)
  if (any(bytes == as.raw(0L))) {
    cli::cli_abort(
      "Bruker parameter file {.path {path}} contains a NUL byte.",
      call = call
    )
  }
  lines <- strsplit(rawToChar(bytes), "\r\n|\r|\n", perl = TRUE)[[1L]]
  keys <- character()
  vals <- character()
  i <- 1L
  n_lines <- length(lines)
  while (i <= n_lines) {
    ln <- lines[i]
    if (startsWith(ln, "##")) {
      body <- substring(ln, 3L)
      eq <- regexpr("=", body, fixed = TRUE)
      if (eq >= 2L) {
        key <- trimws(substr(body, 1L, eq - 1L))
        val <- trimws(substring(body, eq + 1L))
        j <- i + 1L
        cont <- character()
        while (
          j <= n_lines &&
            !startsWith(lines[j], "##") &&
            !startsWith(lines[j], "$$")
        ) {
          cont <- c(cont, trimws(lines[j]))
          j <- j + 1L
        }
        if (length(cont) > 0L) {
          val <- paste(c(val, cont), collapse = " ")
        }
        keys <- c(keys, key)
        vals <- c(vals, val)
        i <- j
        next
      }
    }
    i <- i + 1L
  }
  keep <- !duplicated(keys)
  list(
    params = as.list(stats::setNames(vals[keep], keys[keep])),
    sha256 = digest::digest(bytes, algo = "sha256", serialize = FALSE)
  )
}

.bruker_untile_2d <- function(raw_vals, si_f1, si_f2, xdim_f1, xdim_f2) {
  if (
    xdim_f1 <= 0L ||
      xdim_f2 <= 0L ||
      (si_f1 %% xdim_f1) != 0L ||
      (si_f2 %% xdim_f2) != 0L
  ) {
    cli::cli_abort(
      "Bruker 2D submatrix dimensions (XDIM {xdim_f1} x {xdim_f2}) do not divide SI ({si_f1} x {si_f2})."
    )
  }
  n_tiles_f1 <- as.integer(si_f1 %/% xdim_f1)
  n_tiles_f2 <- as.integer(si_f2 %/% xdim_f2)
  # Row-major storage inside each (xdim_f1 x xdim_f2) tile, tiles ordered in F1 outer / F2 inner
  if (n_tiles_f1 == 1L && n_tiles_f2 == 1L) {
    return(matrix(raw_vals, nrow = si_f1, ncol = si_f2, byrow = TRUE))
  }
  mat <- matrix(0, nrow = si_f1, ncol = si_f2)
  tile_len <- as.integer(xdim_f1 * xdim_f2)
  offset <- 0L
  for (t1 in seq_len(n_tiles_f1)) {
    r_idx <- ((t1 - 1L) * xdim_f1 + 1L):(t1 * xdim_f1)
    for (t2 in seq_len(n_tiles_f2)) {
      c_idx <- ((t2 - 1L) * xdim_f2 + 1L):(t2 * xdim_f2)
      chunk <- raw_vals[(offset + 1L):(offset + tile_len)]
      mat[r_idx, c_idx] <- matrix(
        chunk,
        nrow = xdim_f1,
        ncol = xdim_f2,
        byrow = TRUE
      )
      offset <- offset + tile_len
    }
  }
  mat
}

#' Declare conventions for a routine 2D NMR correlation plane
#'
#' Creates a validated `measure_nmr_2d_spec` object capturing the experiment
#' kind (`COSY`, `HSQC`, `HMBC`, or `NOESY`), direct (`F2`) and indirect (`F1`)
#' observe nuclei, spectrometer frequencies (MHz), solvent, axis directions,
#' sign/phase convention (for example `edited_ch_pos_ch2_neg` or
#' `edited_ch_neg_ch2_pos` in multiplicity-edited HSQC), and per-axis
#' processing metadata.
#'
#' In `measure`, 2D NMR planes stored in [new_measure_nd_tbl()] always place
#' the direct dimension (`F2`) in `location_1` (`dim_names[1] = paste0("F2_", f2_nucleus)`)
#' and the indirect dimension (`F1`) in `location_2` (`dim_names[2] = paste0("F1_", f1_nucleus)`),
#' both in `"ppm"`.
#'
#' @param experiment Routine 2D NMR experiment kind: `"COSY"`, `"HSQC"`,
#'   `"HMBC"`, or `"NOESY"`.
#' @param f2_nucleus,f1_nucleus Nonblank observe nucleus labels for the direct
#'   (`F2`) and indirect (`F1`) dimensions (for example `"1H"` and `"13C"`).
#' @param f2_freq_mhz,f1_freq_mhz Positive spectrometer base/observe
#'   frequencies in MHz for `F2` and `F1`.
#' @param solvent Optional solvent declaration (e.g., `"CDCl3"`).
#' @param sign_convention Explicit intensity sign convention:
#'   - `"unsigned"`: magnitude-mode plane (e.g., magnitude COSY or HMBC)
#'   - `"phase_sensitive"`: signed phase-sensitive plane (e.g., NOESY / ROESY)
#'   - `"edited_ch_pos_ch2_neg"`: multiplicity-edited HSQC with `CH`/`CH3`
#'     positive (`+1`) and `CH2` negative (`-1`)
#'   - `"edited_ch_neg_ch2_pos"`: multiplicity-edited HSQC with `CH`/`CH3`
#'     negative (`-1`) and `CH2` positive (`+1`)
#' @param f2_axis_direction,f1_axis_direction Declared coordinate ordering:
#'   `"descending"` (standard IUPAC high-to-low ppm, default) or `"ascending"`.
#' @param pulse_program Optional vendor pulse sequence name (e.g.,
#'   `"hsqcedetgpsisp2.3"`).
#' @param f2_processing,f1_processing Optional named lists of per-axis
#'   processing parameters (`si`, `offset_ppm`, `sw_ppm`, `sf_mhz`, `lb_hz`,
#'   `wdw`, `nc_proc`).
#'
#' @return A validated S3 list of class `measure_nmr_2d_spec`.
#'
#' @examples
#' spec <- measure_nmr_2d_spec(
#'   experiment = "HSQC",
#'   f2_nucleus = "1H",
#'   f1_nucleus = "13C",
#'   f2_freq_mhz = 600.13,
#'   f1_freq_mhz = 150.903,
#'   solvent = "CDCl3",
#'   sign_convention = "edited_ch_neg_ch2_pos"
#' )
#' spec
#'
#' @seealso [measure_read_bruker_2d()], [measure_nmr_2d_slice()],
#'   [measure_nmr_2d_peaks()]
#' @export
measure_nmr_2d_spec <- function(
  experiment = c("COSY", "HSQC", "HMBC", "NOESY"),
  f2_nucleus,
  f1_nucleus,
  f2_freq_mhz,
  f1_freq_mhz,
  solvent = NA_character_,
  sign_convention = c(
    "unsigned",
    "phase_sensitive",
    "edited_ch_pos_ch2_neg",
    "edited_ch_neg_ch2_pos"
  ),
  f2_axis_direction = c("descending", "ascending"),
  f1_axis_direction = c("descending", "ascending"),
  pulse_program = NA_character_,
  f2_processing = list(),
  f1_processing = list()
) {
  call <- rlang::current_env()
  experiment <- rlang::arg_match(
    experiment,
    values = .nmr_2d_experiments,
    error_call = call
  )
  sign_convention <- rlang::arg_match(
    sign_convention,
    values = .nmr_2d_sign_conventions,
    error_call = call
  )
  f2_axis_direction <- rlang::arg_match(f2_axis_direction, error_call = call)
  f1_axis_direction <- rlang::arg_match(f1_axis_direction, error_call = call)

  if (!rlang::is_string(f2_nucleus) || !nzchar(trimws(f2_nucleus))) {
    cli::cli_abort(
      "{.arg f2_nucleus} must be a single nonblank string.",
      call = call
    )
  }
  if (!rlang::is_string(f1_nucleus) || !nzchar(trimws(f1_nucleus))) {
    cli::cli_abort(
      "{.arg f1_nucleus} must be a single nonblank string.",
      call = call
    )
  }
  if (
    !is.numeric(f2_freq_mhz) ||
      length(f2_freq_mhz) != 1L ||
      !is.finite(f2_freq_mhz) ||
      f2_freq_mhz <= 0
  ) {
    cli::cli_abort(
      "{.arg f2_freq_mhz} must be a single positive finite number.",
      call = call
    )
  }
  if (
    !is.numeric(f1_freq_mhz) ||
      length(f1_freq_mhz) != 1L ||
      !is.finite(f1_freq_mhz) ||
      f1_freq_mhz <= 0
  ) {
    cli::cli_abort(
      "{.arg f1_freq_mhz} must be a single positive finite number.",
      call = call
    )
  }

  structure(
    list(
      experiment = experiment,
      f2_nucleus = trimws(f2_nucleus),
      f1_nucleus = trimws(f1_nucleus),
      f2_dim_name = paste0("F2_", trimws(f2_nucleus)),
      f1_dim_name = paste0("F1_", trimws(f1_nucleus)),
      f2_unit = "ppm",
      f1_unit = "ppm",
      f2_freq_mhz = as.numeric(f2_freq_mhz),
      f1_freq_mhz = as.numeric(f1_freq_mhz),
      f2_axis_direction = f2_axis_direction,
      f1_axis_direction = f1_axis_direction,
      solvent = if (is.null(solvent)) {
        NA_character_
      } else {
        as.character(solvent)[1L]
      },
      sign_convention = sign_convention,
      pulse_program = if (is.null(pulse_program)) {
        NA_character_
      } else {
        as.character(pulse_program)[1L]
      },
      f2_processing = f2_processing %||% list(),
      f1_processing = f1_processing %||% list()
    ),
    class = "measure_nmr_2d_spec"
  )
}

#' @rdname measure_nmr_2d_spec
#' @param x A `measure_nmr_2d_spec` object.
#' @param ... Unused.
#' @export
print.measure_nmr_2d_spec <- function(x, ...) {
  cat("<measure_nmr_2d_spec>\n")
  cat(
    sprintf(
      "  Experiment: %s (%s) | Solvent: %s\n",
      x$experiment,
      x$sign_convention,
      x$solvent %||% "NA"
    )
  )
  cat(
    sprintf(
      "  F2 (direct):   %s (%.3f MHz, %s %s)\n",
      x$f2_dim_name,
      x$f2_freq_mhz,
      x$f2_axis_direction,
      x$f2_unit
    )
  )
  cat(
    sprintf(
      "  F1 (indirect): %s (%.3f MHz, %s %s)\n",
      x$f1_dim_name,
      x$f1_freq_mhz,
      x$f1_axis_direction,
      x$f1_unit
    )
  )
  invisible(x)
}

.nmr_2d_resolve_bruker_files <- function(path, call = rlang::caller_env()) {
  if (!rlang::is_string(path) || !dir.exists(path)) {
    cli::cli_abort(
      "{.arg path} must be an existing Bruker 2D directory.",
      call = call
    )
  }
  # Support either flat fixture directory (acqus, acqu2s, procs, proc2s, 2rr[.gz])
  # or standard Bruker tree (<dir>/acqus, <dir>/pdata/1/procs, <dir>/pdata/1/2rr)
  pdata_dir <- if (file.exists(file.path(path, "procs"))) {
    path
  } else if (file.exists(file.path(path, "pdata", "1", "procs"))) {
    file.path(path, "pdata", "1")
  } else {
    cli::cli_abort(
      "Could not find {.file procs} in {.path {path}} or {.path {file.path(path, 'pdata', '1')}}.",
      call = call
    )
  }

  f_acqus <- file.path(path, "acqus")
  f_acqu2s <- file.path(path, "acqu2s")
  f_procs <- file.path(pdata_dir, "procs")
  f_proc2s <- file.path(pdata_dir, "proc2s")
  f_2rr <- file.path(pdata_dir, "2rr")
  f_2rr_gz <- file.path(pdata_dir, "2rr.gz")

  if (!file.exists(f_2rr) && file.exists(f_2rr_gz)) {
    f_2rr <- f_2rr_gz
    is_gz <- TRUE
  } else if (file.exists(f_2rr)) {
    is_gz <- FALSE
  } else {
    cli::cli_abort(
      "Could not find processed Bruker 2D binary {.file 2rr} (or {.file 2rr.gz}) in {.path {pdata_dir}}.",
      call = call
    )
  }

  for (req in c(f_acqus, f_acqu2s, f_procs, f_proc2s)) {
    if (!file.exists(req)) {
      cli::cli_abort(
        "Missing required Bruker 2D parameter file {.path {req}}.",
        call = call
      )
    }
  }
  list(
    acqus = f_acqus,
    acqu2s = f_acqu2s,
    procs = f_procs,
    proc2s = f_proc2s,
    data_file = f_2rr,
    is_gz = is_gz
  )
}

#' Read a processed Bruker 2D NMR plane into `measure_acquisition` and `measure_nd_tbl`
#'
#' Imports a Bruker processed 2D real spectrum (`acqus`, `acqu2s`, `procs`,
#' `proc2s`, and `2rr` or `2rr.gz`), un-tiles `XDIM` submatrices, scales by
#' `2^NC_proc`, builds canonical descending `F2` (direct) and `F1` (indirect)
#' chemical-shift axes in ppm, attaches a validated [measure_parser_declaration()]
#' (`#232`), and wraps the 2D `measure_nd_tbl` plane and linked 1D skyline
#' projections inside a validated [measure_acquisition()] (`#162`).
#'
#' @param path Path to a Bruker 2D experiment directory (either flat containing
#'   `acqus`, `acqu2s`, `procs`, `proc2s`, and `2rr`/`2rr.gz`, or standard
#'   Bruker `<exp>/pdata/1/` layout).
#' @param sample_id,injection_id,source_id Single nonblank character IDs for the
#'   sample, injection, and source base ID.
#' @param experiment Routine 2D NMR experiment kind: `"HSQC"`, `"COSY"`,
#'   `"HMBC"`, or `"NOESY"`.
#' @param sign_convention Explicit sign convention (see [measure_nmr_2d_spec()]).
#'   When `"auto"`, assigns `"phase_sensitive"` if the plane contains negative
#'   intensities and `"unsigned"` otherwise; multiplicity-edited HSQC sign
#'   polarity (`"edited_ch_pos_ch2_neg"` or `"edited_ch_neg_ch2_pos"`) is never
#'   inferred from peak amplitude and must be declared explicitly.
#' @param channel_id Base channel identifier for the 2D stream. Defaults to
#'   `tolower(experiment)`.
#' @param max_bytes Maximum binary file size in bytes. Defaults to 64 MiB.
#'
#' @return An S3 list of class `measure_nmr_2d` containing:
#'   - `acquisition`: validated [measure_acquisition()] carrying the 2D
#'     [new_measure_nd_tbl()] array (`location_1 = F2`, `location_2 = F1`),
#'     linked 1D skyline projection curves in `acquisition$record$curves`,
#'     SHA-256 source digests, and attached [measure_parser_declaration()].
#'   - `spec`: validated [measure_nmr_2d_spec()].
#'   - `f2_ppm`, `f1_ppm`: numeric chemical-shift vectors in ppm (descending).
#'   - `matrix`: numeric `length(f1_ppm) x length(f2_ppm)` intensity matrix.
#'   - `projections`: named list with `f2` and `f1` [new_measure_tbl()] skyline
#'     projections.
#'   - `digests`: named character vector of SHA-256 digests (including
#'     uncompressed `2rr_uncompressed` when read from `.gz`).
#'
#' @examples
#' hsqc_dir <- system.file("extdata", "ibuprofen-bruker-hsqc", package = "measure")
#' pl <- measure_read_bruker_2d(
#'   hsqc_dir,
#'   sample_id = "ibuprofen-cdcl3",
#'   injection_id = "exp-04",
#'   source_id = "bruker-ibuprofen-hsqc",
#'   experiment = "HSQC",
#'   sign_convention = "edited_ch_neg_ch2_pos"
#' )
#' pl
#'
#' @seealso [measure_nmr_2d_spec()], [measure_nmr_2d_slice()],
#'   [measure_nmr_2d_projections()], [measure_nmr_2d_peaks()]
#' @export
measure_read_bruker_2d <- function(
  path,
  sample_id,
  injection_id,
  source_id,
  experiment = c("HSQC", "COSY", "HMBC", "NOESY"),
  sign_convention = c(
    "auto",
    "unsigned",
    "phase_sensitive",
    "edited_ch_pos_ch2_neg",
    "edited_ch_neg_ch2_pos"
  ),
  channel_id = NULL,
  max_bytes = 64 * 1024^2
) {
  call <- rlang::current_env()
  experiment <- rlang::arg_match(
    experiment,
    values = .nmr_2d_experiments,
    error_call = call
  )
  sign_convention <- rlang::arg_match(sign_convention, error_call = call)
  if (is.null(channel_id)) {
    channel_id <- paste0("nmr-2d-", tolower(experiment))
  }
  for (nm in c("sample_id", "injection_id", "source_id", "channel_id")) {
    val <- get(nm)
    if (!rlang::is_string(val) || !nzchar(trimws(val))) {
      cli::cli_abort(
        "{.arg {nm}} must be a single nonblank string.",
        call = call
      )
    }
  }

  files <- .nmr_2d_resolve_bruker_files(path, call = call)
  p_acqus <- .bruker_parse_jcamp_params(files$acqus, call = call)
  p_acqu2s <- .bruker_parse_jcamp_params(files$acqu2s, call = call)
  p_procs <- .bruker_parse_jcamp_params(files$procs, call = call)
  p_proc2s <- .bruker_parse_jcamp_params(files$proc2s, call = call)

  f2_si <- .bruker_parse_scalar_int(p_procs$params, "$SI")
  f1_si <- .bruker_parse_scalar_int(p_proc2s$params, "$SI")
  f2_xdim <- .bruker_parse_scalar_int(p_procs$params, "$XDIM")
  f1_xdim <- .bruker_parse_scalar_int(p_proc2s$params, "$XDIM")
  if (is.na(f2_xdim)) {
    f2_xdim <- f2_si
  }
  if (is.na(f1_xdim)) {
    f1_xdim <- f1_si
  }

  f2_offset <- .bruker_parse_scalar_num(p_procs$params, "$OFFSET")
  f1_offset <- .bruker_parse_scalar_num(p_proc2s$params, "$OFFSET")
  f2_sw_p <- .bruker_parse_scalar_num(p_procs$params, "$SW_p")
  f1_sw_p <- .bruker_parse_scalar_num(p_proc2s$params, "$SW_p")
  f2_sf <- .bruker_parse_scalar_num(p_procs$params, "$SF")
  f1_sf <- .bruker_parse_scalar_num(p_proc2s$params, "$SF")
  bytordp <- .bruker_parse_scalar_int(p_procs$params, "$BYTORDP")
  dtypp <- .bruker_parse_scalar_int(p_procs$params, "$DTYPP")
  if (is.na(dtypp)) {
    dtypp <- 0L
  }
  nc_proc <- .bruker_parse_scalar_int(p_procs$params, "$NC_proc")
  if (is.na(nc_proc)) {
    nc_proc <- 0L
  }

  req_vals <- c(
    SI_F2 = f2_si,
    SI_F1 = f1_si,
    OFFSET_F2 = f2_offset,
    OFFSET_F1 = f1_offset,
    SW_p_F2 = f2_sw_p,
    SW_p_F1 = f1_sw_p,
    SF_F2 = f2_sf,
    SF_F1 = f1_sf,
    BYTORDP = bytordp
  )
  bad_req <- names(req_vals)[is.na(req_vals) | !is.finite(req_vals)]
  if (length(bad_req) > 0L) {
    cli::cli_abort(
      "Missing required Bruker 2D processing parameter{?s}: {.field {bad_req}}.",
      call = call
    )
  }

  disk_bytes <- .record_read_raw(files$data_file, max_bytes)
  disk_sha256 <- digest::digest(disk_bytes, algo = "sha256", serialize = FALSE)

  endian <- if (identical(bytordp, 1L)) "big" else "little"
  word_size <- if (identical(dtypp, 2L)) 8L else 4L
  what_type <- if (identical(dtypp, 2L)) "numeric" else "integer"
  n_pts <- as.numeric(f1_si) * as.numeric(f2_si)
  expected_bytes <- n_pts * word_size
  if (expected_bytes > max_bytes) {
    cli::cli_abort(
      "Uncompressed Bruker 2D matrix ({expected_bytes} bytes) exceeds {.arg max_bytes} ({max_bytes}).",
      call = call
    )
  }

  if (files$is_gz) {
    con <- gzfile(files$data_file, open = "rb")
    on.exit(close(con), add = TRUE)
    raw_2rr <- readBin(con, what = "raw", n = as.integer(expected_bytes) + 1L)
  } else {
    raw_2rr <- disk_bytes
  }
  if (length(raw_2rr) < expected_bytes) {
    cli::cli_abort(
      "Bruker 2D {.file 2rr} has {length(raw_2rr)} bytes, fewer than the {expected_bytes} required for {f1_si} x {f2_si}.",
      call = call
    )
  }
  uncomp_sha256 <- digest::digest(
    raw_2rr[seq_len(as.integer(expected_bytes))],
    algo = "sha256",
    serialize = FALSE
  )

  vals <- readBin(
    raw_2rr[seq_len(as.integer(expected_bytes))],
    what = what_type,
    n = as.integer(n_pts),
    size = word_size,
    endian = endian
  )
  vals <- as.numeric(vals) * (2^nc_proc)
  mat <- .bruker_untile_2d(vals, f1_si, f2_si, f1_xdim, f2_xdim)

  f2_sw_ppm <- f2_sw_p / f2_sf
  f1_sw_ppm <- f1_sw_p / f1_sf
  # Standard Bruker processed axis: SI bins from OFFSET with step SW / SI
  f2_ppm <- f2_offset - (seq_len(f2_si) - 1) * (f2_sw_ppm / f2_si)
  f1_ppm <- f1_offset - (seq_len(f1_si) - 1) * (f1_sw_ppm / f1_si)

  f2_nuc <- .bruker_strip_angle(
    p_acqus$params[["$NUC1"]] %||% NA_character_
  ) %||%
    "1H"
  f1_nuc <- .bruker_strip_angle(
    p_acqu2s$params[["$NUC1"]] %||% NA_character_
  ) %||%
    "13C"
  solvent <- .bruker_strip_angle(
    p_acqus$params[["$SOLVENT"]] %||% NA_character_
  )
  pulprog <- .bruker_strip_angle(
    p_acqus$params[["$PULPROG"]] %||% NA_character_
  )

  if (sign_convention == "auto") {
    # Detect signed planes independently of peak-picking thresholds so weak
    # negative cross-peaks (< 5% of max |I|) remain recoverable when the caller
    # lowers threshold_fraction; retain phase_sensitive unless an edited
    # convention is explicitly declared.
    has_neg <- any(mat < 0)
    sign_convention <- if (has_neg) "phase_sensitive" else "unsigned"
  }

  spec <- measure_nmr_2d_spec(
    experiment = experiment,
    f2_nucleus = f2_nuc,
    f1_nucleus = f1_nuc,
    f2_freq_mhz = f2_sf,
    f1_freq_mhz = f1_sf,
    solvent = solvent,
    sign_convention = sign_convention,
    f2_axis_direction = "descending",
    f1_axis_direction = "descending",
    pulse_program = pulprog,
    f2_processing = list(
      si = f2_si,
      xdim = f2_xdim,
      offset_ppm = f2_offset,
      sw_ppm = f2_sw_ppm,
      sf_mhz = f2_sf,
      nc_proc = nc_proc
    ),
    f1_processing = list(
      si = f1_si,
      xdim = f1_xdim,
      offset_ppm = f1_offset,
      sw_ppm = f1_sw_ppm,
      sf_mhz = f1_sf,
      nc_proc = nc_proc
    )
  )

  # Build canonical measure_nd_tbl (location_1 = F2 direct, location_2 = F1 indirect)
  nd_tbl <- new_measure_nd_tbl(
    location_1 = rep(f2_ppm, each = f1_si),
    location_2 = rep(f1_ppm, times = f2_si),
    value = as.vector(mat),
    dim_names = c(spec$f2_dim_name, spec$f1_dim_name),
    dim_units = c("ppm", "ppm")
  )

  # Compute linked 1D skyline projections (magnitude) along F2 and F1
  proj_f2 <- new_measure_tbl(f2_ppm, apply(abs(mat), 2L, max))
  proj_f1 <- new_measure_tbl(f1_ppm, apply(abs(mat), 1L, max))

  src_2rr <- paste0(source_id, "-2rr")
  src_acqus <- paste0(source_id, "-acqus")
  src_acqu2s <- paste0(source_id, "-acqu2s")
  src_procs <- paste0(source_id, "-procs")
  src_proc2s <- paste0(source_id, "-proc2s")

  ch_f2 <- paste0(channel_id, "-f2-proj")
  ch_f1 <- paste0(channel_id, "-f1-proj")

  rec <- measure_record(
    samples = tibble::tibble(sample_id = sample_id),
    injections = tibble::tibble(
      injection_id = injection_id,
      sample_id = sample_id
    ),
    channels = tibble::tibble(
      channel_id = c(channel_id, ch_f2, ch_f1),
      channel_name = c(
        paste0(
          "2D ",
          experiment,
          " (",
          spec$f2_dim_name,
          " x ",
          spec$f1_dim_name,
          ")"
        ),
        paste0("2D ", experiment, " F2 skyline projection (", f2_nuc, ")"),
        paste0("2D ", experiment, " F1 skyline projection (", f1_nuc, ")")
      )
    ),
    curves = tibble::tibble(
      curve_id = c(
        paste0(channel_id, "-proj-f2"),
        paste0(channel_id, "-proj-f1")
      ),
      injection_id = c(injection_id, injection_id),
      channel_id = c(ch_f2, ch_f1),
      source_id = c(src_2rr, src_2rr),
      axis_name = c(spec$f2_dim_name, spec$f1_dim_name),
      axis_unit = c("ppm", "ppm"),
      value_name = c("skyline_abs_intensity", "skyline_abs_intensity"),
      value_unit = c("arbitrary", "arbitrary"),
      .measures = list(proj_f2, proj_f1)
    ),
    sources = tibble::tibble(
      source_id = c(src_2rr, src_acqus, src_acqu2s, src_procs, src_proc2s),
      source_name = c(
        basename(files$data_file),
        "acqus",
        "acqu2s",
        "procs",
        "proc2s"
      ),
      source_sha256 = c(
        disk_sha256,
        p_acqus$sha256,
        p_acqu2s$sha256,
        p_procs$sha256,
        p_proc2s$sha256
      )
    )
  )

  acq <- measure_acquisition(
    record = rec,
    streams = tibble::tibble(
      stream_id = paste0(channel_id, "-stream"),
      injection_id = injection_id,
      channel_id = channel_id,
      kind = "nd",
      source_id = src_2rr,
      value_name = "intensity_real",
      value_unit = "arbitrary"
    ),
    arrays = tibble::tibble(
      array_id = paste0(channel_id, "-plane"),
      stream_id = paste0(channel_id, "-stream"),
      .measures = list(nd_tbl)
    )
  )

  pkg_ver <- tryCatch(
    as.character(utils::packageVersion("measure")),
    error = function(e) "0.0.0.dev"
  )
  decl <- measure_parser_declaration(
    parser_name = "measure-bruker-2d-pdata",
    parser_version = pkg_ver,
    source_format = "Bruker 2D processed real plane (acqus/acqu2s/procs/proc2s + 2rr)",
    instrument_family = "Bruker TopSpin / Avance",
    profile = "measure-acquisition",
    source_digests = stats::setNames(
      c(
        disk_sha256,
        p_acqus$sha256,
        p_acqu2s$sha256,
        p_procs$sha256,
        p_proc2s$sha256
      ),
      c(src_2rr, src_acqus, src_acqu2s, src_procs, src_proc2s)
    ),
    omitted_fields = c(
      "ser (raw 2D time-domain FID)",
      "2ri/2ir/2ii imaginary quadrants",
      "audita.txt"
    ),
    assumptions = c(
      sprintf(
        "Decoded 2rr (%dx%d, XDIM=%dx%d, BYTORDP=%d, DTYPP=%d, NC_proc=%d)",
        f1_si,
        f2_si,
        f1_xdim,
        f2_xdim,
        bytordp,
        dtypp,
        nc_proc
      ),
      sprintf(
        "Canonical axis order: location_1=%s (direct F2, ppm), location_2=%s (indirect F1, ppm)",
        spec$f2_dim_name,
        spec$f1_dim_name
      ),
      sprintf(
        "Declared experiment=%s, sign_convention=%s, pulse_program=%s",
        experiment,
        sign_convention,
        pulprog %||% "unknown"
      ),
      sprintf("Uncompressed 2rr payload SHA-256: %s", uncomp_sha256)
    )
  )
  acq <- measure_set_parser(acq, decl)

  structure(
    list(
      acquisition = acq,
      spec = spec,
      f2_ppm = f2_ppm,
      f1_ppm = f1_ppm,
      matrix = mat,
      projections = list(f2 = proj_f2, f1 = proj_f1),
      digests = c(
        data_file = disk_sha256,
        uncompressed_2rr = uncomp_sha256,
        acqus = p_acqus$sha256,
        acqu2s = p_acqu2s$sha256,
        procs = p_procs$sha256,
        proc2s = p_proc2s$sha256
      )
    ),
    class = "measure_nmr_2d"
  )
}

#' @rdname measure_read_bruker_2d
#' @param x A `measure_nmr_2d` object.
#' @param ... Unused.
#' @export
print.measure_nmr_2d <- function(x, ...) {
  cat("<measure_nmr_2d>\n")
  cat(
    sprintf(
      "  Experiment: %s (%s) | Solvent: %s | Grid: %d (F1) x %d (F2)\n",
      x$spec$experiment,
      x$spec$sign_convention,
      x$spec$solvent %||% "NA",
      nrow(x$matrix),
      ncol(x$matrix)
    )
  )
  cat(
    sprintf(
      "  F2 (%s): %.3f to %.3f ppm | F1 (%s): %.2f to %.2f ppm\n",
      x$spec$f2_nucleus,
      x$f2_ppm[1L],
      x$f2_ppm[length(x$f2_ppm)],
      x$spec$f1_nucleus,
      x$f1_ppm[1L],
      x$f1_ppm[length(x$f1_ppm)]
    )
  )
  cat(sprintf(
    "  Intensity range: %.3g to %.3g\n",
    min(x$matrix),
    max(x$matrix)
  ))
  invisible(x)
}

#' Extract a bounded 2D ppm window from a `measure_nmr_2d` plane
#'
#' Slices a `measure_nmr_2d` plane to `[min(f2_range), max(f2_range)]` in `F2`
#' and `[min(f1_range), max(f1_range)]` in `F1`, enforcing a hard point-count
#' budget (`max_points`) and preserving axis order and dimension metadata.
#'
#' @param x A `measure_nmr_2d` object.
#' @param f2_range,f1_range Optional length-2 numeric ppm intervals (order
#'   insensitive). `NULL` keeps the full axis.
#' @param max_points Maximum permitted grid points in the sliced window.
#'   Defaults to `100000L`.
#'
#' @return A list containing `nd_tbl` (`measure_nd_tbl`), `f2_ppm`, `f1_ppm`,
#'   `matrix`, `spec`, and `n_points`.
#'
#' @examples
#' hsqc_dir <- system.file("extdata", "ibuprofen-bruker-hsqc", package = "measure")
#' pl <- measure_read_bruker_2d(hsqc_dir, "ibu", "exp4", "src", experiment = "HSQC")
#' win <- measure_nmr_2d_slice(pl, f2_range = c(2.0, 4.0), f1_range = c(35, 55))
#' win$n_points
#'
#' @seealso [measure_read_bruker_2d()], [measure_nmr_2d_peaks()]
#' @export
measure_nmr_2d_slice <- function(
  x,
  f2_range = NULL,
  f1_range = NULL,
  max_points = 100000L
) {
  call <- rlang::current_env()
  if (!inherits(x, "measure_nmr_2d")) {
    cli::cli_abort(
      "{.arg x} must be a {.cls measure_nmr_2d} object.",
      call = call
    )
  }
  if (
    !is.numeric(max_points) ||
      length(max_points) != 1L ||
      !is.finite(max_points) ||
      max_points < 1
  ) {
    cli::cli_abort(
      "{.arg max_points} must be a single positive integer.",
      call = call
    )
  }

  f2_keep <- if (is.null(f2_range)) {
    seq_along(x$f2_ppm)
  } else {
    if (
      !is.numeric(f2_range) ||
        length(f2_range) != 2L ||
        !all(is.finite(f2_range))
    ) {
      cli::cli_abort(
        "{.arg f2_range} must be a finite numeric vector of length 2.",
        call = call
      )
    }
    which(x$f2_ppm >= min(f2_range) & x$f2_ppm <= max(f2_range))
  }
  f1_keep <- if (is.null(f1_range)) {
    seq_along(x$f1_ppm)
  } else {
    if (
      !is.numeric(f1_range) ||
        length(f1_range) != 2L ||
        !all(is.finite(f1_range))
    ) {
      cli::cli_abort(
        "{.arg f1_range} must be a finite numeric vector of length 2.",
        call = call
      )
    }
    which(x$f1_ppm >= min(f1_range) & x$f1_ppm <= max(f1_range))
  }

  if (length(f2_keep) == 0L || length(f1_keep) == 0L) {
    cli::cli_abort(
      "Requested 2D ppm window contains zero grid points.",
      call = call
    )
  }
  n_pts <- as.numeric(length(f1_keep)) * as.numeric(length(f2_keep))
  if (n_pts > max_points) {
    cli::cli_abort(
      "Requested 2D window has {n_pts} points, exceeding {.arg max_points} = {max_points}; narrow {.arg f2_range} or {.arg f1_range}.",
      call = call
    )
  }

  sub_f2 <- x$f2_ppm[f2_keep]
  sub_f1 <- x$f1_ppm[f1_keep]
  sub_mat <- x$matrix[f1_keep, f2_keep, drop = FALSE]

  nd_tbl <- new_measure_nd_tbl(
    location_1 = rep(sub_f2, each = length(sub_f1)),
    location_2 = rep(sub_f1, times = length(sub_f2)),
    value = as.vector(sub_mat),
    dim_names = c(x$spec$f2_dim_name, x$spec$f1_dim_name),
    dim_units = c("ppm", "ppm")
  )

  list(
    nd_tbl = nd_tbl,
    f2_ppm = sub_f2,
    f1_ppm = sub_f1,
    matrix = sub_mat,
    spec = x$spec,
    n_points = as.integer(n_pts)
  )
}

#' Compute 1D F2 and F1 projections from a `measure_nmr_2d` plane
#'
#' @param x A `measure_nmr_2d` object.
#' @param method Projection aggregation: `"skyline_abs"` (maximum absolute
#'   value, default), `"skyline_signed"` (signed extremum with largest
#'   magnitude), `"sum_abs"`, or `"sum"`.
#'
#' @return A named list with `f2` and `f1` [new_measure_tbl()] projections.
#'
#' @examples
#' hsqc_dir <- system.file("extdata", "ibuprofen-bruker-hsqc", package = "measure")
#' pl <- measure_read_bruker_2d(hsqc_dir, "ibu", "exp4", "src", experiment = "HSQC")
#' proj <- measure_nmr_2d_projections(pl, method = "skyline_signed")
#' proj$f1
#'
#' @export
measure_nmr_2d_projections <- function(
  x,
  method = c("skyline_abs", "skyline_signed", "sum_abs", "sum")
) {
  call <- rlang::current_env()
  if (!inherits(x, "measure_nmr_2d")) {
    cli::cli_abort(
      "{.arg x} must be a {.cls measure_nmr_2d} object.",
      call = call
    )
  }
  method <- rlang::arg_match(method, error_call = call)
  mat <- x$matrix

  agg_vec <- function(v) {
    switch(
      method,
      skyline_abs = max(abs(v)),
      skyline_signed = v[which.max(abs(v))],
      sum_abs = sum(abs(v)),
      sum = sum(v)
    )
  }

  list(
    f2 = new_measure_tbl(x$f2_ppm, apply(mat, 2L, agg_vec)),
    f1 = new_measure_tbl(x$f1_ppm, apply(mat, 1L, agg_vec))
  )
}

.nmr_2d_link_1d_regions <- function(coord, regions_df, tol_ppm) {
  if (is.null(regions_df) || nrow(regions_df) == 0L) {
    return(list(
      labels = rep(NA_character_, length(coord)),
      n_matches = rep(0L, length(coord))
    ))
  }
  has_bounds <- all(c("lo_ppm", "hi_ppm") %in% names(regions_df))
  has_center <- "shift_ppm" %in% names(regions_df)
  if (!("region_id" %in% names(regions_df)) || (!has_bounds && !has_center)) {
    cli::cli_abort(
      "1D region tables must contain {.field region_id} and either {.field lo_ppm}/{.field hi_ppm} or {.field shift_ppm}."
    )
  }
  labels <- character(length(coord))
  n_matches <- integer(length(coord))
  for (i in seq_along(coord)) {
    p <- coord[i]
    hits <- if (has_bounds) {
      which(
        p >= (pmin(regions_df$lo_ppm, regions_df$hi_ppm) - tol_ppm) &
          p <= (pmax(regions_df$lo_ppm, regions_df$hi_ppm) + tol_ppm)
      )
    } else {
      which(abs(regions_df$shift_ppm - p) <= tol_ppm)
    }
    n_matches[i] <- length(hits)
    labels[i] <- if (length(hits) == 0L) {
      NA_character_
    } else {
      paste(regions_df$region_id[hits], collapse = "; ")
    }
  }
  list(labels = labels, n_matches = n_matches)
}

#' Pick 2D NMR cross-peaks with sign classification, 1D linkage, and artifact flags
#'
#' Detects strict 2D local extrema (both positive and negative when the plane
#' is signed/multiplicity-edited), maps sign to multiplicity class (`CH/CH3` vs
#' `CH2`) according to `x$spec$sign_convention`, links coordinates back to
#' optional 1D `F2` and `F1` peak regions, and flags edge folding/aliasing,
#' `t1`-noise or dispersive phase-ringing ridges, and competing assignments.
#'
#' @param x A `measure_nmr_2d` object.
#' @param threshold_fraction Relative intensity threshold as a fraction of the
#'   plane's peak magnitude (`max(abs(matrix))`). Defaults to `0.05`.
#' @param neighborhood Half-width in grid cells of the square local-extremum
#'   window `(2 * neighborhood + 1) x (2 * neighborhood + 1)`. Defaults to `3L`.
#' @param sign_mode Which extremum signs to detect: `"auto"` (uses
#'   `x$spec$sign_convention`), `"both"`, `"positive"`, or `"negative"`.
#' @param f2_1d_regions,f1_1d_regions Optional data frames of 1D peak regions
#'   with column `region_id` and either `lo_ppm`/`hi_ppm` or `shift_ppm`.
#' @param f2_tol_ppm,f1_tol_ppm Matching tolerances in ppm when linking 2D
#'   cross-peaks to 1D peak regions. Defaults to `0.08` ppm (`F2`) and `1.0`
#'   ppm (`F1`).
#' @param edge_alias_fraction Fraction of spectral width near either axis edge
#'   that triggers `flag_edge_aliased`. Defaults to `0.02`.
#' @param t1_noise_ratio Column-maximum-to-peak amplitude ratio above which a
#'   weaker peak at the same `F2` shift is flagged as potential `t1` noise or
#'   dispersive ringing. Defaults to `6.0`.
#'
#' @return A tibble of picked 2D cross-peaks ordered by `desc(abs(intensity))`
#'   with columns `peak_id`, `f2_ppm`, `f1_ppm`, `intensity`, `rel_intensity`,
#'   `sign`, `multiplicity_class`, `linked_f2_region`, `linked_f1_region`,
#'   `flag_edge_aliased`, `flag_t1_noise`, `flag_competing_assignment`, and
#'   `f1_row`, `f2_col`.
#'
#' @examples
#' hsqc_dir <- system.file("extdata", "ibuprofen-bruker-hsqc", package = "measure")
#' pl <- measure_read_bruker_2d(
#'   hsqc_dir, "ibu", "exp4", "src",
#'   experiment = "HSQC",
#'   sign_convention = "edited_ch_neg_ch2_pos"
#' )
#' measure_nmr_2d_peaks(pl, threshold_fraction = 0.05)
#'
#' @seealso [measure_read_bruker_2d()], [measure_nmr_2d_slice()]
#' @export
measure_nmr_2d_peaks <- function(
  x,
  threshold_fraction = 0.05,
  neighborhood = 3L,
  sign_mode = c("auto", "both", "positive", "negative"),
  f2_1d_regions = NULL,
  f1_1d_regions = NULL,
  f2_tol_ppm = 0.08,
  f1_tol_ppm = 1.0,
  edge_alias_fraction = 0.02,
  t1_noise_ratio = 6.0
) {
  call <- rlang::current_env()
  if (!inherits(x, "measure_nmr_2d")) {
    cli::cli_abort(
      "{.arg x} must be a {.cls measure_nmr_2d} object.",
      call = call
    )
  }
  sign_mode <- rlang::arg_match(sign_mode, error_call = call)
  if (
    !is.numeric(threshold_fraction) ||
      length(threshold_fraction) != 1L ||
      !is.finite(threshold_fraction) ||
      threshold_fraction <= 0 ||
      threshold_fraction >= 1
  ) {
    cli::cli_abort("{.arg threshold_fraction} must lie in (0, 1).", call = call)
  }
  nb <- as.integer(neighborhood)
  if (is.na(nb) || nb < 1L) {
    cli::cli_abort("{.arg neighborhood} must be an integer >= 1.", call = call)
  }

  if (sign_mode == "auto") {
    sign_mode <- if (x$spec$sign_convention == "unsigned") {
      "positive"
    } else {
      "both"
    }
  }

  mat <- x$matrix
  n_r <- nrow(mat)
  n_c <- ncol(mat)
  max_abs <- max(abs(mat))
  if (!is.finite(max_abs) || max_abs <= 0) {
    return(tibble::tibble(
      peak_id = character(),
      f2_ppm = numeric(),
      f1_ppm = numeric(),
      intensity = numeric(),
      rel_intensity = numeric(),
      sign = integer(),
      multiplicity_class = character(),
      linked_f2_region = character(),
      linked_f1_region = character(),
      flag_edge_aliased = logical(),
      flag_t1_noise = logical(),
      flag_competing_assignment = logical(),
      f1_row = integer(),
      f2_col = integer()
    ))
  }
  thresh <- threshold_fraction * max_abs

  # Candidate coordinates above threshold
  cand_pos <- if (sign_mode %in% c("both", "positive")) {
    which(mat >= thresh, arr.ind = TRUE)
  } else {
    matrix(integer(), ncol = 2L)
  }
  cand_neg <- if (sign_mode %in% c("both", "negative")) {
    which(mat <= -thresh, arr.ind = TRUE)
  } else {
    matrix(integer(), ncol = 2L)
  }

  filter_local_extrema <- function(coords, want_max) {
    if (nrow(coords) == 0L) {
      return(matrix(integer(), ncol = 2L))
    }
    keep <- logical(nrow(coords))
    for (k in seq_len(nrow(coords))) {
      r <- coords[k, 1L]
      c <- coords[k, 2L]
      val <- mat[r, c]
      r_lo <- max(1L, r - nb)
      r_hi <- min(n_r, r + nb)
      c_lo <- max(1L, c - nb)
      c_hi <- min(n_c, c + nb)
      patch <- mat[r_lo:r_hi, c_lo:c_hi, drop = FALSE]
      keep[k] <- if (want_max) val >= max(patch) else val <= min(patch)
    }
    pts <- coords[keep, , drop = FALSE]
    if (nrow(pts) <= 1L) {
      return(pts)
    }
    # 1. Collapse 8-connected equal-height flat plateaus of arbitrary width into
    #    one deterministic representative per connected component (min row, min col)
    n_pts <- nrow(pts)
    p_vals <- mat[cbind(pts[, 1L], pts[, 2L])]
    visited <- logical(n_pts)
    rep_idx <- integer()
    for (start in seq_len(n_pts)) {
      if (visited[start]) {
        next
      }
      visited[start] <- TRUE
      val0 <- p_vals[start]
      comp <- start
      queue <- start
      q_head <- 1L
      while (q_head <= length(queue)) {
        cur <- queue[q_head]
        q_head <- q_head + 1L
        rc <- pts[cur, 1L]
        cc <- pts[cur, 2L]
        nbrs <- which(
          !visited &
            p_vals == val0 &
            abs(pts[, 1L] - rc) <= 1L &
            abs(pts[, 2L] - cc) <= 1L
        )
        if (length(nbrs) > 0L) {
          visited[nbrs] <- TRUE
          comp <- c(comp, nbrs)
          queue <- c(queue, nbrs)
        }
      }
      ord_c <- order(pts[comp, 1L], pts[comp, 2L])
      rep_idx <- c(rep_idx, comp[ord_c[1L]])
    }
    pts <- pts[rep_idx, , drop = FALSE]
    if (nrow(pts) <= 1L) {
      return(pts)
    }
    # 2. Enforce non-maximum suppression within neighborhood radius nb
    p_vals <- mat[cbind(pts[, 1L], pts[, 2L])]
    ord_p <- order(-abs(p_vals), pts[, 1L], pts[, 2L])
    pts <- pts[ord_p, , drop = FALSE]
    kept_idx <- integer()
    for (k in seq_len(nrow(pts))) {
      rk <- pts[k, 1L]
      ck <- pts[k, 2L]
      too_close <- any(
        abs(pts[kept_idx, 1L] - rk) <= nb & abs(pts[kept_idx, 2L] - ck) <= nb
      )
      if (!too_close) {
        kept_idx <- c(kept_idx, k)
      }
    }
    pts[kept_idx, , drop = FALSE]
  }

  pos_pts <- filter_local_extrema(cand_pos, TRUE)
  neg_pts <- filter_local_extrema(cand_neg, FALSE)
  all_pts <- rbind(pos_pts, neg_pts)
  if (nrow(all_pts) == 0L) {
    return(tibble::tibble(
      peak_id = character(),
      f2_ppm = numeric(),
      f1_ppm = numeric(),
      intensity = numeric(),
      rel_intensity = numeric(),
      sign = integer(),
      multiplicity_class = character(),
      linked_f2_region = character(),
      linked_f1_region = character(),
      flag_edge_aliased = logical(),
      flag_t1_noise = logical(),
      flag_competing_assignment = logical(),
      f1_row = integer(),
      f2_col = integer()
    ))
  }

  r_idx <- all_pts[, 1L]
  c_idx <- all_pts[, 2L]
  vals <- mat[cbind(r_idx, c_idx)]
  ord <- order(-abs(vals), r_idx, c_idx)
  r_idx <- r_idx[ord]
  c_idx <- c_idx[ord]
  vals <- vals[ord]
  signs <- ifelse(vals >= 0, 1L, -1L)

  mult_class <- switch(
    x$spec$sign_convention,
    edited_ch_pos_ch2_neg = ifelse(signs > 0L, "CH/CH3", "CH2"),
    edited_ch_neg_ch2_pos = ifelse(signs < 0L, "CH/CH3", "CH2"),
    phase_sensitive = ifelse(signs > 0L, "positive", "negative"),
    unsigned = rep("unsigned", length(signs))
  )

  f2_coords <- x$f2_ppm[c_idx]
  f1_coords <- x$f1_ppm[r_idx]

  # Edge aliasing / folding flag
  f2_edge_n <- max(2L, as.integer(ceiling(edge_alias_fraction * n_c)))
  f1_edge_n <- max(2L, as.integer(ceiling(edge_alias_fraction * n_r)))
  flag_edge <- (c_idx <= f2_edge_n) |
    (c_idx >= (n_c - f2_edge_n + 1L)) |
    (r_idx <= f1_edge_n) |
    (r_idx >= (n_r - f1_edge_n + 1L))

  # t1-noise & dispersive opposite-sign ringing flag:
  # 1) Dominant peak in same F2 column strip (+/- 1 col) at ratio > t1_noise_ratio, OR
  # 2) Opposite-sign peak within +/- 5 cells with amplitude > 4x this peak (phase ringing wing)
  flag_t1 <- logical(length(vals))
  for (i in seq_along(vals)) {
    ci <- c_idx[i]
    ri <- r_idx[i]
    ai <- abs(vals[i])
    c_strip <- max(1L, ci - 1L):min(n_c, ci + 1L)
    col_max <- max(abs(mat[, c_strip, drop = FALSE]))
    is_t1_ridge <- (col_max > t1_noise_ratio * ai)
    r_win <- max(1L, ri - 5L):min(n_r, ri + 5L)
    c_win <- max(1L, ci - 5L):min(n_c, ci + 5L)
    local_patch <- mat[r_win, c_win, drop = FALSE]
    opp_max <- if (signs[i] > 0L) {
      abs(min(0, min(local_patch)))
    } else {
      max(0, max(local_patch))
    }
    is_ringing_wing <- (opp_max > 4 * ai)
    flag_t1[i] <- is_t1_ridge || is_ringing_wing
  }

  # 1D peak region linkage and competing-assignment detection
  link_f2 <- .nmr_2d_link_1d_regions(f2_coords, f2_1d_regions, f2_tol_ppm)
  link_f1 <- .nmr_2d_link_1d_regions(f1_coords, f1_1d_regions, f1_tol_ppm)

  # Competing assignment: matches > 1 region along F2 or F1, OR shares a linked
  # 1D F1 region with another non-artifact cross-peak (e.g. Ibuprofen 44.87 ppm CH/CH2 overlap)
  shared_f1 <- rep(FALSE, length(vals))
  non_art <- !flag_t1 & !is.na(link_f1$labels)
  if (any(non_art)) {
    counts_f1 <- table(link_f1$labels[non_art])
    dup_labels <- names(counts_f1)[counts_f1 > 1L]
    shared_f1 <- non_art & (link_f1$labels %in% dup_labels)
  }
  flag_competing <- (link_f2$n_matches > 1L) |
    (link_f1$n_matches > 1L) |
    shared_f1

  tibble::tibble(
    peak_id = sprintf("xp-%02d", seq_along(vals)),
    f2_ppm = f2_coords,
    f1_ppm = f1_coords,
    intensity = vals,
    rel_intensity = abs(vals) / max_abs,
    sign = signs,
    multiplicity_class = mult_class,
    linked_f2_region = link_f2$labels,
    linked_f1_region = link_f1$labels,
    flag_edge_aliased = flag_edge,
    flag_t1_noise = flag_t1,
    flag_competing_assignment = flag_competing,
    f1_row = r_idx,
    f2_col = c_idx
  )
}
