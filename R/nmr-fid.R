# ==============================================================================
# Raw 1D NMR FID Import & Replayable Processing (Bruker)
#
# Imports measured Bruker 1D complex FIDs (acqus + fid) into a validated
# measure_record with an attached measure_parser_declaration (#232), and
# provides deterministic, replayable FID-to-spectrum processing with explicit
# analyst decision provenance.
# ==============================================================================

# Standard Bruker digital-filter group delay lookup table (DSPFVS 10..13),
# matching Bruker TopSpin / nmrglue bruker_dsp_table.
.bruker_dsp_table <- list(
  "10" = c(
    "2" = 44.75,
    "3" = 33.5,
    "4" = 66.625,
    "6" = 59.083333333333336,
    "8" = 68.5625,
    "12" = 60.375,
    "16" = 69.53125,
    "24" = 61.020833333333336,
    "32" = 70.015625,
    "48" = 61.34375,
    "64" = 70.2578125,
    "96" = 61.505208333333336,
    "128" = 70.37890625,
    "192" = 61.5859375,
    "256" = 70.439453125,
    "384" = 61.626302083333336,
    "512" = 70.4697265625,
    "768" = 61.646484375,
    "1024" = 70.48486328125,
    "1536" = 61.656575520833336,
    "2048" = 70.492431640625
  ),
  "11" = c(
    "2" = 46.0,
    "3" = 36.5,
    "4" = 48.0,
    "6" = 50.166666666666664,
    "8" = 53.25,
    "12" = 69.5,
    "16" = 72.25,
    "24" = 70.16666666666667,
    "32" = 72.75,
    "48" = 70.5,
    "64" = 73.0,
    "96" = 70.66666666666667,
    "128" = 72.5,
    "192" = 71.33333333333333,
    "256" = 72.25,
    "384" = 71.66666666666667,
    "512" = 72.125,
    "768" = 71.83333333333333,
    "1024" = 72.0625,
    "1536" = 71.91666666666667,
    "2048" = 72.03125
  ),
  "12" = c(
    "2" = 46.0,
    "3" = 36.5,
    "4" = 48.0,
    "6" = 50.166666666666664,
    "8" = 53.25,
    "12" = 69.5,
    "16" = 71.625,
    "24" = 70.16666666666667,
    "32" = 72.125,
    "48" = 70.5,
    "64" = 72.375,
    "96" = 70.66666666666667,
    "128" = 72.5,
    "192" = 71.33333333333333,
    "256" = 72.25,
    "384" = 71.66666666666667,
    "512" = 72.125,
    "768" = 71.83333333333333,
    "1024" = 72.0625,
    "1536" = 71.91666666666667,
    "2048" = 72.03125
  ),
  "13" = c(
    "2" = 2.75,
    "3" = 2.8333333333333335,
    "4" = 2.875,
    "6" = 2.9166666666666665,
    "8" = 2.9375,
    "12" = 2.9583333333333335,
    "16" = 2.96875,
    "24" = 2.9791666666666665,
    "32" = 2.984375,
    "48" = 2.9895833333333335,
    "64" = 2.9921875,
    "96" = 2.9947916666666665
  )
)

.bruker_resolve_acqus_path <- function(path, call = rlang::caller_env()) {
  if (!rlang::is_string(path) || !nzchar(trimws(path))) {
    cli::cli_abort(
      "{.arg path} must be a single nonblank file or directory path.",
      call = call
    )
  }
  if (dir.exists(path)) {
    candidate <- file.path(path, "acqus")
    if (!file.exists(candidate)) {
      cli::cli_abort(
        "Bruker experiment directory {.path {path}} does not contain an {.file acqus} file.",
        call = call
      )
    }
    return(candidate)
  }
  if (!file.exists(path)) {
    cli::cli_abort(
      "Bruker {.file acqus} file {.path {path}} does not exist.",
      call = call
    )
  }
  path
}

.bruker_strip_angle <- function(x) {
  if (is.na(x) || !nzchar(x)) {
    return(NA_character_)
  }
  sub("^<(.*)>$", "\\1", trimws(x))
}

.bruker_parse_scalar_num <- function(params, key) {
  val <- params[[key]]
  if (is.null(val) || is.na(val) || !nzchar(trimws(val))) {
    return(NA_real_)
  }
  suppressWarnings(as.numeric(trimws(val)))
}

.bruker_parse_scalar_int <- function(params, key) {
  num <- .bruker_parse_scalar_num(params, key)
  if (is.na(num) || !is.finite(num)) {
    return(NA_integer_)
  }
  as.integer(round(num))
}

#' Read a Bruker 1D acquisition parameter file (`acqus`)
#'
#' Parses a Bruker TopSpin/XWIN-NMR `acqus` JCAMP-DX parameter file and returns
#' typed 1D acquisition parameters (observe nucleus, spectrometer frequencies,
#' spectral width, dwell time, digital-filter parameters, solvent, pulse
#' sequence, receiver gain, and byte/word encoding) together with the file
#' SHA-256 digest and raw key-value table.
#'
#' @param path Path to a Bruker `acqus` file or to an experiment directory
#'   containing `acqus`.
#' @param max_bytes Maximum input size in bytes. Defaults to 4 MiB.
#'
#' @return A named list of class `measure_bruker_acqus` containing typed scalar
#'   acquisition fields (`nucleus`, `solvent`, `pulprog`, `sfo1_mhz`,
#'   `bf1_mhz`, `o1_hz`, `sw_ppm`, `sw_hz`, `td`, `n_complex`, `dwell_s`,
#'   `decim`, `dspfvs`, `grpdly`, `bytorda`, `dtypa`, `ns`, `rg`, `te_k`,
#'   `title`, `acqus_sha256`, `acqus_path`, and `raw_params`).
#'
#' @examples
#' fid_dir <- system.file("extdata", "aspirin-bruker-1h", package = "measure")
#' acqus <- measure_read_bruker_acqus(fid_dir)
#' acqus$nucleus
#' acqus$sfo1_mhz
#'
#' @seealso [measure_read_bruker_fid()], [measure_process_nmr_fid()]
#' @export
measure_read_bruker_acqus <- function(path, max_bytes = 4 * 1024^2) {
  call <- rlang::current_env()
  acqus_path <- .bruker_resolve_acqus_path(path, call = call)
  bytes <- .record_read_raw(acqus_path, max_bytes)
  if (any(bytes == as.raw(0L))) {
    cli::cli_abort(
      "Bruker {.file acqus} file contains a NUL byte.",
      call = call
    )
  }
  text <- rawToChar(bytes)
  lines <- strsplit(text, "\r\n|\r|\n", perl = TRUE)[[1L]]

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
        # Collect continuation lines that do not start with ## or $$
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

  raw_tbl <- tibble::tibble(key = keys, value = vals)
  # Keep first occurrence per key (Bruker acqus keys are unique)
  keep <- !duplicated(keys)
  params <- as.list(stats::setNames(vals[keep], keys[keep]))

  sfo1 <- .bruker_parse_scalar_num(params, "$SFO1")
  bf1 <- .bruker_parse_scalar_num(params, "$BF1")
  o1 <- .bruker_parse_scalar_num(params, "$O1")
  sw_ppm <- .bruker_parse_scalar_num(params, "$SW")
  sw_hz <- .bruker_parse_scalar_num(params, "$SW_h")
  td <- .bruker_parse_scalar_int(params, "$TD")
  decim <- .bruker_parse_scalar_int(params, "$DECIM")
  dspfvs <- .bruker_parse_scalar_int(params, "$DSPFVS")
  grpdly <- .bruker_parse_scalar_num(params, "$GRPDLY")
  bytorda <- .bruker_parse_scalar_int(params, "$BYTORDA")
  dtypa <- .bruker_parse_scalar_int(params, "$DTYPA")
  if (is.na(dtypa)) {
    dtypa <- 0L
  }
  ns <- .bruker_parse_scalar_int(params, "$NS")
  rg <- .bruker_parse_scalar_num(params, "$RG")
  te_k <- .bruker_parse_scalar_num(params, "$TE")

  if (is.na(sw_hz) && is.finite(sw_ppm) && is.finite(sfo1)) {
    sw_hz <- sw_ppm * sfo1
  }
  if (is.na(sw_ppm) && is.finite(sw_hz) && is.finite(sfo1)) {
    sw_ppm <- sw_hz / sfo1
  }
  if (is.na(o1) && is.finite(sfo1) && is.finite(bf1)) {
    o1 <- (sfo1 - bf1) * 1e6
  }

  required_nums <- c(
    SFO1 = sfo1,
    BF1 = bf1,
    SW_h = sw_hz,
    TD = as.numeric(td),
    BYTORDA = as.numeric(bytorda)
  )
  missing_req <- names(required_nums)[
    is.na(required_nums) | !is.finite(required_nums)
  ]
  if (length(missing_req) > 0L) {
    cli::cli_abort(
      "Bruker {.file acqus} is missing required acquisition parameter{?s}: {.field {missing_req}}.",
      call = call
    )
  }
  if (td < 2L || (td %% 2L) != 0L) {
    cli::cli_abort(
      "Bruker {.field $TD} must be a positive even integer (got {td}).",
      call = call
    )
  }
  if (!(bytorda %in% c(0L, 1L))) {
    cli::cli_abort(
      "Unsupported Bruker {.field $BYTORDA} byte-order code {bytorda}; expected 0 (little) or 1 (big).",
      call = call
    )
  }
  if (!(dtypa %in% c(0L, 2L))) {
    cli::cli_abort(
      "Unsupported Bruker {.field $DTYPA} numeric format code {dtypa}; expected 0 (32-bit int) or 2 (64-bit float).",
      call = call
    )
  }

  n_complex <- as.integer(td %/% 2L)
  dwell_s <- 1 / sw_hz

  structure(
    list(
      title = params[["TITLE"]] %||% NA_character_,
      nucleus = .bruker_strip_angle(params[["$NUC1"]] %||% NA_character_),
      solvent = .bruker_strip_angle(params[["$SOLVENT"]] %||% NA_character_),
      pulprog = .bruker_strip_angle(params[["$PULPROG"]] %||% NA_character_),
      sfo1_mhz = sfo1,
      bf1_mhz = bf1,
      o1_hz = o1,
      sw_ppm = sw_ppm,
      sw_hz = sw_hz,
      td = td,
      n_complex = n_complex,
      dwell_s = dwell_s,
      decim = decim,
      dspfvs = dspfvs,
      grpdly = grpdly,
      bytorda = bytorda,
      dtypa = dtypa,
      ns = ns,
      rg = rg,
      te_k = te_k,
      acqus_sha256 = digest::digest(bytes, algo = "sha256", serialize = FALSE),
      acqus_path = normalizePath(acqus_path, mustWork = FALSE),
      raw_params = raw_tbl
    ),
    class = "measure_bruker_acqus"
  )
}

#' @rdname measure_read_bruker_acqus
#' @param x A `measure_bruker_acqus` object.
#' @param ... Unused.
#' @export
print.measure_bruker_acqus <- function(x, ...) {
  cat("<measure_bruker_acqus>\n")
  cat(
    "  Nucleus: ",
    x$nucleus,
    " | Solvent: ",
    x$solvent,
    " | Pulse program: ",
    x$pulprog,
    "\n",
    sep = ""
  )
  cat(
    sprintf(
      "  SFO1: %.6f MHz | BF1: %.6f MHz | SW: %.4f ppm (%.2f Hz)\n",
      x$sfo1_mhz,
      x$bf1_mhz,
      x$sw_ppm,
      x$sw_hz
    )
  )
  cat(
    sprintf(
      "  TD: %d (%d complex pts) | Dwell: %.6g s | DECIM: %s | DSPFVS: %s | GRPDLY: %s\n",
      x$td,
      x$n_complex,
      x$dwell_s,
      if (is.na(x$decim)) "NA" else x$decim,
      if (is.na(x$dspfvs)) "NA" else x$dspfvs,
      if (is.na(x$grpdly)) "NA" else format(x$grpdly)
    )
  )
  invisible(x)
}

#' Read a raw Bruker 1D complex NMR FID into a `measure_record`
#'
#' Imports a Bruker 1D acquisition directory (`acqus` + binary `fid`) into a
#' validated [measure_record()] with separate real (`<channel_id>-real`) and
#' imaginary (`<channel_id>-imag`) time-domain curves on the exact dwell-time
#' axis in seconds. Attaches a validated [measure_parser_declaration()] recording
#' parser version, Bruker format, source SHA-256 digests for both `fid` and
#' `acqus`, explicitly omitted vendor files, and binary decoding assumptions.
#'
#' This reader intentionally targets Bruker 1D `fid` acquisitions only; 2D
#' `ser` files and non-Bruker formats (JEOL, Varian/Agilent) are rejected
#' explicitly rather than guessed.
#'
#' @param path Path to a Bruker 1D experiment directory containing `acqus` and
#'   `fid`.
#' @param sample_id,injection_id,source_id Single, nonblank character
#'   identifiers for the sample, injection, and source base ID.
#' @param channel_id Base channel identifier prefix; real and imaginary curves
#'   are stored under `paste0(channel_id, "-real")` and
#'   `paste0(channel_id, "-imag")`. Defaults to `"nmr-fid"`.
#' @param curve_id Optional base curve identifier prefix; defaults to
#'   `channel_id`.
#' @param max_bytes Maximum binary `fid` file size in bytes. Defaults to 64 MiB.
#'
#' @return A validated `measure_record` with an attached
#'   [measure_parser_declaration()] (inspect via [measure_parser()]).
#'
#' @examples
#' fid_dir <- system.file("extdata", "aspirin-bruker-1h", package = "measure")
#' rec <- measure_read_bruker_fid(
#'   fid_dir,
#'   sample_id = "aspirin",
#'   injection_id = "scan-01",
#'   channel_id = "1h-fid",
#'   source_id = "bruker-aspirin"
#' )
#' rec
#' measure_parser(rec)
#'
#' @seealso [measure_read_bruker_acqus()], [measure_process_nmr_fid()],
#'   [measure_parser()]
#' @export
measure_read_bruker_fid <- function(
  path,
  sample_id,
  injection_id,
  channel_id = "nmr-fid",
  source_id,
  curve_id = channel_id,
  max_bytes = 64 * 1024^2
) {
  call <- rlang::current_env()
  ids <- list(
    sample_id = sample_id,
    injection_id = injection_id,
    channel_id = channel_id,
    curve_id = curve_id,
    source_id = source_id
  )
  for (field in names(ids)) {
    id <- ids[[field]]
    if (!rlang::is_string(id) || !is.null(dim(id)) || !nzchar(trimws(id))) {
      cli::cli_abort(
        "{.arg {field}} must be a single, nonblank character ID.",
        call = call
      )
    }
  }
  if (!rlang::is_string(path) || !dir.exists(path)) {
    cli::cli_abort(
      "{.arg path} must be an existing Bruker 1D experiment directory containing {.file acqus} and {.file fid}.",
      call = call
    )
  }

  fid_path <- file.path(path, "fid")
  ser_path <- file.path(path, "ser")
  if (!file.exists(fid_path)) {
    if (file.exists(ser_path)) {
      cli::cli_abort(
        "Found 2D Bruker {.file ser} file without 1D {.file fid}; {.fn measure_read_bruker_fid} supports 1D FIDs only.",
        call = call
      )
    }
    cli::cli_abort(
      "Bruker experiment directory {.path {path}} does not contain a {.file fid} binary file.",
      call = call
    )
  }

  acqus <- measure_read_bruker_acqus(path)
  fid_bytes <- .record_read_raw(fid_path, max_bytes)
  fid_sha256 <- digest::digest(fid_bytes, algo = "sha256", serialize = FALSE)

  endian <- if (identical(acqus$bytorda, 1L)) "big" else "little"
  word_size <- if (identical(acqus$dtypa, 2L)) 8L else 4L
  what_type <- if (identical(acqus$dtypa, 2L)) "numeric" else "integer"

  expected_bytes <- as.numeric(acqus$td) * word_size
  if (length(fid_bytes) < expected_bytes) {
    cli::cli_abort(
      "Bruker {.file fid} has {length(fid_bytes)} byte{?s}, fewer than the {expected_bytes} byte{?s} required by {.field $TD} = {acqus$td} ({word_size} bytes/word).",
      call = call
    )
  }

  raw_vals <- readBin(
    fid_bytes[seq_len(as.integer(expected_bytes))],
    what = what_type,
    n = acqus$td,
    size = word_size,
    endian = endian
  )
  raw_vals <- as.numeric(raw_vals)
  idx_real <- seq.int(1L, acqus$td, by = 2L)
  idx_imag <- seq.int(2L, acqus$td, by = 2L)
  fid_real <- raw_vals[idx_real]
  fid_imag <- raw_vals[idx_imag]
  time_s <- (seq_len(acqus$n_complex) - 1) * acqus$dwell_s

  real_ch <- paste0(channel_id, "-real")
  imag_ch <- paste0(channel_id, "-imag")
  fid_source_id <- paste0(source_id, "-fid")
  acqus_source_id <- paste0(source_id, "-acqus")

  rec <- measure_record(
    samples = tibble::tibble(sample_id = sample_id),
    injections = tibble::tibble(
      injection_id = injection_id,
      sample_id = sample_id
    ),
    channels = tibble::tibble(
      channel_id = c(real_ch, imag_ch),
      channel_name = c(
        paste0(acqus$nucleus %||% "NMR", " FID (real)"),
        paste0(acqus$nucleus %||% "NMR", " FID (imaginary)")
      )
    ),
    curves = tibble::tibble(
      curve_id = c(paste0(curve_id, "-real"), paste0(curve_id, "-imag")),
      injection_id = c(injection_id, injection_id),
      channel_id = c(real_ch, imag_ch),
      source_id = c(fid_source_id, fid_source_id),
      axis_name = c("acquisition_time", "acquisition_time"),
      axis_unit = c("s", "s"),
      value_name = c("fid_real", "fid_imag"),
      value_unit = c("arbitrary", "arbitrary"),
      .measures = list(
        new_measure_tbl(time_s, fid_real),
        new_measure_tbl(time_s, fid_imag)
      ),
      .source_rows = list(seq_len(acqus$n_complex), seq_len(acqus$n_complex))
    ),
    sources = tibble::tibble(
      source_id = c(fid_source_id, acqus_source_id),
      source_name = c("fid", "acqus"),
      source_sha256 = c(fid_sha256, acqus$acqus_sha256)
    )
  )

  pkg_ver <- tryCatch(
    as.character(utils::packageVersion("measure")),
    error = function(e) "0.0.0.dev"
  )
  decl <- measure_parser_declaration(
    parser_name = "measure-bruker-1d-fid",
    parser_version = pkg_ver,
    source_format = "Bruker 1D binary FID (acqus + fid)",
    instrument_family = "Bruker TopSpin / Avance",
    profile = "measure-record",
    source_digests = stats::setNames(
      c(fid_sha256, acqus$acqus_sha256),
      c(fid_source_id, acqus_source_id)
    ),
    omitted_fields = c(
      "pulseprogram",
      "audita.txt",
      "shimvalues",
      "pdata/*",
      "non-core acqus hardware arrays"
    ),
    assumptions = c(
      sprintf(
        "Decoded Bruker binary FID with BYTORDA=%d (%s-endian), DTYPA=%d (%s)",
        acqus$bytorda,
        endian,
        acqus$dtypa,
        what_type
      ),
      sprintf(
        "Time axis constructed as (k - 1) / SW_h with SW_h=%.6f Hz (dwell=%.9g s)",
        acqus$sw_hz,
        acqus$dwell_s
      ),
      sprintf(
        "Preserved raw time-domain FID without removing digital filter (DECIM=%s, DSPFVS=%s, GRPDLY=%s)",
        if (is.na(acqus$decim)) "NA" else acqus$decim,
        if (is.na(acqus$dspfvs)) "NA" else acqus$dspfvs,
        if (is.na(acqus$grpdly)) "NA" else format(acqus$grpdly)
      ),
      sprintf(
        "Acquisition context: nucleus=%s, solvent=%s, SFO1=%.6f MHz, BF1=%.6f MHz, O1=%.3f Hz, PULPROG=%s",
        acqus$nucleus %||% "unknown",
        acqus$solvent %||% "unknown",
        acqus$sfo1_mhz,
        acqus$bf1_mhz,
        acqus$o1_hz,
        acqus$pulprog %||% "unknown"
      )
    )
  )
  measure_set_parser(rec, decl)
}

# --- Pure-R Bruker digital filter, FFT, phasing, and replayable processing ----

.bruker_resolve_grpdly <- function(
  acqus,
  grpdly = NULL,
  call = rlang::caller_env()
) {
  if (!is.null(grpdly)) {
    if (
      !is.numeric(grpdly) ||
        length(grpdly) != 1L ||
        !is.finite(grpdly) ||
        grpdly < 0
    ) {
      cli::cli_abort(
        "{.arg grpdly} must be a single nonnegative finite number.",
        call = call
      )
    }
    return(list(grpdly = as.numeric(grpdly), source = "explicit_override"))
  }
  if (!is.na(acqus$grpdly) && is.finite(acqus$grpdly) && acqus$grpdly > 0) {
    return(list(grpdly = as.numeric(acqus$grpdly), source = "acqus_grpdly"))
  }
  if (!is.na(acqus$dspfvs) && acqus$dspfvs >= 14L) {
    return(list(grpdly = 0, source = "dspfvs_ge_14"))
  }
  if (!is.na(acqus$dspfvs) && !is.na(acqus$decim)) {
    tbl <- .bruker_dsp_table[[as.character(acqus$dspfvs)]]
    if (!is.null(tbl) && as.character(acqus$decim) %in% names(tbl)) {
      return(list(
        grpdly = unname(tbl[[as.character(acqus$decim)]]),
        source = sprintf("dsp_table_v%d_decim%d", acqus$dspfvs, acqus$decim)
      ))
    }
  }
  cli::cli_warn(
    c(
      "Could not determine Bruker digital-filter group delay from {.field GRPDLY}, {.field DSPFVS}, and {.field DECIM}.",
      "i" = "Proceeding with group delay = 0; spectrum may exhibit first-order phase roll if digitally filtered."
    )
  )
  list(grpdly = 0, source = "missing_fallback_zero")
}

.nmr_remove_bruker_digital_filter <- function(
  fid_complex,
  grpdly,
  truncate_grpdly = TRUE
) {
  if (!is.finite(grpdly) || grpdly <= 0) {
    return(list(fid = fid_complex, phase_applied = 0, skipped = 0L))
  }
  phase <- if (isTRUE(truncate_grpdly)) floor(grpdly) else grpdly
  n <- length(fid_complex)
  skip <- as.integer(floor(phase + 2))
  if (skip >= n) {
    cli::cli_abort(
      "Digital-filter skip ({skip} points) exceeds FID length ({n} complex points)."
    )
  }
  add <- as.integer(max(skip - 6L, 0L))

  # Equivalent to nmrglue.proc_base.fsh2(data, phase):
  # fft_positive(exp(+2i * pi * phase * k / n) * ifft_positive(data))
  # where ifft_positive = fft(x) / n and fft_positive = fft(x, inverse = TRUE)
  k <- seq.int(0L, n - 1L)
  freq <- stats::fft(fid_complex) / n
  shifted <- stats::fft(freq * exp(2i * pi * phase * k / n), inverse = TRUE)

  if (add > 0L) {
    tail_rev <- rev(shifted[(n - add + 1L):n])
    shifted[seq_len(add)] <- shifted[seq_len(add)] + tail_rev
  }
  trimmed <- shifted[seq_len(n - skip)]
  list(fid = trimmed, phase_applied = phase, skipped = skip)
}

.nmr_apply_window <- function(
  fid_complex,
  sw_hz,
  window,
  lb_hz,
  gb,
  ssb,
  time_offset_pts = 0
) {
  n <- length(fid_complex)
  t_s <- (seq_len(n) - 1 + time_offset_pts) / sw_hz
  aq_s <- (n - 1 + time_offset_pts) / sw_hz
  w <- switch(
    window,
    none = rep(1, n),
    exponential = exp(-pi * lb_hz * t_s),
    gaussian = {
      # Lorentz-to-Gauss window: exp(-pi * lb_hz * t - (t / (gb * aq))^2)
      if (gb <= 0) {
        exp(-pi * lb_hz * t_s)
      } else {
        t_peak <- gb * aq_s
        exp(
          -pi *
            lb_hz *
            t_s -
            ((t_s - t_peak) / (0.6 * t_peak + 1e-12))^2 +
            (1 / 0.6)^2
        )
      }
    },
    sine_bell = {
      shift <- if (ssb <= 1) 0 else pi / ssb
      sin(shift + (pi - shift) * (seq_len(n) - 1) / max(1, n - 1))
    }
  )
  fid_complex * w
}

.nmr_poly_robust_baseline <- function(
  x,
  y,
  degree = 3L,
  max_iter = 12L,
  sigma_clip = 2.5
) {
  n <- length(y)
  deg <- as.integer(min(max(1L, degree), max(1L, n - 2L)))
  # Scale x to [-1, 1] for numerically well-conditioned polynomial basis
  xr <- range(x, na.rm = TRUE)
  span <- xr[2L] - xr[1L]
  u <- if (span > 0) 2 * (x - xr[1L]) / span - 1 else rep(0, n)
  X <- stats::poly(u, degree = deg, raw = TRUE)
  X <- cbind(1, X)

  keep <- rep(TRUE, n)
  baseline <- rep(0, n)
  for (iter in seq_len(max_iter)) {
    if (sum(keep) <= deg + 2L) {
      break
    }
    fit <- stats::lm.fit(X[keep, , drop = FALSE], y[keep])
    coef <- fit$coefficients
    coef[is.na(coef)] <- 0
    baseline <- as.numeric(X %*% coef)
    resid <- y - baseline
    r_keep <- resid[keep]
    med <- stats::median(r_keep)
    mad_val <- stats::mad(r_keep, center = med, constant = 1.4826)
    if (!is.finite(mad_val) || mad_val <= 0) {
      break
    }
    # Clip positive peaks aggressively while preserving symmetric baseline noise
    new_keep <- (resid - med) <= sigma_clip * mad_val &
      (med - resid) <= 4.0 * sigma_clip * mad_val
    if (sum(new_keep) <= deg + 2L) {
      break
    }
    if (identical(new_keep, keep)) {
      break
    }
    keep <- new_keep
  }
  baseline
}

.nmr_apply_phase <- function(spec_complex, ph0_deg, ph1_deg, pivot_frac = 0) {
  n <- length(spec_complex)
  frac <- (seq_len(n) - 1) / n - pivot_frac
  angle <- (ph0_deg + ph1_deg * frac) * pi / 180
  spec_complex * exp(1i * angle)
}

.nmr_autophase_acme <- function(spec_complex) {
  # Deterministic minimum-entropy + negative-area penalty auto-phasing (ACME-style)
  n <- length(spec_complex)
  # Coarse-grid search over ph0 (every 15 deg) with ph1 = 0 to avoid local minima
  frac <- (seq_len(n) - 1) / n
  # Subsample if very large for fast deterministic coarse initialization
  idx <- if (n > 8192L) {
    unique(as.integer(round(seq(1, n, length.out = 8192L))))
  } else {
    seq_len(n)
  }
  s_sub <- spec_complex[idx]
  f_sub <- frac[idx]
  scale_s <- max(Mod(s_sub), 1e-12)
  s_norm <- s_sub / scale_s

  obj <- function(par) {
    ph0 <- par[1L]
    ph1 <- par[2L]
    re <- Re(s_norm * exp(1i * (ph0 + ph1 * f_sub) * pi / 180))
    # First-derivative normalized entropy + strong negative-wing penalty
    d1 <- abs(diff(re))
    d1_sum <- sum(d1)
    if (!is.finite(d1_sum) || d1_sum <= 0) {
      return(1e6)
    }
    h <- d1 / d1_sum
    nz <- h > 0
    entropy <- -sum(h[nz] * log(h[nz]))
    neg <- re[re < 0]
    penalty <- 1e3 * sum(neg * neg)
    entropy + penalty
  }

  grid_ph0 <- seq(-180, 165, by = 15)
  grid_vals <- vapply(grid_ph0, function(p0) obj(c(p0, 0)), numeric(1L))
  best_p0 <- grid_ph0[which.min(grid_vals)]

  opt <- stats::optim(
    par = c(best_p0, 0),
    fn = obj,
    method = "Nelder-Mead",
    control = list(maxit = 400L, reltol = 1e-7)
  )
  p0 <- ((opt$par[1L] + 180) %% 360) - 180
  p1 <- opt$par[2L]

  # Polarity check: ensure dominant absorption signal is positive
  phased <- .nmr_apply_phase(spec_complex, p0, p1, pivot_frac = 0)
  re_full <- Re(phased)
  if (max(-re_full) > max(re_full)) {
    p0 <- ((p0 + 360) %% 360) - 180
    phased <- .nmr_apply_phase(spec_complex, p0, p1, pivot_frac = 0)
  }
  list(spec = phased, ph0_deg = p0, ph1_deg = p1)
}

#' Replayably process a raw 1D complex NMR FID into a referenced spectrum
#'
#' Transforms a time-domain complex 1D FID stored in a [measure_record()] (for
#' example from [measure_read_bruker_fid()]) into a referenced frequency-domain
#' spectrum through explicit, deterministic processing steps: Bruker
#' digital-filter group-delay removal, apodization windowing, zero filling,
#' complex FFT with frequency/ppm axis calibration, 0th- and 1st-order phase
#' correction (automatic or manual analyst override with optional pivot),
#' optional baseline correction, and chemical-shift referencing.
#'
#' Every processing decision is returned in `$decisions` and `$provenance`
#' together with a deterministic `decision_sha256` digest so changing a phase
#' angle, line broadening, or referencing shift replays deterministically and
#' leaves an auditable record.
#'
#' @param record A `measure_record` containing real and imaginary 1D FID curves.
#' @param acqus Either a `measure_bruker_acqus` object from
#'   [measure_read_bruker_acqus()] or a path to a Bruker `acqus` file /
#'   experiment directory.
#' @param remove_digital_filter Logical; if `TRUE` (default), remove the Bruker
#'   digital-filter group delay prior to apodization and FFT.
#' @param digital_filter_method Digital-filter group-delay compensation
#'   strategy:
#'   - `"bruker_fsh"` (default): circular frequency-shift + FIR pre-echo
#'     foldback matching `nmrglue.bruker.remove_digital_filter()`.
#'   - `"exact_phase"`: strictly causal integer sample shift
#'     (`ceiling(grpdly)`, zero circular wraparound) paired with exact
#'     post-FFT analytical fractional linear phase correction
#'     \eqn{\exp(-i 2\pi \delta_t f_k / \mathrm{SW}_h)}, where
#'     \eqn{\delta_t = \lceil d \rceil - d \in [0, 1)}.
#' @param truncate_grpdly Logical; if `TRUE` (default), truncate `grpdly` to
#'   an integer before frequency-shifting when
#'   `digital_filter_method = "bruker_fsh"` (matches
#'   `nmrglue.bruker.remove_digital_filter`). Ignored by `"exact_phase"`, which
#'   always compensates the exact fractional group delay analytically.
#' @param grpdly Optional nonnegative numeric override for group delay in
#'   complex points.
#' @param first_point_scale Multiplicative scaling factor in `(0, 1]` applied
#'   to the first complex FID point (`t = 0`) prior to FFT. Defaults to `1` for
#'   compatibility with `nmrglue.proc_base.fft()`; set to `0.5` for exact
#'   causal trapezoidal FT quadrature that eliminates the constant
#'   \eqn{+\frac{1}{2} s[0]} DC baseline offset.
#' @param window Apodization window: `"exponential"` (default), `"gaussian"`,
#'   `"sine_bell"`, or `"none"`.
#' @param lb_hz Exponential/Gaussian line broadening in Hz. Defaults to `0.3`.
#' @param gb Gaussian maximum position as a fraction of acquisition time
#'   (used when `window = "gaussian"`). Defaults to `0`.
#' @param ssb Sine-bell shift parameter (`>= 1`, used when
#'   `window = "sine_bell"`). Defaults to `2` (cosine-bell).
#' @param zf_size Optional target FFT size in complex points (must be `>=`
#'   post-filter FID length). Defaults to the next power of 2 at least twice
#'   the FID length.
#' @param phase_method Phase correction mode: `"auto"` (default, deterministic
#'   ACME-style minimum-entropy phasing), `"manual"` (explicit `ph0`/`ph1`
#'   analyst overrides), or `"none"` (unphased; emits warning).
#' @param ph0 Zero-order phase correction in degrees (required when
#'   `phase_method = "manual"`).
#' @param ph1 First-order phase correction in degrees across the full spectral
#'   width (defaults to `0` when `phase_method = "manual"`).
#' @param pivot_ppm Optional pivot chemical shift in ppm around which `ph1`
#'   rotates (defaults to the left/downfield edge `ppm[1]`, matching
#'   `nmrglue.proc_base.ps()`).
#' @param baseline_method Post-FFT baseline correction: `"none"` (default),
#'   `"median"` (subtract edge-region median), `"polynomial"` (subtract linear
#'   fit across the outer 5% spectral margins), `"poly_robust"` (iteratively
#'   sigma-clipped polynomial fit to signal-free baseline regions), or
#'   `"arpls"` (asymmetrically reweighted penalized least squares).
#' @param baseline_lambda Smoothness parameter passed to arPLS when
#'   `baseline_method = "arpls"`. Defaults to `1e6`.
#' @param baseline_poly_degree Polynomial degree (`>= 1`) used when
#'   `baseline_method = "poly_robust"`. Defaults to `3L`.
#' @param reference_shift_ppm Explicit additive chemical-shift offset in ppm
#'   applied to the calibrated axis (`ppm + reference_shift_ppm`). Defaults to
#'   `0`.
#' @param reference_observed_ppm,reference_target_ppm Optional pair of
#'   observed and target chemical shifts in ppm (e.g., observed CHCl3 peak and
#'   `7.26`). When both are supplied, `reference_shift_ppm` is computed as
#'   `reference_target_ppm - reference_observed_ppm`.
#' @param real_channel_id,imag_channel_id Optional channel IDs in `record` for
#'   the real and imaginary FID curves. Auto-detected from `*-real` / `*-imag`
#'   channel suffixes when `NULL`.
#' @param output_channel_id Channel ID for the resulting real frequency-domain
#'   spectrum. Defaults to `"1h-spectrum"`.
#' @param output_curve_id Curve ID for the resulting real frequency-domain
#'   spectrum. Defaults to `output_channel_id`.
#'
#' @return An S3 list of class `measure_nmr_fid_result` containing:
#'   - `record`: validated `measure_record` holding the processed real and
#'     imaginary frequency-domain spectra, input source SHA-256 digests, and
#'     attached `measure_parser_declaration`.
#'   - `spectrum`: `measure_tbl` (`location` in ppm, `value` real intensity).
#'   - `acqus`: parsed `measure_bruker_acqus` parameters.
#'   - `decisions`: named list of all applied processing parameters and quality
#'     metrics.
#'   - `provenance`: tibble of ordered processing stages and parameters.
#'   - `decision_sha256`: deterministic SHA-256 digest of `$decisions`.
#'
#' @examples
#' fid_dir <- system.file("extdata", "aspirin-bruker-1h", package = "measure")
#' raw_rec <- measure_read_bruker_fid(
#'   fid_dir,
#'   sample_id = "aspirin",
#'   injection_id = "scan-01",
#'   channel_id = "1h-fid",
#'   source_id = "bruker-aspirin"
#' )
#' res <- measure_process_nmr_fid(raw_rec, acqus = fid_dir, zf_size = 32768L)
#' res
#'
#' @seealso [measure_read_bruker_fid()], [measure_read_bruker_acqus()]
#' @export
measure_process_nmr_fid <- function(
  record,
  acqus,
  remove_digital_filter = TRUE,
  digital_filter_method = c("bruker_fsh", "exact_phase"),
  truncate_grpdly = TRUE,
  grpdly = NULL,
  first_point_scale = 1,
  window = c("exponential", "gaussian", "sine_bell", "none"),
  lb_hz = 0.3,
  gb = 0,
  ssb = 2,
  zf_size = NULL,
  phase_method = c("auto", "manual", "none"),
  ph0 = NULL,
  ph1 = NULL,
  pivot_ppm = NULL,
  baseline_method = c("none", "median", "polynomial", "poly_robust", "arpls"),
  baseline_lambda = 1e6,
  baseline_poly_degree = 3L,
  reference_shift_ppm = 0,
  reference_observed_ppm = NULL,
  reference_target_ppm = NULL,
  real_channel_id = NULL,
  imag_channel_id = NULL,
  output_channel_id = "1h-spectrum",
  output_curve_id = output_channel_id
) {
  call <- rlang::current_env()
  validate_measure_record(record)
  digital_filter_method <- rlang::arg_match(
    digital_filter_method,
    error_call = call
  )
  window <- rlang::arg_match(window, error_call = call)
  phase_method <- rlang::arg_match(phase_method, error_call = call)
  baseline_method <- rlang::arg_match(baseline_method, error_call = call)

  if (!inherits(acqus, "measure_bruker_acqus")) {
    acqus <- measure_read_bruker_acqus(acqus)
  }
  if (
    !is.numeric(first_point_scale) ||
      length(first_point_scale) != 1L ||
      !is.finite(first_point_scale) ||
      first_point_scale <= 0 ||
      first_point_scale > 1
  ) {
    cli::cli_abort(
      "{.arg first_point_scale} must be a single finite number in (0, 1].",
      call = call
    )
  }
  if (
    !is.numeric(baseline_lambda) ||
      length(baseline_lambda) != 1L ||
      !is.finite(baseline_lambda) ||
      baseline_lambda <= 0
  ) {
    cli::cli_abort(
      "{.arg baseline_lambda} must be a single positive finite number.",
      call = call
    )
  }
  if (
    !is.numeric(baseline_poly_degree) ||
      length(baseline_poly_degree) != 1L ||
      !is.finite(baseline_poly_degree) ||
      baseline_poly_degree < 1 ||
      baseline_poly_degree != trunc(baseline_poly_degree)
  ) {
    cli::cli_abort(
      "{.arg baseline_poly_degree} must be a positive whole number.",
      call = call
    )
  }
  baseline_poly_degree <- as.integer(baseline_poly_degree)
  if (
    !is.numeric(lb_hz) || length(lb_hz) != 1L || !is.finite(lb_hz) || lb_hz < 0
  ) {
    cli::cli_abort(
      "{.arg lb_hz} must be a single nonnegative finite number.",
      call = call
    )
  }

  # Resolve real and imaginary FID curves from record
  ch_ids <- record$curves$channel_id
  if (is.null(real_channel_id)) {
    real_matches <- ch_ids[endsWith(ch_ids, "-real")]
    if (length(real_matches) != 1L) {
      cli::cli_abort(
        "Could not uniquely identify a real FID channel; supply {.arg real_channel_id} explicitly.",
        call = call
      )
    }
    real_channel_id <- real_matches[1L]
  }
  if (is.null(imag_channel_id)) {
    imag_matches <- ch_ids[endsWith(ch_ids, "-imag")]
    if (length(imag_matches) != 1L) {
      cli::cli_abort(
        "Could not uniquely identify an imaginary FID channel; supply {.arg imag_channel_id} explicitly.",
        call = call
      )
    }
    imag_channel_id <- imag_matches[1L]
  }

  i_re <- which(record$curves$channel_id == real_channel_id)
  i_im <- which(record$curves$channel_id == imag_channel_id)
  if (length(i_re) != 1L || length(i_im) != 1L) {
    cli::cli_abort(
      "Expected exactly one curve for {.arg real_channel_id} and {.arg imag_channel_id}.",
      call = call
    )
  }
  if (
    !identical(
      record$curves$injection_id[i_re],
      record$curves$injection_id[i_im]
    )
  ) {
    cli::cli_abort(
      "Real and imaginary FID curves must belong to the same {.field injection_id}.",
      call = call
    )
  }
  tbl_re <- record$curves$.measures[[i_re]]
  tbl_im <- record$curves$.measures[[i_im]]
  if (nrow(tbl_re) != nrow(tbl_im) || nrow(tbl_re) < 8L) {
    cli::cli_abort(
      "Real and imaginary FID curves must have equal length (>= 8 complex points).",
      call = call
    )
  }
  if (!isTRUE(all.equal(tbl_re$location, tbl_im$location, tolerance = 1e-12))) {
    cli::cli_abort(
      "Real and imaginary FID curves must share matching acquisition-time coordinates.",
      call = call
    )
  }
  time_grid <- as.numeric(tbl_re$location)
  if (!all(is.finite(time_grid))) {
    cli::cli_abort(
      "Acquisition-time coordinates must be finite.",
      call = call
    )
  }
  dt_vec <- diff(time_grid)
  expected_dt <- 1 / acqus$sw_hz
  if (any(dt_vec <= 0)) {
    cli::cli_abort(
      "Acquisition-time coordinates must be strictly increasing.",
      call = call
    )
  }
  if (max(abs(dt_vec - expected_dt)) > max(1e-9, 1e-3 * expected_dt)) {
    cli::cli_abort(
      "Acquisition-time grid spacing must be uniform and match the acquisition dwell time (1 / sw_hz = {signif(expected_dt, 6)} s).",
      call = call
    )
  }
  if (anyNA(tbl_re$value) || anyNA(tbl_im$value)) {
    cli::cli_abort(
      "Complex FID curves must not contain missing values.",
      call = call
    )
  }

  fid_complex <- complex(real = tbl_re$value, imaginary = tbl_im$value)
  n_raw <- length(fid_complex)

  # 1. Digital-filter group-delay removal
  gd_info <- .bruker_resolve_grpdly(acqus, grpdly = grpdly, call = call)
  fractional_time_offset_pts <- 0
  if (isTRUE(remove_digital_filter)) {
    if (identical(digital_filter_method, "exact_phase")) {
      if (is.finite(gd_info$grpdly) && gd_info$grpdly > 0) {
        d_ceil <- as.integer(ceiling(gd_info$grpdly))
        if (d_ceil >= n_raw) {
          cli::cli_abort(
            "Digital-filter skip ({d_ceil} points) exceeds FID length ({n_raw} complex points).",
            call = call
          )
        }
        fid_work <- fid_complex[(d_ceil + 1L):n_raw]
        fractional_time_offset_pts <- d_ceil - gd_info$grpdly
        grpdly_applied <- gd_info$grpdly
        grpdly_skipped <- d_ceil
      } else {
        fid_work <- fid_complex
        grpdly_applied <- 0
        grpdly_skipped <- 0L
      }
    } else {
      df_out <- .nmr_remove_bruker_digital_filter(
        fid_complex,
        grpdly = gd_info$grpdly,
        truncate_grpdly = truncate_grpdly
      )
      fid_work <- df_out$fid
      grpdly_applied <- df_out$phase_applied
      grpdly_skipped <- df_out$skipped
    }
  } else {
    if (gd_info$grpdly > 0) {
      cli::cli_warn(
        c(
          "Bruker digital-filter removal is disabled while group delay is {format(gd_info$grpdly)} points.",
          "i" = "Expect severe first-order phase roll across the frequency-domain spectrum."
        )
      )
    }
    fid_work <- fid_complex
    grpdly_applied <- 0
    grpdly_skipped <- 0L
  }

  # Truncated-FID diagnostic: ratio of tail RMS (last 5%) to head RMS (first 5%)
  n_work <- length(fid_work)
  if (n_work < 4L) {
    cli::cli_abort(
      "Post-filter FID has only {n_work} complex point(s); at least 4 points are required after digital-filter removal.",
      call = call
    )
  }
  k_edge <- min(n_work, max(4L, as.integer(floor(0.05 * n_work))))
  head_rms <- sqrt(mean(Mod(fid_work[seq_len(k_edge)])^2))
  tail_rms <- sqrt(mean(Mod(fid_work[(n_work - k_edge + 1L):n_work])^2))
  truncation_ratio <- if (head_rms > 0) tail_rms / head_rms else 0
  if (truncation_ratio > 0.05) {
    cli::cli_warn(
      c(
        "FID tail amplitude is {sprintf('%.1f%%', 100 * truncation_ratio)} of initial amplitude (truncated FID).",
        "i" = "Apply exponential or sine-bell apodization to suppress sinc truncation wiggles."
      )
    )
  }

  # 2. Apodization window & optional causal first-point scaling
  fid_win <- .nmr_apply_window(
    fid_work,
    acqus$sw_hz,
    window,
    lb_hz,
    gb,
    ssb,
    time_offset_pts = fractional_time_offset_pts
  )
  if (first_point_scale != 1) {
    fid_win[1L] <- fid_win[1L] * first_point_scale
  }

  # 3. Zero-filling
  if (is.null(zf_size)) {
    zf_size <- as.integer(2^ceiling(log2(max(2L * n_work, 16L))))
  } else {
    if (
      !is.numeric(zf_size) ||
        length(zf_size) != 1L ||
        !is.finite(zf_size) ||
        zf_size < n_work
    ) {
      cli::cli_abort(
        "{.arg zf_size} must be an integer >= post-filter FID length ({n_work}).",
        call = call
      )
    }
    zf_size <- as.integer(zf_size)
  }
  if (zf_size > n_work) {
    fid_zf <- c(fid_win, rep(0 + 0i, zf_size - n_work))
  } else {
    fid_zf <- fid_win
  }

  # 4. Complex FFT + exact fractional delay phase + fftshift + Bruker reverse
  fft_raw <- stats::fft(fid_zf)
  split <- as.integer(ceiling(zf_size / 2))
  idx_k <- seq.int(0L, zf_size - 1L)
  freq_raw_hz <- ifelse(idx_k < split, idx_k, idx_k - zf_size) *
    (acqus$sw_hz / zf_size)
  if (fractional_time_offset_pts != 0) {
    fft_raw <- fft_raw *
      exp(-2i * pi * fractional_time_offset_pts * freq_raw_hz / acqus$sw_hz)
  }
  fft_shifted <- c(fft_raw[(split + 1L):zf_size], fft_raw[seq_len(split)])
  spec_unphased <- rev(fft_shifted)

  # Exact Bruker ppm axis derived from the actual reordered FFT frequency bins
  # (matches np.fft.fftshift(np.fft.fftfreq(zf_size, d = 1 / sw_hz))[::-1] for
  # both even and odd FFT sizes so DC/zero-frequency lands at exact center_ppm).
  center_ppm <- (acqus$sfo1_mhz - acqus$bf1_mhz) / acqus$bf1_mhz * 1e6
  sw_ppm <- acqus$sw_hz / acqus$bf1_mhz
  freq_shifted_hz <- c(
    freq_raw_hz[(split + 1L):zf_size],
    freq_raw_hz[seq_len(split)]
  )
  ppm_raw <- center_ppm + rev(freq_shifted_hz) / acqus$bf1_mhz

  # 5. Phase correction (auto, manual override, or none)
  pivot_frac <- 0
  if (!is.null(pivot_ppm)) {
    if (
      !is.numeric(pivot_ppm) || length(pivot_ppm) != 1L || !is.finite(pivot_ppm)
    ) {
      cli::cli_abort(
        "{.arg pivot_ppm} must be a single finite number.",
        call = call
      )
    }
    pivot_frac <- (ppm_raw[1L] - pivot_ppm) / sw_ppm
  }

  if (phase_method == "auto") {
    ph_out <- .nmr_autophase_acme(spec_unphased)
    spec_phased <- ph_out$spec
    ph0_applied <- ph_out$ph0_deg
    ph1_applied <- ph_out$ph1_deg
    pivot_applied <- ppm_raw[1L]
  } else if (phase_method == "manual") {
    if (
      is.null(ph0) || !is.numeric(ph0) || length(ph0) != 1L || !is.finite(ph0)
    ) {
      cli::cli_abort(
        "{.arg ph0} must be a single finite angle in degrees when {.code phase_method = 'manual'}.",
        call = call
      )
    }
    if (is.null(ph1)) {
      ph1 <- 0
    }
    if (!is.numeric(ph1) || length(ph1) != 1L || !is.finite(ph1)) {
      cli::cli_abort(
        "{.arg ph1} must be a single finite angle in degrees.",
        call = call
      )
    }
    spec_phased <- .nmr_apply_phase(
      spec_unphased,
      ph0,
      ph1,
      pivot_frac = pivot_frac
    )
    ph0_applied <- as.numeric(ph0)
    ph1_applied <- as.numeric(ph1)
    pivot_applied <- if (is.null(pivot_ppm)) {
      ppm_raw[1L]
    } else {
      as.numeric(pivot_ppm)
    }
  } else {
    cli::cli_warn(
      "Phase correction is disabled ({.code phase_method = 'none'}); frequency-domain lineshapes remain unphased."
    )
    spec_phased <- spec_unphased
    ph0_applied <- 0
    ph1_applied <- 0
    pivot_applied <- ppm_raw[1L]
  }

  re_vals <- Re(spec_phased)
  im_vals <- Im(spec_phased)

  # 6. Optional baseline correction on real spectrum
  if (baseline_method == "median") {
    m_edge <- min(
      max(2L, as.integer(floor(0.05 * zf_size))),
      as.integer(floor(zf_size / 2L))
    )
    edge_idx <- c(seq_len(m_edge), (zf_size - m_edge + 1L):zf_size)
    re_vals <- re_vals - stats::median(re_vals[edge_idx])
  } else if (baseline_method == "polynomial") {
    m_edge <- min(
      max(2L, as.integer(floor(0.05 * zf_size))),
      as.integer(floor(zf_size / 2L))
    )
    edge_idx <- c(seq_len(m_edge), (zf_size - m_edge + 1L):zf_size)
    fit <- stats::lm.fit(cbind(1, ppm_raw[edge_idx]), re_vals[edge_idx])
    re_vals <- re_vals - (fit$coefficients[1L] + fit$coefficients[2L] * ppm_raw)
  } else if (baseline_method == "poly_robust") {
    bl <- .nmr_poly_robust_baseline(
      ppm_raw,
      re_vals,
      degree = baseline_poly_degree
    )
    re_vals <- re_vals - bl
  } else if (baseline_method == "arpls") {
    bl <- .arpls_baseline(
      re_vals,
      lambda = baseline_lambda,
      max_iter = 50L,
      tol = 1e-3
    )
    re_vals <- re_vals - bl
  }

  # 7. Chemical-shift referencing
  if (!is.null(reference_observed_ppm) || !is.null(reference_target_ppm)) {
    if (
      is.null(reference_observed_ppm) ||
        is.null(reference_target_ppm) ||
        !is.numeric(reference_observed_ppm) ||
        !is.numeric(reference_target_ppm) ||
        length(reference_observed_ppm) != 1L ||
        length(reference_target_ppm) != 1L ||
        !is.finite(reference_observed_ppm) ||
        !is.finite(reference_target_ppm)
    ) {
      cli::cli_abort(
        "Supply both {.arg reference_observed_ppm} and {.arg reference_target_ppm} as single finite numbers.",
        call = call
      )
    }
    reference_shift_ppm <- as.numeric(reference_target_ppm) -
      as.numeric(reference_observed_ppm)
  }
  if (
    !is.numeric(reference_shift_ppm) ||
      length(reference_shift_ppm) != 1L ||
      !is.finite(reference_shift_ppm)
  ) {
    cli::cli_abort(
      "{.arg reference_shift_ppm} must be a single finite number.",
      call = call
    )
  }
  ppm_cal <- ppm_raw + reference_shift_ppm

  # Build processed measure_record preserving sample/injection/source digests and parser
  inj_id <- record$curves$injection_id[i_re]
  src_id <- record$curves$source_id[i_re]
  imag_out_ch <- paste0(output_channel_id, "-imag")
  out_rec <- measure_record(
    samples = record$samples,
    injections = record$injections,
    channels = tibble::tibble(
      channel_id = c(output_channel_id, imag_out_ch),
      channel_name = c(
        paste0(acqus$nucleus %||% "NMR", " 1D spectrum (real)"),
        paste0(acqus$nucleus %||% "NMR", " 1D spectrum (imaginary)")
      )
    ),
    curves = tibble::tibble(
      curve_id = c(output_curve_id, paste0(output_curve_id, "-imag")),
      injection_id = c(inj_id, inj_id),
      channel_id = c(output_channel_id, imag_out_ch),
      source_id = c(src_id, src_id),
      axis_name = c("chemical_shift", "chemical_shift"),
      axis_unit = c("ppm", "ppm"),
      value_name = c("intensity_real", "intensity_imag"),
      value_unit = c("arbitrary", "arbitrary"),
      .measures = list(
        new_measure_tbl(ppm_cal, re_vals),
        new_measure_tbl(ppm_cal, im_vals)
      )
    ),
    sources = record$sources
  )
  orig_parser <- measure_parser(record)
  if (!is.null(orig_parser)) {
    out_rec <- measure_set_parser(out_rec, orig_parser)
  }

  decisions <- list(
    acqus_sha256 = acqus$acqus_sha256,
    n_complex_raw = n_raw,
    remove_digital_filter = isTRUE(remove_digital_filter),
    digital_filter_method = digital_filter_method,
    truncate_grpdly = isTRUE(truncate_grpdly),
    grpdly_source = gd_info$source,
    grpdly_applied = grpdly_applied,
    grpdly_points_removed = grpdly_skipped,
    fractional_time_offset_pts = as.numeric(fractional_time_offset_pts),
    first_point_scale = as.numeric(first_point_scale),
    fid_truncation_ratio = as.numeric(truncation_ratio),
    window = window,
    lb_hz = lb_hz,
    gb = gb,
    ssb = ssb,
    zf_size = zf_size,
    phase_method = phase_method,
    ph0_deg = as.numeric(ph0_applied),
    ph1_deg = as.numeric(ph1_applied),
    pivot_ppm = as.numeric(pivot_applied),
    baseline_method = baseline_method,
    baseline_lambda = if (identical(baseline_method, "arpls")) {
      as.numeric(baseline_lambda)
    } else {
      NA_real_
    },
    baseline_poly_degree = if (identical(baseline_method, "poly_robust")) {
      baseline_poly_degree
    } else {
      NA_integer_
    },
    reference_shift_ppm = as.numeric(reference_shift_ppm)
  )
  decision_sha256 <- digest::digest(decisions, algo = "sha256")

  provenance <- tibble::tibble(
    step_order = seq_len(7L),
    stage = c(
      "digital_filter_removal",
      "apodization",
      "zero_filling",
      "fft_and_axis_calibration",
      "phase_correction",
      "baseline_correction",
      "chemical_shift_referencing"
    ),
    summary = c(
      sprintf(
        "remove=%s, method=%s, grpdly=%.4f (%s), skipped=%d pts",
        decisions$remove_digital_filter,
        decisions$digital_filter_method,
        decisions$grpdly_applied,
        decisions$grpdly_source,
        decisions$grpdly_points_removed
      ),
      sprintf(
        "window=%s, lb_hz=%.4g, first_point_scale=%.3g",
        decisions$window,
        decisions$lb_hz,
        decisions$first_point_scale
      ),
      sprintf(
        "zf_size=%d (from %d post-filter complex pts)",
        decisions$zf_size,
        n_work
      ),
      sprintf(
        "SFO1=%.6f MHz, BF1=%.6f MHz, SW=%.4f ppm (%.2f Hz)",
        acqus$sfo1_mhz,
        acqus$bf1_mhz,
        sw_ppm,
        acqus$sw_hz
      ),
      sprintf(
        "method=%s, ph0=%.4f deg, ph1=%.4f deg, pivot=%.4f ppm",
        decisions$phase_method,
        decisions$ph0_deg,
        decisions$ph1_deg,
        decisions$pivot_ppm
      ),
      sprintf("method=%s", decisions$baseline_method),
      sprintf("shift=%+.6f ppm", decisions$reference_shift_ppm)
    )
  )

  structure(
    list(
      record = out_rec,
      spectrum = out_rec$curves$.measures[[1L]],
      acqus = acqus,
      decisions = decisions,
      provenance = provenance,
      decision_sha256 = decision_sha256
    ),
    class = "measure_nmr_fid_result"
  )
}

#' @rdname measure_process_nmr_fid
#' @param x A `measure_nmr_fid_result` object.
#' @param ... Unused.
#' @export
print.measure_nmr_fid_result <- function(x, ...) {
  cat("<measure_nmr_fid_result>\n")
  cat(
    sprintf(
      "  Nucleus: %s | Solvent: %s | Points: %d (%.3f to %.3f ppm)\n",
      x$acqus$nucleus %||% "NA",
      x$acqus$solvent %||% "NA",
      nrow(x$spectrum),
      x$spectrum$location[1L],
      x$spectrum$location[nrow(x$spectrum)]
    )
  )
  cat(
    sprintf(
      "  Phase: %s (ph0=%.2f deg, ph1=%.2f deg) | Window: %s (lb=%.3g Hz)\n",
      x$decisions$phase_method,
      x$decisions$ph0_deg,
      x$decisions$ph1_deg,
      x$decisions$window,
      x$decisions$lb_hz
    )
  )
  cat("  Decision SHA-256: ", x$decision_sha256, "\n", sep = "")
  invisible(x)
}

#' @rdname measure_process_nmr_fid
#' @export
tidy.measure_nmr_fid_result <- function(x, ...) {
  x$provenance
}
