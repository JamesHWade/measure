#!/usr/bin/env Rscript

# Capture the installed measure ANDI-MS NetCDF-3 reader output for an
# independent SciPy NetCDF-3 oracle.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 2L || length(args) > 3L) {
  stop(
    "Usage: qualify_gcms.R INPUT.CDF CAPTURE.json [MEASURE_LIBRARY]",
    call. = FALSE
  )
}

input_path <- normalizePath(args[[1L]], winslash = "/", mustWork = TRUE)
capture_path <- normalizePath(args[[2L]], winslash = "/", mustWork = FALSE)
if (length(args) == 3L && nzchar(args[[3L]])) {
  package_library <- normalizePath(args[[3L]], winslash = "/", mustWork = TRUE)
  .libPaths(c(package_library, .libPaths()))
}

if (!requireNamespace("measure", quietly = TRUE)) {
  stop("The installed measure package is required.", call. = FALSE)
}
if (!requireNamespace("jsonlite", quietly = TRUE)) {
  stop("The jsonlite package is required.", call. = FALSE)
}

dir.create(dirname(capture_path), recursive = TRUE, showWarnings = FALSE)

run <- measure::measure_read_andi_ms(
  input_path,
  sample_id = "gcms-sample",
  injection_id = "inj-gcms",
  channel_id = "gcms",
  stream_id = "ei-1",
  source_id = "cdf-input",
  technique = "gc-ms"
)

tic <- measure::measure_ms_trace(
  run,
  stream_id = "ei-1",
  polarity = "positive",
  ms_level = 1L
)
xic <- measure::measure_ms_trace(
  run,
  stream_id = "ei-1",
  polarity = "positive",
  ms_level = 1L,
  mz_range = c(72.5, 73.5)
)

# Round-trip small/medium runs cleanly through native bundle + sidecar
total_pts <- sum(vapply(run$scans$.measures, nrow, integer(1)))
if (total_pts <= 10000L) {
  bundle_dir <- file.path(
    tempdir(),
    paste0("gcms-qualify-", Sys.getpid(), "-", as.integer(runif(1, 1, 1e6)))
  )
  on.exit(unlink(bundle_dir, recursive = TRUE), add = TRUE)
  measure::write_measure_acquisition(run, bundle_dir)
  reloaded <- measure::read_measure_acquisition(bundle_dir)
  stopifnot(identical(reloaded, run))
  chk <- measure::check_measure_bundle(bundle_dir)
  stopifnot(isTRUE(chk$valid), isTRUE(chk$has_ms_metadata))
}

json_double <- function(x) {
  if (is.na(x)) NULL else sprintf("%.17g", as.double(x))
}
opt_scalar <- function(x) {
  if (is.na(x)) NULL else x
}

# Store exact per-scan SHA-256 digests of IEEE-754 little-endian float64 arrays
# alongside scalar summaries so large 3,000+ scan GC-MS files verify bit-exact
# in seconds without gigabyte JSON captures. Ordinary R NA_real_ values are
# normalized to canonical IEEE-754 quiet NaN bytes (0x7ff8000000000000) so R
# and Python hash missing intensities identically.
hash_f64 <- function(x) {
  vals <- as.double(x)
  if (length(vals) == 0L) {
    return(digest::digest(raw(), algo = "sha256", serialize = FALSE))
  }
  stopifnot(!any(is.nan(vals)))
  is_miss <- is.na(vals)
  raw <- writeBin(vals, raw(), size = 8L, endian = "little")
  if (any(is_miss)) {
    mat <- matrix(raw, nrow = 8L)
    mat[, is_miss] <- as.raw(c(
      0x00,
      0x00,
      0x00,
      0x00,
      0x00,
      0x00,
      0xf8,
      0x7f
    ))
    raw <- as.vector(mat)
  }
  digest::digest(raw, algo = "sha256", serialize = FALSE)
}

scan_rows <- lapply(seq_len(nrow(run$scans)), function(i) {
  spectrum <- run$scans$.measures[[i]]
  srows <- run$scans$.source_rows[[i]]
  list(
    scan_id = run$scans$scan_id[[i]],
    source_scan_id = opt_scalar(run$scans$source_scan_id[[i]]),
    scan_index = as.integer(run$scans$scan_index[[i]]),
    polarity = opt_scalar(run$scans$polarity[[i]]),
    ms_level = opt_scalar(run$scans$ms_level[[i]]),
    spectrum_type = opt_scalar(run$scans$spectrum_type[[i]]),
    retention_time = json_double(run$scans$retention_time[[i]]),
    point_count = as.integer(nrow(spectrum)),
    source_row_first = if (length(srows) > 0L) {
      as.integer(srows[[1L]])
    } else {
      NULL
    },
    source_row_last = if (length(srows) > 0L) {
      as.integer(srows[[length(srows)]])
    } else {
      NULL
    },
    mz_f64_sha256 = hash_f64(spectrum$location),
    intensity_f64_sha256 = hash_f64(spectrum$value),
    tic_value = json_double(tic$value[[i]]),
    tic_status = tic$status[[i]],
    xic73_value = json_double(xic$value[[i]]),
    xic73_status = xic$status[[i]],
    xic73_points = as.integer(xic$selected_points[[i]])
  )
})

meta <- measure::measure_get_ms_metadata(run)
ctx <- if (!is.null(meta) && nrow(meta$stream_context) == 1L) {
  list(
    technique = opt_scalar(meta$stream_context$technique[[1L]]),
    ionization_mode = opt_scalar(meta$stream_context$ionization_mode[[1L]]),
    instrument_model = opt_scalar(meta$stream_context$instrument_model[[1L]])
  )
} else {
  NULL
}

capture <- list(
  input = list(
    path = input_path,
    source_sha256 = run$record$sources$source_sha256[[1L]]
  ),
  stream = list(
    time_unit = run$streams$time_unit[[1L]],
    mz_unit = run$streams$mz_unit[[1L]],
    value_unit = opt_scalar(run$streams$value_unit[[1L]])
  ),
  stream_context = ctx,
  scans = scan_rows
)

jsonlite::write_json(
  capture,
  capture_path,
  auto_unbox = TRUE,
  digits = 17L,
  pretty = TRUE,
  null = "null"
)
cat("Wrote ", capture_path, "\n", sep = "")
