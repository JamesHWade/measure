#!/usr/bin/env Rscript

# Capture the installed measure mzML reader output (including MS/MS precursor
# metadata, indexedmzML, mixed polarities, and profile retention) for an
# independent Pyteomics oracle.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 2L || length(args) > 4L) {
  stop(
    "Usage: qualify_ms2.R INPUT.mzML CAPTURE.json [SCHEMA.xsd] [MEASURE_LIBRARY]",
    call. = FALSE
  )
}

input_path <- normalizePath(args[[1L]], winslash = "/", mustWork = TRUE)
capture_path <- normalizePath(args[[2L]], winslash = "/", mustWork = FALSE)
schema_path <- if (length(args) >= 3L && nzchar(args[[3L]])) {
  normalizePath(args[[3L]], winslash = "/", mustWork = TRUE)
} else {
  NULL
}
if (length(args) == 4L && nzchar(args[[4L]])) {
  package_library <- normalizePath(args[[4L]], winslash = "/", mustWork = TRUE)
  .libPaths(c(package_library, .libPaths()))
}

if (!requireNamespace("measure", quietly = TRUE)) {
  stop("The installed measure package is required.", call. = FALSE)
}
if (!requireNamespace("jsonlite", quietly = TRUE)) {
  stop("The jsonlite package is required.", call. = FALSE)
}

dir.create(dirname(capture_path), recursive = TRUE, showWarnings = FALSE)

run <- measure::measure_read_mzml(
  input_path,
  sample_id = "sample-ms2",
  injection_id = "inj-ms2",
  channel_id = "ms",
  stream_id = "ms-main",
  source_id = "input",
  schema = schema_path
)

# Round-trip through native acquisition bundle + MS metadata sidecar
bundle_dir <- file.path(
  tempdir(),
  paste0("ms2-qualify-", Sys.getpid(), "-", as.integer(runif(1, 1, 1e6)))
)
on.exit(unlink(bundle_dir, recursive = TRUE), add = TRUE)
measure::write_measure_acquisition(run, bundle_dir)
reloaded <- measure::read_measure_acquisition(bundle_dir)
stopifnot(identical(reloaded, run))
chk <- measure::check_measure_bundle(bundle_dir)
stopifnot(isTRUE(chk$valid))

json_double <- function(x) {
  if (is.na(x)) NULL else sprintf("%.17g", as.double(x))
}
json_doubles <- function(x) {
  I(unname(sprintf("%.17g", as.double(x))))
}
json_integers <- function(x) {
  I(as.integer(x))
}
opt_scalar <- function(x) {
  if (is.na(x)) NULL else x
}

scan_rows <- lapply(seq_len(nrow(run$scans)), function(i) {
  spectrum <- run$scans$.measures[[i]]
  list(
    scan_id = run$scans$scan_id[[i]],
    source_scan_id = run$scans$source_scan_id[[i]],
    scan_index = as.integer(run$scans$scan_index[[i]]),
    polarity = opt_scalar(run$scans$polarity[[i]]),
    ms_level = as.integer(run$scans$ms_level[[i]]),
    spectrum_type = opt_scalar(run$scans$spectrum_type[[i]]),
    retention_time = json_double(run$scans$retention_time[[i]]),
    source_rows = json_integers(run$scans$.source_rows[[i]]),
    mz = json_doubles(spectrum$location),
    intensity = json_doubles(spectrum$value)
  )
})

meta <- measure::measure_get_ms_metadata(run)
prec_rows <- if (!is.null(meta) && nrow(meta$precursors) > 0L) {
  lapply(seq_len(nrow(meta$precursors)), function(i) {
    r <- meta$precursors[i, , drop = FALSE]
    list(
      scan_id = r$scan_id[[1L]],
      precursor_index = as.integer(r$precursor_index[[1L]]),
      precursor_scan_id = opt_scalar(r$precursor_scan_id[[1L]]),
      selected_ion_mz = json_double(r$selected_ion_mz[[1L]]),
      selected_ion_intensity = json_double(r$selected_ion_intensity[[1L]]),
      selected_ion_charge = opt_scalar(r$selected_ion_charge[[1L]]),
      isolation_target_mz = json_double(r$isolation_target_mz[[1L]]),
      isolation_lower_offset = json_double(r$isolation_lower_offset[[1L]]),
      isolation_upper_offset = json_double(r$isolation_upper_offset[[1L]]),
      activation_method = opt_scalar(r$activation_method[[1L]]),
      collision_energy = json_double(r$collision_energy[[1L]]),
      collision_energy_unit = opt_scalar(r$collision_energy_unit[[1L]])
    )
  })
} else {
  list()
}

ctx_rows <- if (!is.null(meta) && nrow(meta$stream_context) > 0L) {
  lapply(seq_len(nrow(meta$stream_context)), function(i) {
    r <- meta$stream_context[i, , drop = FALSE]
    list(
      stream_id = r$stream_id[[1L]],
      ionization_mode = opt_scalar(r$ionization_mode[[1L]]),
      instrument_model = opt_scalar(r$instrument_model[[1L]]),
      analyzer = opt_scalar(r$analyzer[[1L]])
    )
  })
} else {
  list()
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
  stream_context = ctx_rows,
  precursors = prec_rows,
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
