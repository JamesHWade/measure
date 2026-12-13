#!/usr/bin/env Rscript

# Capture the installed measure mzML reader output for an independent oracle.
# The capture contains decoded arrays and is deliberately written outside the
# repository by the documented command.  It is not a substitute for retaining
# the original mzML file.

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 2L || length(args) > 3L) {
  stop(
    "Usage: qualify.R INPUT.mzML CAPTURE.json [MEASURE_LIBRARY]",
    call. = FALSE
  )
}

input_path <- normalizePath(args[[1L]], winslash = "/", mustWork = TRUE)
capture_path <- normalizePath(
  args[[2L]],
  winslash = "/",
  mustWork = FALSE
)
if (length(args) == 3L) {
  package_library <- normalizePath(
    args[[3L]],
    winslash = "/",
    mustWork = TRUE
  )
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
  sample_id = "MM8",
  injection_id = "inj",
  channel_id = "ms",
  stream_id = "ms1",
  source_id = "file"
)
tic <- measure::measure_ms_trace(
  run,
  stream_id = "ms1",
  polarity = "positive",
  ms_level = 1L
)
xic <- measure::measure_ms_trace(
  run,
  stream_id = "ms1",
  polarity = "positive",
  ms_level = 1L,
  mz_range = c(216.087, 216.097)
)
target <- measure::measure_ms_targets(
  run,
  stream_id = "ms1",
  polarity = "positive",
  targets = tibble::tibble(
    candidate_id = "MM8-candidate",
    ion_id = "ion-216.092",
    mz = 216.092
  ),
  time_range = c(0.94, 1.02),
  tolerance = 0.005,
  tolerance_unit = "mz"
)

json_double <- function(x) {
  sprintf("%.17g", as.double(x))
}

json_doubles <- function(x) {
  I(unname(json_double(x)))
}

json_integers <- function(x) {
  I(as.integer(x))
}

trace_rows <- function(trace) {
  lapply(seq_len(nrow(trace)), function(i) {
    list(
      scan_id = trace$scan_id[[i]],
      scan_index = as.integer(trace$scan_index[[i]]),
      source_scan_id = trace$source_scan_id[[i]],
      retention_time = json_double(trace$retention_time[[i]]),
      value = json_double(trace$value[[i]]),
      status = trace$status[[i]],
      selected_points = as.integer(trace$selected_points[[i]]),
      point_indices = json_integers(trace$.point_indices[[i]])
    )
  })
}

scan_rows <- lapply(seq_len(nrow(run$scans)), function(i) {
  spectrum <- run$scans$.measures[[i]]
  list(
    scan_id = run$scans$scan_id[[i]],
    source_scan_id = run$scans$source_scan_id[[i]],
    scan_index = as.integer(run$scans$scan_index[[i]]),
    scan_status = run$scans$scan_status[[i]],
    polarity = run$scans$polarity[[i]],
    ms_level = as.integer(run$scans$ms_level[[i]]),
    spectrum_type = run$scans$spectrum_type[[i]],
    retention_time = json_double(run$scans$retention_time[[i]]),
    source_rows = json_integers(run$scans$.source_rows[[i]]),
    mz = json_doubles(spectrum$location),
    intensity = json_doubles(spectrum$value)
  )
})

stream <- run$streams[run$streams$stream_id == "ms1", , drop = FALSE]
source <- run$record$sources[
  run$record$sources$source_id == "file",
  ,
  drop = FALSE
]
if (nrow(stream) != 1L || nrow(source) != 1L) {
  stop(
    "The reader did not return the declared stream and source.",
    call. = FALSE
  )
}

target_summary <- target$summary[1L, , drop = FALSE]
target_evidence <- list(
  candidate_id = target_summary$candidate_id[[1L]],
  ion_id = target_summary$ion_id[[1L]],
  mz = json_double(target_summary$mz[[1L]]),
  mz_lower = json_double(target_summary$mz_lower[[1L]]),
  mz_upper = json_double(target_summary$mz_upper[[1L]]),
  time_range = c(0.94, 1.02),
  sampled_time_start = json_double(target_summary$sampled_time_start[[1L]]),
  sampled_time_end = json_double(target_summary$sampled_time_end[[1L]]),
  n_points = as.integer(target_summary$n_points[[1L]]),
  area = json_double(target_summary$area[[1L]]),
  apex_time = json_double(target_summary$apex_time[[1L]]),
  height = json_double(target_summary$height[[1L]]),
  status = target_summary$status[[1L]],
  evidence = target_summary$evidence[[1L]],
  saturation_unknown = target_summary$saturation_unknown[[1L]]
)

capture_coherence <- function(ions, time_range) {
  targets <- data.frame(
    candidate_id = names(ions),
    ion_id = names(ions),
    mz = unname(ions)
  )
  review <- measure::measure_ms_coherence(
    run,
    "ms1",
    "positive",
    targets,
    time_range,
    anchor = "anchor",
    tolerance = 0.005,
    tolerance_unit = "mz",
    max_apex_delta = 0.006,
    min_cosine = 0.9,
    min_prominence = 100
  )

  fields <- c(
    "ion_id",
    "mz",
    "status",
    "shape_status",
    "decision",
    "included",
    "saturation_unknown",
    "apex_scan_id",
    "baseline",
    "prominence",
    "n_local_maxima",
    "half_height_left",
    "half_height_right",
    "fwhm",
    "cosine",
    "apex_delta"
  )
  encode <- function(value) {
    if (is.double(value) && !is.na(value)) json_double(value) else value
  }
  summary <- lapply(seq_len(nrow(review$summary)), function(i) {
    row <- lapply(review$summary[i, fields], encode)
    links <- review$summary$point_links[[i]]
    row$links <- lapply(seq_len(nrow(links)), function(j) {
      list(
        scan_id = links$scan_id[[j]],
        point_indices = json_integers(links$.point_indices[[j]]),
        value = json_double(links$value[[j]])
      )
    })
    row
  })
  spectrum <- review$spectrum[c("ion_id", "mz", "intensity")]
  list(
    apex_scan_id = review$apex_scan$scan_id[[1L]],
    summary = summary,
    spectrum = lapply(seq_len(nrow(spectrum)), function(i) {
      lapply(spectrum[i, ], encode)
    })
  )
}

capture <- list(
  input = list(
    path = input_path,
    source_sha256 = source$source_sha256[[1L]]
  ),
  identifiers = list(
    sample_id = "MM8",
    injection_id = "inj",
    channel_id = "ms",
    stream_id = "ms1",
    source_id = "file"
  ),
  stream = list(
    stream_id = stream$stream_id[[1L]],
    time_unit = stream$time_unit[[1L]],
    mz_unit = stream$mz_unit[[1L]],
    value_name = stream$value_name[[1L]],
    value_unit = stream$value_unit[[1L]]
  ),
  scans = scan_rows,
  target_evidence = target_evidence,
  coherence = list(
    capture_coherence(
      c(anchor = 216.092, spike = 191.018, split = 148.066, absent = 2000),
      c(0.94, 1.02)
    ),
    capture_coherence(
      c(anchor = 198.187, companion = 126.039, background = 144.050),
      c(1.034, 1.069)
    )
  ),
  traces = list(
    tic = trace_rows(tic),
    xic = trace_rows(xic)
  )
)

jsonlite::write_json(
  capture,
  capture_path,
  auto_unbox = TRUE,
  digits = 17L,
  pretty = TRUE,
  na = "null"
)
cat("Wrote ", capture_path, "\n", sep = "")
