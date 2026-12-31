#!/usr/bin/env Rscript

# Export two streams with the installed measure package and record what R held.
# openms_fields.py reads both files and compares each field.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 2L) {
  stop("Usage: export_openms.R SCHEMA.xsd NEW_OUTPUT_DIRECTORY")
}
schema <- args[[1L]]
output <- args[[2L]]
stopifnot(!file.exists(output), dir.create(output))

# The bundled example: five positive scans with times in seconds.
input <- system.file(
  "extdata",
  "centroid-ms1.mzML",
  package = "measure",
  mustWork = TRUE
)
seconds <- measure::measure_read_mzml(
  input,
  sample_id = "mixture & control",
  injection_id = "inj-1",
  channel_id = "detector",
  stream_id = "ms1",
  source_id = "original",
  schema = schema
)

# A constructed stream with times in minutes. It holds the cases most likely to
# change in exchange: an empty scan, a scan time that steps back, unsorted and
# repeated m/z, and counts that need more than 24 bits.
measures <- list(
  measure::new_measure_tbl(
    c(400.123456789, 100.1, 100.1, 250),
    c(16777217, 0.1, 3, 0)
  ),
  measure::new_measure_tbl(),
  measure::new_measure_tbl(c(100.1, 100.10000000000001), c(123456789, 5)),
  measure::new_measure_tbl(300, 7)
)
minutes <- measure::measure_acquisition(
  measure::measure_record(
    samples = tibble::tibble(sample_id = "mixture & control"),
    injections = tibble::tibble(
      injection_id = "inj-2",
      sample_id = "mixture & control"
    ),
    channels = tibble::tibble(channel_id = c("detector", "diode-array")),
    sources = tibble::tibble(
      source_id = "original",
      source_name = "constructed",
      source_sha256 = strrep("a", 64L)
    )
  ),
  streams = tibble::tibble(
    stream_id = c("ms1", "uv-array"),
    injection_id = "inj-2",
    channel_id = c("detector", "diode-array"),
    kind = c("ms", "nd"),
    source_id = c("original", NA),
    time_unit = c("min", NA),
    mz_unit = c("m/z", NA),
    value_name = c("intensity", "absorbance"),
    value_unit = c("counts", "mAU")
  ),
  scans = tibble::tibble(
    scan_id = paste0("scan=", 21:24),
    stream_id = "ms1",
    scan_index = 1:4,
    scan_status = "acquired",
    retention_time = c(0.1, 0.35, 0.93355, 0.7),
    polarity = "negative",
    ms_level = 1L,
    spectrum_type = "centroid",
    source_scan_id = paste0("raw=", 21:24),
    .measures = measures
  ),
  arrays = tibble::tibble(
    array_id = "dad",
    stream_id = "uv-array",
    .measures = list(measure::new_measure_nd_tbl(
      location_1 = c(0, 0, 1, 1),
      location_2 = c(210, 254, 210, 254),
      value = c(1, 2, 3, 4)
    ))
  )
)
minutes <- measure::measure_set_ms_metadata(
  minutes,
  measure::measure_ms_metadata(tibble::tibble(
    stream_id = "ms1",
    ionization_mode = "esi",
    instrument_model = "model-7",
    detector_offset = 0.12,
    detector_offset_unit = "min"
  ))
)

# States the writer must stop on, so that they cannot vanish without notice.
# Each change applies to the last scan.
unsupported <- list(
  missing_scan = function(scans, i) {
    scans$scan_status[[i]] <- "missing"
    scans$.measures[[i]] <- measure::new_measure_tbl()
    scans$.source_rows[[i]] <- integer()
    scans$.saturated[[i]] <- logical()
    scans
  },
  missing_intensity = function(scans, i) {
    scans$.measures[[i]]$value[[1L]] <- NA
    scans
  },
  saturated_point = function(scans, i) {
    scans$.saturated[[i]][[1L]] <- TRUE
    scans
  },
  profile_spectrum = function(scans, i) {
    scans$spectrum_type[[i]] <- "profile"
    scans
  },
  ms2_scan = function(scans, i) {
    scans$ms_level[[i]] <- 2L
    scans
  },
  mixed_polarity = function(scans, i) {
    scans$polarity[[i]] <- setdiff(
      c("positive", "negative"),
      scans$polarity[[i]]
    )
    scans
  }
)
refusal <- function(change, x) {
  x$scans <- change(x$scans, nrow(x$scans))
  measure::validate_measure_acquisition(x)
  path <- file.path(output, "refused.mzML")
  message <- tryCatch(
    {
      measure::measure_write_mzml(x, path, "ms1")
      NA_character_
    },
    error = conditionMessage
  )
  if (file.exists(path)) {
    stop("measure left a file for an unsupported state")
  }
  message
}

# Hexadecimal text keeps every bit of a double through JSON.
hex <- function(x) I(sprintf("%a", as.double(x)))
capture <- function(x, name) {
  path <- paste0(name, ".mzML")
  measure::measure_write_mzml(
    x,
    file.path(output, path),
    "ms1",
    schema = schema
  )
  stream <- x$streams[x$streams$stream_id == "ms1", ]
  source <- x$record$sources
  scans <- x$scans[order(x$scans$scan_index), ]
  metadata <- measure::measure_get_ms_metadata(x)
  list(
    file = path,
    sha256 = digest::digest(file = file.path(output, path), algo = "sha256"),
    sample_id = x$record$samples$sample_id,
    injection_id = stream$injection_id,
    channel_id = stream$channel_id,
    stream_id = stream$stream_id,
    source_id = source$source_id,
    source_sha256 = source$source_sha256,
    time_unit = stream$time_unit,
    mz_unit = stream$mz_unit,
    value_unit = stream$value_unit,
    other_stream = setdiff(x$streams$stream_id, "ms1"),
    instrument_model = metadata$stream_context$instrument_model,
    scan_id = I(scans$scan_id),
    source_scan_id = I(scans$source_scan_id),
    retention_time = hex(scans$retention_time),
    polarity = I(scans$polarity),
    ms_level = I(scans$ms_level),
    spectrum_type = I(scans$spectrum_type),
    mz = lapply(scans$.measures, function(s) hex(s$location)),
    intensity = lapply(scans$.measures, function(s) hex(s$value)),
    refused = lapply(unsupported, refusal, x)
  )
}

jsonlite::write_json(
  list(
    measure = as.character(utils::packageVersion("measure")),
    cases = list(
      seconds = capture(seconds, "seconds"),
      minutes = capture(minutes, "minutes")
    )
  ),
  file.path(output, "capture.json"),
  auto_unbox = TRUE,
  null = "null",
  na = "null",
  pretty = TRUE
)
message("Wrote two mzML files and capture.json to ", output)
