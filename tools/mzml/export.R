#!/usr/bin/env Rscript

# Exercise the installed reader and writer before independent decoding.
args <- commandArgs(trailingOnly = TRUE)
if (length(args) != 4L || !args[[1L]] %in% c("synthetic", "mm8")) {
  stop("Usage: export.R {synthetic|mm8} INPUT.mzML OUTPUT.mzML SCHEMA.xsd")
}
sample_id <- switch(args[[1L]], synthetic = "mixture & control", mm8 = "MM8")
input <- args[[2L]]
output <- args[[3L]]
schema <- args[[4L]]

read_run <- function(path, source_id) {
  measure::measure_read_mzml(
    path,
    sample_id = sample_id,
    injection_id = "inj-1",
    channel_id = "detector",
    stream_id = "ms1",
    source_id = source_id,
    schema = schema
  )
}

original <- read_run(input, "input")
measure::measure_write_mzml(original, output, "ms1", schema = schema)
copy <- read_run(output, "exchange")
stopifnot(
  identical(copy$scans, original$scans),
  identical(copy$streams$time_unit, original$streams$time_unit),
  identical(copy$streams$mz_unit, original$streams$mz_unit),
  identical(copy$streams$value_unit, original$streams$value_unit),
  identical(
    copy$record$sources$source_sha256,
    digest::digest(file = output, algo = "sha256")
  )
)
message(
  "Reopened ",
  nrow(copy$scans),
  " spectra with measure ",
  utils::packageVersion("measure")
)
