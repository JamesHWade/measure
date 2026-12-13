#' Write a centroid MS1 stream to mzML
#'
#' Export one explicitly selected stream as an unindexed mzML 1.1.0 file.
#' The optional xml2 package is required. Use [write_measure_acquisition()]
#' to retain the full acquisition alongside this exchange file.
#'
#' @param x A [measure_acquisition()].
#' @param path Local path for a new file in an existing directory. Publication
#'   requires a filesystem supporting hard links. Existing files are never
#'   replaced.
#' @param stream_id One exact MS stream identifier.
#' @param max_bytes Maximum size of the encoded file in bytes. Defaults to
#'   64 MiB. This in-memory writer also limits the stream to ten million
#'   centroids. Allow additional memory for XML and Base64 encoding.
#' @param schema Optional local path to the same pinned mzML 1.1.0 XSD used by
#'   [measure_read_mzml()]. Supply it to check the encoded document against
#'   the schema before publication. No schema is downloaded.
#'
#' @details
#' The stream must declare seconds (`"s"`) or minutes (`"min"`), m/z
#' (`"m/z"`) and intensity in `"counts"`. Every scan must be acquired
#' centroid MS1 with one common polarity and a finite nonnegative start time.
#' Scan indices must run from one without gaps. Spectrum IDs must already
#' have mzML key-value form such as `scan=11`. Spectra follow scan index
#' order. Within spectra, finite positive m/z and finite nonnegative counts
#' retain point order, duplicates and empty arrays. Both arrays are written
#' as uncompressed little-endian 64-bit floats.
#'
#' Missing scans, missing values and known point saturation flags are rejected.
#' The sample name is the sample ID. Run user parameters record injection,
#' channel and stream IDs, plus the source ID and SHA-256 when known.
#' Spectrum IDs come from `scan_id`. Source scan IDs, when known, are user
#' parameters. The export records the measure version and conversion step.
#' It omits other streams, curves, annotations, source row numbers, parser
#' declarations and instrument settings. The instrument entry is generic.
#'
#' On reimport, supply experimental IDs explicitly. The new source digest
#' and point ordinals refer to the exported file. User parameters are for
#' external inspection and are not restored by [measure_read_mzml()].
#'
#' @return The supplied `path`, invisibly.
#' @examplesIf requireNamespace("xml2", quietly = TRUE)
#' input <- system.file("extdata", "centroid-ms1.mzML", package = "measure")
#' run <- measure_read_mzml(input, "mix", "inj-1", "ms", "ms1", "original")
#' output <- tempfile(fileext = ".mzML")
#' measure_write_mzml(run, output, "ms1")
#' copy <- measure_read_mzml(output, "mix", "inj-1", "ms", "ms1", "exchange")
#' identical(run$scans$.measures, copy$scans$.measures)
#' unlink(output)
#' @export
measure_write_mzml <- function(
  x,
  path,
  stream_id,
  max_bytes = 64 * 1024^2,
  schema = NULL
) {
  rlang::check_installed("xml2", reason = "to write mzML files")
  validate_measure_acquisition(x)
  .ms_trace_validate_text_selector(stream_id, "stream_id")
  max_bytes <- .record_io_max_bytes(max_bytes)
  destination <- .record_io_destination(path)
  if (.record_io_path_exists(destination)) {
    cli::cli_abort("Destination {.path {destination}} already exists.")
  }

  stream <- x$streams[x$streams$stream_id == stream_id, ]
  if (nrow(stream) != 1L || stream$kind != "ms") {
    cli::cli_abort("{.arg stream_id} must select one MS stream.")
  }
  if (
    !stream$time_unit %in% c("s", "min") ||
      !identical(stream$mz_unit, "m/z") ||
      !identical(stream$value_unit, "counts")
  ) {
    cli::cli_abort(
      "The stream must declare time in s or min, m/z coordinates and counts."
    )
  }
  scans <- x$scans[x$scans$stream_id == stream_id, ]
  scans <- scans[order(scans$scan_index), ]
  .mzml_check_scans(scans, max_bytes)
  injections <- x$record$injections
  sources <- x$record$sources
  sample_id <- injections$sample_id[match(
    stream$injection_id,
    injections$injection_id
  )]
  source_sha256 <- sources$source_sha256[match(
    stream$source_id,
    sources$source_id
  )]
  ids <- c(
    sample_id,
    stream$injection_id,
    stream$channel_id,
    stream_id,
    stream$source_id,
    scans$scan_id,
    scans$source_scan_id
  )
  invalid_id <- function(id) {
    code <- utf8ToInt(id)
    any(code < 32L & !code %in% c(9L, 10L, 13L)) ||
      any(code %in% c(0xfffe, 0xffff))
  }
  if (any(vapply(ids[!is.na(ids)], invalid_id, logical(1)))) {
    cli::cli_abort("Identifiers must contain only XML 1.0 characters.")
  }

  bytes <- .mzml_encode(stream, scans, sample_id, source_sha256)
  if (length(bytes) > max_bytes) {
    cli::cli_abort("Encoded mzML exceeds {.arg max_bytes}.")
  }
  if (!is.null(schema)) {
    .mzml_validate_schema(xml2::read_xml(bytes, options = "NONET"), schema)
  }

  # Link a complete file into place without replacing a concurrent output.
  stage <- .record_io_make_stage(dirname(destination), basename(destination))
  on.exit(unlink(stage, recursive = TRUE), add = TRUE)
  staged <- file.path(stage, "stream.mzML")
  writeBin(bytes, staged)
  if (!identical(.record_read_raw(staged, length(bytes)), bytes)) {
    cli::cli_abort("Could not verify the staged mzML bytes.")
  }
  fs::link_create(staged, destination, symbolic = FALSE)
  invisible(path)
}

.mzml_check_scans <- function(scans, max_bytes) {
  n <- nrow(scans)
  if (n == 0L || any(scans$scan_index != seq_len(n))) {
    cli::cli_abort(
      "Expected a nonempty stream with consecutive scan indices starting at one."
    )
  }
  if (!all(grepl("\\A\\S+=\\S+( \\S+=\\S+)*\\z", scans$scan_id, perl = TRUE))) {
    cli::cli_abort(
      "Each scan ID must have mzML key-value form, such as {.val scan=11}."
    )
  }
  if (
    any(scans$scan_status != "acquired") ||
      !all(scans$spectrum_type %in% "centroid") ||
      !all(scans$ms_level %in% 1L) ||
      anyNA(scans$polarity) ||
      length(unique(scans$polarity)) != 1L
  ) {
    cli::cli_abort(
      "Expected acquired centroid MS1 scans of one known polarity."
    )
  }
  if (!all(is.finite(scans$retention_time)) || any(scans$retention_time < 0)) {
    cli::cli_abort("Scan times must be finite and nonnegative.")
  }
  points <- sum(vapply(scans$.measures, nrow, integer(1)))
  if (points > 1e7) {
    cli::cli_abort("The stream exceeds the limit of ten million centroids.")
  }
  # Two binary64 arrays per scan, even before Base64 and the XML markup.
  if (16 * points > max_bytes) {
    cli::cli_abort("The centroid arrays exceed {.arg max_bytes}.")
  }
  for (i in seq_len(n)) {
    spectrum <- scans$.measures[[i]]
    if (!all(is.na(scans$.saturated[[i]]))) {
      cli::cli_abort(
        "Cannot export known saturation flags in scan {.val {scans$scan_id[[i]]}}."
      )
    }
    if (
      !all(is.finite(spectrum$location)) ||
        any(spectrum$location <= 0) ||
        !all(is.finite(spectrum$value)) ||
        any(spectrum$value < 0)
    ) {
      cli::cli_abort(
        "Scan {.val {scans$scan_id[[i]]}} requires finite positive m/z and finite nonnegative counts."
      )
    }
  }
}
