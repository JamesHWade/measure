#' Import a centroid MS1 run from mzML
#'
#' Read a single, unindexed mzML 1.1.0 run from a trusted local file.
#' Supply the experimental identifiers explicitly. Requires the optional
#' package xml2. Use [measure_ms_trace()] to calculate TIC and XIC values
#' from the centroids or [measure_ms_targets()] to examine candidate ions.
#'
#' @param path Path to an uncompressed local mzML file.
#' @param sample_id,injection_id,channel_id,stream_id,source_id Single nonblank
#'   character identifiers for the sample, injection, detector, stream and file.
#' @param max_bytes Maximum input file size in bytes. Defaults to 64 MiB.
#'   This in-memory reader also limits the run to ten million declared
#'   centroids. Neither limit bounds the memory needed for decompression.
#' @param schema Optional local path to the unmodified
#'   [HUPO-PSI mzML 1.1.0 schema](https://raw.githubusercontent.com/HUPO-PSI/mzML/47c499dad822c63e86c0c2d030ccfffa9f6c28f5/schema/schema_1.1/mzML1.1.0.xsd).
#'   The SHA-256 of this file is checked before parsing. With `NULL` (the
#'   default), only the reader's centroid MS1 profile is checked.
#' @details
#' Each spectrum must declare centroid MS1, polarity, one scan start time
#' (seconds or minutes) and exactly two arrays (m/z and counts). The stream
#' must use one polarity and time unit. Arrays use little-endian 32- or
#' 64-bit floating point, with zlib or no compression. CV terms must appear
#' directly on their elements. Indexed files, profile data, mixed modes,
#' chromatogram lists, parameter group references, precursor and product
#' lists and other binary encodings are outside this profile. The reader
#' checks this subset even when XML Schema validation succeeds. The schema
#' checks document structure and references. It does not establish that
#' controlled vocabulary terms or numerical observations are correct.
#' The reader never downloads a schema or follows a document's schema URL.
#'
#' @return A [measure_acquisition()] with the SHA-256 of the input bytes
#'   and a [measure_parser()] declaration. Both scan identifiers retain the
#'   spectrum ID verbatim. The zero-based spectrum index becomes a one-based
#'   scan index. Source rows count centroids from one across spectra in file
#'   order. They do not refer to XML lines. Saturation stays unknown.
#'   Keep the source file for instrument settings and processing history.
#' @examplesIf requireNamespace("xml2", quietly = TRUE)
#' path <- system.file("extdata", "centroid-ms1.mzML", package = "measure")
#' run <- measure_read_mzml(path, "mix", "inj-1", "ms", "ms1", "file-1")
#' measure_ms_trace(run, "ms1", "positive", 1L, c(99.99, 100.01))
#' @references [HUPO PSI mass spectrometry standards](https://www.psidev.info/mzML)
#' @export
measure_read_mzml <- function(
  path,
  sample_id,
  injection_id,
  channel_id,
  stream_id,
  source_id,
  max_bytes = 64 * 1024^2,
  schema = NULL
) {
  rlang::check_installed("xml2", reason = "to read mzML files")
  ids <- list(
    sample_id = sample_id,
    injection_id = injection_id,
    channel_id = channel_id,
    stream_id = stream_id,
    source_id = source_id
  )
  for (field in names(ids)) {
    .ms_trace_validate_text_selector(ids[[field]], field)
  }
  bytes <- .record_read_raw(path, max_bytes)
  sha <- digest::digest(bytes, algo = "sha256", serialize = FALSE)
  parsed <- .mzml_run(bytes, schema)
  record <- measure_record(
    samples = tibble::tibble(sample_id = sample_id),
    injections = tibble::tibble(
      injection_id = injection_id,
      sample_id = sample_id
    ),
    channels = tibble::tibble(channel_id = channel_id),
    sources = tibble::tibble(
      source_id = source_id,
      source_name = basename(path),
      source_sha256 = sha
    )
  )
  streams <- tibble::tibble(
    stream_id = stream_id,
    injection_id = injection_id,
    channel_id = channel_id,
    source_id = source_id,
    kind = "ms",
    time_unit = parsed$unit,
    mz_unit = "m/z",
    value_name = "intensity",
    value_unit = "counts"
  )
  parsed$scans$stream_id <- stream_id
  acquisition <- measure_acquisition(record, streams, parsed$scans)
  declaration <- measure_parser_declaration(
    parser_name = "measure_read_mzml",
    parser_version = as.character(utils::packageVersion("measure")),
    source_format = "mzML 1.1.0 centroid MS1",
    profile = "measure-acquisition",
    source_digests = stats::setNames(sha, source_id),
    omitted_fields = c(
      "Instrument, sample and source file metadata",
      "Processing history and acquisition settings",
      "Reported TIC, base peak and other spectrum summaries"
    ),
    assumptions = c(
      paste("XML parser: xml2", utils::packageVersion("xml2")),
      if (!is.null(schema)) {
        paste("Validated against mzML 1.1.0 XSD, SHA-256", .mzml_schema_sha256)
      },
      "Sample, injection, channel, stream and source IDs supplied by caller",
      "Acquired spectra in file order with one-based flattened centroid ordinals",
      "Saturation unknown"
    )
  )
  measure_set_parser(acquisition, declaration)
}

.mzml_ns <- c(m = "http://psi.hupo.org/ms/mzml")

.mzml_one <- function(node, path) {
  nodes <- xml2::xml_find_all(node, path, .mzml_ns)
  if (length(nodes) != 1L) {
    cli::cli_abort("Expected exactly one mzML element matching {.val {path}}.")
  }
  nodes[[1L]]
}

.mzml_count <- function(node, name = "count") {
  value <- xml2::xml_attr(node, name)
  if (
    is.na(value) ||
      !grepl("^[0-9]+$", value) ||
      as.double(value) > .Machine$integer.max
  ) {
    cli::cli_abort("Invalid or missing mzML {.field {name}}.")
  }
  as.integer(value)
}

.mzml_schema_sha256 <- "141877fd774653617ad1c067533bc74d51e63fb9f19f78558faff50a3e14a206"

.mzml_validate_schema <- function(doc, schema) {
  # Accept only the standalone, pinned schema, before libxml sees any XSD.
  bytes <- .record_read_raw(schema, 128 * 1024)
  if (
    !identical(
      digest::digest(bytes, algo = "sha256", serialize = FALSE),
      .mzml_schema_sha256
    )
  ) {
    cli::cli_abort(
      "{.arg schema} must match the HUPO-PSI mzML 1.1.0 XSD (SHA-256 {.val {(.mzml_schema_sha256)}})."
    )
  }
  xsd <- xml2::read_xml(bytes, options = "NONET")
  valid <- xml2::xml_validate(doc, xsd)
  if (!isTRUE(valid)) {
    cli::cli_abort(c(
      "Document does not match the mzML 1.1.0 schema.",
      "i" = "{utils::head(attr(valid, 'errors'), 1L)}"
    ))
  }
  invisible(TRUE)
}

.mzml_run <- function(bytes, schema = NULL) {
  if (
    any(bytes == as.raw(0)) ||
      grepl("<!DOCTYPE", rawToChar(bytes), fixed = TRUE, useBytes = TRUE)
  ) {
    cli::cli_abort(
      "mzML files with NUL bytes or document type declarations are unsupported."
    )
  }
  doc <- xml2::read_xml(bytes, options = "NONET")
  if (!is.null(schema)) {
    .mzml_validate_schema(doc, schema)
  }
  root <- .mzml_one(doc, "/m:mzML")
  if (!identical(xml2::xml_attr(root, "version"), "1.1.0")) {
    cli::cli_abort("Only unindexed mzML version 1.1.0 is supported.")
  }
  unsupported <- xml2::xml_find_all(
    root,
    paste(
      ".//m:referenceableParamGroupRef | .//m:chromatogramList |",
      ".//m:precursorList | .//m:productList"
    ),
    .mzml_ns
  )
  if (length(unsupported)) {
    cli::cli_abort(
      "Unsupported mzML element {.field {xml2::xml_name(unsupported[[1L]])}}."
    )
  }
  run <- .mzml_one(root, "./m:run")
  spectra <- .mzml_one(run, "./m:spectrumList")
  nodes <- xml2::xml_find_all(spectra, "./m:spectrum", .mzml_ns)
  if (!length(nodes) || length(nodes) != .mzml_count(spectra)) {
    cli::cli_abort(
      "A nonempty mzML spectrum list with a matching count is required."
    )
  }
  ids <- xml2::xml_attr(nodes, "id")
  if (anyNA(ids) || !all(nzchar(trimws(ids))) || anyDuplicated(ids)) {
    cli::cli_abort("Each spectrum must have a unique, nonblank ID.")
  }
  index <- vapply(nodes, .mzml_count, integer(1), name = "index")
  if (any(index != seq_along(nodes) - 1L)) {
    cli::cli_abort("Spectrum indices must start at zero and follow file order.")
  }
  sizes <- vapply(nodes, .mzml_count, integer(1), name = "defaultArrayLength")
  if (sum(sizes) > 1e7) {
    cli::cli_abort("The run exceeds the limit of ten million centroids.")
  }
  scans <- lapply(seq_along(nodes), function(i) {
    tryCatch(.mzml_spectrum(nodes[[i]], sizes[[i]]), error = function(e) {
      cli::cli_abort("Cannot read spectrum {.val {ids[[i]]}}.", parent = e)
    })
  })
  units <- unique(vapply(scans, "[[", character(1), "unit"))
  polarities <- vapply(scans, "[[", character(1), "polarity")
  if (length(units) != 1L || length(unique(polarities)) != 1L) {
    cli::cli_abort("All spectra must share one time unit and polarity.")
  }
  offsets <- cumsum(sizes) - sizes
  rows <- Map(function(offset, n) offset + seq_len(n), offsets, sizes)
  list(
    unit = units,
    scans = tibble::tibble(
      scan_id = ids,
      source_scan_id = ids,
      scan_index = seq_along(ids),
      scan_status = "acquired",
      polarity = polarities,
      ms_level = 1L,
      spectrum_type = "centroid",
      retention_time = vapply(scans, "[[", numeric(1), "time"),
      .measures = lapply(scans, "[[", "spectrum"),
      .source_rows = rows
    )
  )
}

.mzml_spectrum <- function(node, n) {
  cv <- xml2::xml_find_all(node, "./m:cvParam", .mzml_ns)
  terms <- xml2::xml_attr(cv, "accession")
  if (
    anyNA(terms) ||
      !all(xml2::xml_attr(cv, "cvRef", default = "") == "MS") ||
      sum(terms == "MS:1000127") != 1L ||
      any(terms %in% c("MS:1000128", "MS:1000580")) ||
      sum(terms == "MS:1000511") != 1L ||
      !identical(xml2::xml_attr(cv[terms == "MS:1000511"], "value"), "1")
  ) {
    cli::cli_abort("Expected a centroid spectrum with MS level 1.")
  }
  mode <- terms[terms %in% c("MS:1000130", "MS:1000129")]
  if (length(mode) != 1L) {
    cli::cli_abort("Each spectrum must specify one polarity.")
  }
  scans <- .mzml_one(node, "./m:scanList")
  if (.mzml_count(scans) != 1L) {
    cli::cli_abort("Each spectrum must have one scan.")
  }
  scan <- .mzml_one(scans, "./m:scan")
  start <- .mzml_one(scan, "./m:cvParam[@accession='MS:1000016']")
  unit <- xml2::xml_attr(start, "unitAccession")
  if (
    !identical(xml2::xml_attr(start, "cvRef"), "MS") ||
      !identical(xml2::xml_attr(start, "unitCvRef"), "UO") ||
      !unit %in% c("UO:0000031", "UO:0000010")
  ) {
    cli::cli_abort("Scan start time must declare minutes or seconds.")
  }
  value <- xml2::xml_attr(start, "value")
  if (
    is.na(value) ||
      !grepl(
        "^[+]?(?:[0-9]+[.]?[0-9]*|[.][0-9]+)(?:[eE][+-]?[0-9]+)?$",
        value,
        perl = TRUE
      ) ||
      !is.finite(as.double(value))
  ) {
    cli::cli_abort("Expected a finite nonnegative scan start time.")
  }
  list(
    polarity = if (mode == "MS:1000130") "positive" else "negative",
    time = as.double(value),
    unit = if (unit == "UO:0000031") "min" else "s",
    spectrum = .mzml_arrays(.mzml_one(node, "./m:binaryDataArrayList"), n)
  )
}
