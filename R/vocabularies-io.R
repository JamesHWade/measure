# ==============================================================================
# Native Bundle Sidecar I/O for Published Vocabulary Annotations (#231)
#
# Annotations are stored in an optional sidecar pair alongside any native v1
# bundle (`measure-record`, `measure-nd`, or `measure-acquisition`):
#   - `annotations.csv` (or `annotations.tsv`, matching bundle Delimiter)
#   - `annotations-manifest.dcf`
#
# Design invariant:
#   - Unannotated objects produce ZERO sidecar files, preserving exact byte
#     compatibility with v1 bundles.
#   - The core bundle `manifest.dcf` is never altered, so older v1 readers
#     continue to read annotated bundles cleanly.
#   - If either `annotations-manifest.dcf` or `annotations.<ext>` exists in a
#     bundle, BOTH must exist, pass SHA-256 and schema checks, and contain only
#     registered vocabularies and well-formed term IDs — never silently dropped.
# ==============================================================================

.vocab_io_manifest_fields <- c(
  "Format",
  "Version",
  "Delimiter",
  "Annotations-Rows",
  "Annotations-Columns",
  "Annotations-SHA256"
)

.vocab_io_filename <- function(delim) {
  extension <- if (identical(delim, ",")) "csv" else "tsv"
  paste0("annotations.", extension)
}

.vocab_io_manifest_name <- "annotations-manifest.dcf"

.vocab_io_stage_sidecar <- function(
  x,
  stage,
  delim,
  call = rlang::caller_env()
) {
  annotations <- .vocab_validate_attached(x, call = call)
  if (is.null(annotations) || nrow(annotations) == 0L) {
    return(NULL)
  }

  filename <- .vocab_io_filename(delim)
  staged_table <- file.path(stage, filename)
  text_tbl <- .vocab_io_to_text_table(annotations)
  .record_io_write_table(text_tbl, staged_table, delim)
  bytes <- .record_io_staged_bytes(staged_table, call = call)
  sha256 <- digest::digest(bytes, algo = "sha256", serialize = FALSE)

  parsed <- .record_parse_delim(bytes, delim, call = call)
  if (
    !identical(names(parsed), names(text_tbl)) ||
      nrow(parsed) != nrow(text_tbl)
  ) {
    cli::cli_abort(
      "Staged annotations sidecar did not preserve its table shape.",
      call = call
    )
  }
  for (col in names(text_tbl)) {
    if (!identical(parsed[[col]], text_tbl[[col]])) {
      cli::cli_abort(
        "Staged annotations sidecar did not preserve column {.field {col}}.",
        call = call
      )
    }
  }

  manifest <- c(
    Format = "measure-annotations",
    Version = "1",
    Delimiter = if (identical(delim, ",")) "csv" else "tsv",
    `Annotations-Rows` = as.character(nrow(text_tbl)),
    `Annotations-Columns` = as.character(ncol(text_tbl)),
    `Annotations-SHA256` = sha256
  )
  manifest_path <- file.path(stage, .vocab_io_manifest_name)
  lines <- paste0(names(manifest), ": ", unname(manifest))
  con <- file(manifest_path, open = "wb")
  on.exit(close(con), add = TRUE)
  writeBin(charToRaw(paste0(paste(lines, collapse = "\n"), "\n")), con)

  list(
    files = c(filename, .vocab_io_manifest_name),
    manifest = manifest
  )
}

.vocab_io_copy_sidecar <- function(
  staged_sidecar,
  stage,
  destination,
  call = rlang::caller_env()
) {
  if (is.null(staged_sidecar)) {
    return(invisible(NULL))
  }
  for (fname in staged_sidecar$files) {
    .record_io_copy_file(
      file.path(stage, fname),
      file.path(destination, fname),
      call = call
    )
  }
  invisible(NULL)
}

.vocab_io_read_sidecar <- function(
  directory,
  delim,
  remaining,
  target,
  call = rlang::caller_env()
) {
  manifest_path <- file.path(directory, .vocab_io_manifest_name)
  payload_name <- .vocab_io_filename(delim)
  payload_path <- file.path(directory, payload_name)

  has_manifest <- .record_io_path_exists(manifest_path)
  has_payload <- .record_io_path_exists(payload_path)
  alt_delim <- if (identical(delim, ",")) "\t" else ","
  alt_payload_path <- file.path(directory, .vocab_io_filename(alt_delim))
  has_alt_payload <- .record_io_path_exists(alt_payload_path)

  if (!has_manifest && !has_payload && !has_alt_payload) {
    return(list(annotations = NULL, remaining = remaining))
  }
  if (has_manifest && !has_payload) {
    cli::cli_abort(
      "Bundle has {.file {(.vocab_io_manifest_name)}} without matching {.file {payload_name}}.",
      call = call
    )
  }
  if (!has_manifest && (has_payload || has_alt_payload)) {
    cli::cli_abort(
      "Bundle has an annotations table without {.file {(.vocab_io_manifest_name)}}.",
      call = call
    )
  }

  .record_io_check_member(manifest_path, call = call)
  if (remaining <= 0L) {
    cli::cli_abort(
      "Bundle exceeds max_bytes while reading annotations manifest.",
      call = call
    )
  }
  manifest_raw <- .record_read_raw(manifest_path, remaining, call = call)
  remaining <- remaining - length(manifest_raw)
  manifest <- .vocab_io_parse_manifest(
    manifest_raw,
    expected_delim = delim,
    call = call
  )

  .record_io_check_member(payload_path, call = call)
  if (remaining <= 0L) {
    cli::cli_abort(
      "Bundle exceeds max_bytes while reading annotations payload.",
      call = call
    )
  }
  payload_raw <- .record_read_raw(payload_path, remaining, call = call)
  remaining <- remaining - length(payload_raw)

  actual_hash <- digest::digest(payload_raw, algo = "sha256", serialize = FALSE)
  if (!identical(actual_hash, manifest[["Annotations-SHA256"]])) {
    cli::cli_abort(
      "Bundle annotations payload hash does not match {.file {(.vocab_io_manifest_name)}}.",
      call = call
    )
  }

  parsed <- .record_parse_delim(payload_raw, delim, call = call)
  if (!identical(names(parsed), .vocab_annotation_columns)) {
    cli::cli_abort(
      "Bundle annotations payload has unexpected columns.",
      call = call
    )
  }
  if (nrow(parsed) != manifest[["Annotations-Rows"]]) {
    cli::cli_abort(
      "Bundle annotations row count does not match {.file {(.vocab_io_manifest_name)}}.",
      call = call
    )
  }
  if (ncol(parsed) != manifest[["Annotations-Columns"]]) {
    cli::cli_abort(
      "Bundle annotations column count does not match {.file {(.vocab_io_manifest_name)}}.",
      call = call
    )
  }

  for (col in c("target_id", "label", "note")) {
    parsed[[col]] <- .record_io_nullable_text(parsed[[col]])
  }
  annotations <- validate_measure_annotations(
    parsed,
    target = target,
    call = call
  )

  list(annotations = annotations, remaining = remaining)
}

.vocab_io_to_text_table <- function(annotations) {
  out <- lapply(.vocab_annotation_columns, function(col) {
    vals <- enc2utf8(annotations[[col]])
    vals[is.na(vals)] <- ""
    vals
  })
  names(out) <- .vocab_annotation_columns
  tibble::as_tibble(out, .name_repair = "minimal")
}

.vocab_io_parse_manifest <- function(
  raw,
  expected_delim,
  call = rlang::caller_env()
) {
  if (!is.raw(raw) || length(raw) == 0L || any(raw == as.raw(0))) {
    cli::cli_abort("Annotations manifest is empty or malformed.", call = call)
  }
  if (any(as.integer(raw) > 127L)) {
    cli::cli_abort(
      "Annotations manifest must contain only ASCII fields.",
      call = call
    )
  }
  text <- sub("\n$", "", rawToChar(raw))
  if (!nzchar(text)) {
    cli::cli_abort("Annotations manifest is empty or malformed.", call = call)
  }
  lines <- sub("\r$", "", strsplit(text, "\n", fixed = TRUE)[[1L]])
  field_lines <- lines[nzchar(lines) & !grepl("^[[:space:]]", lines)]
  field_keys <- sub(":.*$", "", field_lines)
  if (anyDuplicated(field_keys)) {
    cli::cli_abort("Annotations manifest has duplicate fields.", call = call)
  }
  con <- textConnection(text, open = "r")
  on.exit(close(con), add = TRUE)
  dcf <- tryCatch(
    read.dcf(con, all = TRUE),
    error = function(e) {
      cli::cli_abort(
        "Annotations manifest is not a single fixed DCF record.",
        call = call
      )
    }
  )
  if (!is.data.frame(dcf) || nrow(dcf) != 1L) {
    cli::cli_abort(
      "Annotations manifest is not a single fixed DCF record.",
      call = call
    )
  }
  keys <- names(dcf)
  if (
    anyDuplicated(keys) ||
      length(keys) != length(.vocab_io_manifest_fields) ||
      !setequal(keys, .vocab_io_manifest_fields)
  ) {
    cli::cli_abort(
      "Annotations manifest has missing, duplicate, or unknown fields.",
      call = call
    )
  }
  fields <- as.list(unlist(dcf[1L, , drop = FALSE], use.names = TRUE))
  fields <- fields[.vocab_io_manifest_fields]
  if (!identical(fields[["Format"]], "measure-annotations")) {
    cli::cli_abort("Unsupported annotations manifest format.", call = call)
  }
  if (!identical(fields[["Version"]], "1")) {
    cli::cli_abort("Unsupported annotations manifest version.", call = call)
  }
  expected_delim_name <- if (identical(expected_delim, ",")) "csv" else "tsv"
  if (!identical(fields[["Delimiter"]], expected_delim_name)) {
    cli::cli_abort(
      "Annotations manifest delimiter does not match the bundle delimiter.",
      call = call
    )
  }
  fields[["Annotations-Rows"]] <- .record_io_parse_integer(
    fields[["Annotations-Rows"]],
    "annotations rows",
    allow_missing = FALSE,
    allow_zero = TRUE,
    call = call
  )
  fields[["Annotations-Columns"]] <- .record_io_parse_integer(
    fields[["Annotations-Columns"]],
    "annotations columns",
    allow_missing = FALSE,
    allow_zero = FALSE,
    call = call
  )
  if (fields[["Annotations-Columns"]] != length(.vocab_annotation_columns)) {
    cli::cli_abort(
      "Annotations manifest has an invalid column count.",
      call = call
    )
  }
  if (
    !grepl(
      "\\A[0-9a-f]{64}\\z",
      fields[["Annotations-SHA256"]],
      perl = TRUE
    )
  ) {
    cli::cli_abort(
      "Annotations manifest has an invalid SHA256 field.",
      call = call
    )
  }
  fields
}
