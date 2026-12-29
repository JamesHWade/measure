# ==============================================================================
# Native Bundle Sidecar I/O for MS Acquisition Metadata (measure-ms-metadata v1)
#
# Stored alongside any `measure-acquisition` v1 bundle when attached and
# non-empty:
#   - `ms-metadata-manifest.dcf`
#   - `ms_stream_context.csv` (or `.tsv`)
#   - `ms_precursors.csv` (or `.tsv`)
#
# Design invariant:
#   - Acquisitions without MS metadata emit ZERO sidecar files, preserving
#     byte-identical `measure-acquisition` v1 bundles.
#   - Core `manifest.dcf` is never altered.
#   - If any of the three sidecar files exists (in either delimiter), all three
#     must exist in the bundle delimiter and pass SHA-256, schema, codec, and
#     foreign-key checks.
# ==============================================================================

.ms_meta_io_manifest_name <- "ms-metadata-manifest.dcf"

.ms_meta_io_manifest_fields <- c(
  "Format",
  "Version",
  "Delimiter",
  "StreamContext-Rows",
  "StreamContext-Columns",
  "StreamContext-SHA256",
  "Precursors-Rows",
  "Precursors-Columns",
  "Precursors-SHA256"
)

.ms_meta_io_table_specs <- list(
  StreamContext = c(
    "row_index",
    "stream_id",
    "technique",
    "ionization_mode",
    "ionization_energy",
    "ionization_energy_unit",
    "mass_resolution_mode",
    "detector_offset",
    "detector_offset_unit",
    "instrument_model",
    "analyzer",
    "method_id"
  ),
  Precursors = c(
    "row_index",
    "scan_id",
    "precursor_index",
    "precursor_scan_id",
    "selected_ion_mz",
    "selected_ion_intensity",
    "selected_ion_charge",
    "isolation_target_mz",
    "isolation_lower_offset",
    "isolation_upper_offset",
    "activation_method",
    "collision_energy",
    "collision_energy_unit"
  )
)

.ms_meta_io_filename <- function(table, delim) {
  extension <- if (identical(delim, ",")) "csv" else "tsv"
  stem <- switch(
    table,
    StreamContext = "ms_stream_context",
    Precursors = "ms_precursors"
  )
  paste0(stem, ".", extension)
}

.ms_meta_io_stage_sidecar <- function(
  x,
  stage,
  delim,
  call = rlang::caller_env()
) {
  meta <- .ms_meta_validate_attached(x, call = call)
  if (is.null(meta) || .ms_meta_is_empty(meta)) {
    return(NULL)
  }

  tables <- list(
    StreamContext = .ms_meta_io_prepare_stream_context(
      meta$stream_context,
      call = call
    ),
    Precursors = .ms_meta_io_prepare_precursors(meta$precursors, call = call)
  )

  hashes <- character(length(tables))
  names(hashes) <- names(tables)
  files <- character(length(tables))

  for (i in seq_along(tables)) {
    table <- names(tables)[[i]]
    filename <- .ms_meta_io_filename(table, delim)
    files[[i]] <- filename
    staged_path <- file.path(stage, filename)
    .record_io_write_table(tables[[table]], staged_path, delim)
    bytes <- .record_io_staged_bytes(staged_path, call = call)
    hashes[[table]] <- digest::digest(bytes, algo = "sha256", serialize = FALSE)

    parsed <- .record_parse_delim(bytes, delim, call = call)
    if (
      !identical(names(parsed), names(tables[[table]])) ||
        nrow(parsed) != nrow(tables[[table]])
    ) {
      cli::cli_abort(
        "Staged MS metadata sidecar {.file {filename}} did not preserve its table shape.",
        call = call
      )
    }
    for (col in names(tables[[table]])) {
      if (!identical(parsed[[col]], tables[[table]][[col]])) {
        cli::cli_abort(
          "Staged MS metadata sidecar {.file {filename}} did not preserve column {.field {col}}.",
          call = call
        )
      }
    }
  }

  manifest <- c(
    Format = "measure-ms-metadata",
    Version = "1",
    Delimiter = if (identical(delim, ",")) "csv" else "tsv",
    `StreamContext-Rows` = as.character(nrow(tables$StreamContext)),
    `StreamContext-Columns` = as.character(ncol(tables$StreamContext)),
    `StreamContext-SHA256` = hashes[["StreamContext"]],
    `Precursors-Rows` = as.character(nrow(tables$Precursors)),
    `Precursors-Columns` = as.character(ncol(tables$Precursors)),
    `Precursors-SHA256` = hashes[["Precursors"]]
  )
  manifest_path <- file.path(stage, .ms_meta_io_manifest_name)
  lines <- paste0(names(manifest), ": ", unname(manifest))
  con <- file(manifest_path, open = "wb")
  on.exit(close(con), add = TRUE)
  writeBin(charToRaw(paste0(paste(lines, collapse = "\n"), "\n")), con)

  list(
    files = c(files, .ms_meta_io_manifest_name),
    manifest = manifest
  )
}

.ms_meta_io_copy_sidecar <- function(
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

.ms_meta_io_detect_files <- function(directory, delim) {
  alt_delim <- if (identical(delim, ",")) "\t" else ","
  manifest_path <- file.path(directory, .ms_meta_io_manifest_name)
  payload_names <- vapply(
    names(.ms_meta_io_table_specs),
    .ms_meta_io_filename,
    character(1),
    delim = delim
  )
  payload_paths <- file.path(directory, payload_names)
  names(payload_paths) <- names(.ms_meta_io_table_specs)
  alt_paths <- file.path(
    directory,
    vapply(
      names(.ms_meta_io_table_specs),
      .ms_meta_io_filename,
      character(1),
      delim = alt_delim
    )
  )
  has_manifest <- .record_io_path_exists(manifest_path)
  has_payloads <- vapply(payload_paths, .record_io_path_exists, logical(1))
  has_alt <- any(vapply(alt_paths, .record_io_path_exists, logical(1)))
  list(
    any_present = has_manifest || any(has_payloads) || has_alt,
    has_manifest = has_manifest,
    has_payloads = has_payloads,
    has_alt = has_alt,
    manifest_path = manifest_path,
    payload_names = payload_names,
    payload_paths = payload_paths
  )
}

.ms_meta_io_read_sidecar <- function(
  directory,
  delim,
  remaining,
  target,
  call = rlang::caller_env()
) {
  detected <- .ms_meta_io_detect_files(directory, delim)
  if (!detected$any_present) {
    return(list(metadata = NULL, remaining = remaining))
  }
  if (!detected$has_manifest) {
    cli::cli_abort(
      "Bundle has MS metadata payload file(s) without {.file {(.ms_meta_io_manifest_name)}}.",
      call = call
    )
  }
  if (!all(detected$has_payloads)) {
    missing <- detected$payload_names[!detected$has_payloads]
    cli::cli_abort(
      "Bundle has {.file {(.ms_meta_io_manifest_name)}} without matching payload file{?s}: {.file {missing}}.",
      call = call
    )
  }

  .record_io_check_member(detected$manifest_path, call = call)
  if (remaining <= 0L) {
    cli::cli_abort(
      "Bundle exceeds max_bytes while reading MS metadata manifest.",
      call = call
    )
  }
  manifest_raw <- .record_read_raw(
    detected$manifest_path,
    remaining,
    call = call
  )
  remaining <- remaining - length(manifest_raw)
  manifest <- .ms_meta_io_parse_manifest(
    manifest_raw,
    expected_delim = delim,
    call = call
  )

  parsed_tables <- vector("list", length(.ms_meta_io_table_specs))
  names(parsed_tables) <- names(.ms_meta_io_table_specs)
  for (table in names(.ms_meta_io_table_specs)) {
    payload_path <- detected$payload_paths[[table]]
    filename <- detected$payload_names[[table]]
    .record_io_check_member(payload_path, call = call)
    if (remaining <= 0L) {
      cli::cli_abort(
        "Bundle exceeds max_bytes while reading MS metadata {.file {filename}}.",
        call = call
      )
    }
    payload_raw <- .record_read_raw(payload_path, remaining, call = call)
    remaining <- remaining - length(payload_raw)

    actual_hash <- digest::digest(
      payload_raw,
      algo = "sha256",
      serialize = FALSE
    )
    if (!identical(actual_hash, manifest[[paste0(table, "-SHA256")]])) {
      cli::cli_abort(
        "MS metadata payload hash does not match {.file {(.ms_meta_io_manifest_name)}} for {.file {filename}}.",
        call = call
      )
    }
    parsed <- .record_parse_delim(payload_raw, delim, call = call)
    expected_cols <- .ms_meta_io_table_specs[[table]]
    if (!identical(names(parsed), expected_cols)) {
      cli::cli_abort(
        "MS metadata payload {.file {filename}} has unexpected columns.",
        call = call
      )
    }
    if (nrow(parsed) != manifest[[paste0(table, "-Rows")]]) {
      cli::cli_abort(
        "MS metadata row count does not match {.file {(.ms_meta_io_manifest_name)}} for {.file {filename}}.",
        call = call
      )
    }
    if (ncol(parsed) != manifest[[paste0(table, "-Columns")]]) {
      cli::cli_abort(
        "MS metadata column count does not match {.file {(.ms_meta_io_manifest_name)}} for {.file {filename}}.",
        call = call
      )
    }
    parsed_tables[[table]] <- .ms_meta_io_reorder_rows(
      parsed,
      table,
      call = call
    )
  }

  stream_context <- .ms_meta_io_decode_stream_context(
    parsed_tables$StreamContext,
    call = call
  )
  precursors <- .ms_meta_io_decode_precursors(
    parsed_tables$Precursors,
    call = call
  )
  metadata <- measure_ms_metadata(
    stream_context = stream_context,
    precursors = precursors
  )
  if (.ms_meta_is_empty(metadata)) {
    cli::cli_abort(
      "MS metadata sidecar must contain at least one stream_context or precursor row.",
      call = call
    )
  }
  .ms_meta_validate(metadata, target = target, call = call)
  list(metadata = metadata, remaining = remaining)
}

.ms_meta_io_parse_manifest <- function(raw, expected_delim, call) {
  fields <- .bundle_manifest_fields(
    raw,
    .ms_meta_io_manifest_fields,
    call = call
  )
  if (!identical(unname(fields[["Format"]]), "measure-ms-metadata")) {
    cli::cli_abort(
      "MS metadata manifest Format must be {.val measure-ms-metadata}.",
      call = call
    )
  }
  if (!identical(unname(fields[["Version"]]), "1")) {
    cli::cli_abort(
      "MS metadata manifest Version {.val {fields[['Version']]}} is unsupported.",
      call = call
    )
  }
  expected_delim_name <- if (identical(expected_delim, ",")) "csv" else "tsv"
  if (!identical(unname(fields[["Delimiter"]]), expected_delim_name)) {
    cli::cli_abort(
      "MS metadata manifest Delimiter must match bundle delimiter {.val {expected_delim_name}}.",
      call = call
    )
  }

  parse_count <- function(val, field) {
    if (
      is.na(val) ||
        !grepl("^(0|[1-9][0-9]*)$", val, perl = TRUE) ||
        as.double(val) > .Machine$integer.max
    ) {
      cli::cli_abort(
        "MS metadata manifest {.field {field}} must be a canonical non-negative integer.",
        call = call
      )
    }
    as.integer(val)
  }
  check_sha <- function(val, field) {
    if (is.na(val) || !grepl("^[0-9a-f]{64}$", val, perl = TRUE)) {
      cli::cli_abort(
        "MS metadata manifest {.field {field}} must be a 64-character lowercase SHA-256 hex digest.",
        call = call
      )
    }
    unname(val)
  }

  sc_cols <- parse_count(
    fields[["StreamContext-Columns"]],
    "StreamContext-Columns"
  )
  pr_cols <- parse_count(fields[["Precursors-Columns"]], "Precursors-Columns")
  if (sc_cols != length(.ms_meta_io_table_specs$StreamContext)) {
    cli::cli_abort(
      "MS metadata manifest StreamContext-Columns must be {length(.ms_meta_io_table_specs$StreamContext)}.",
      call = call
    )
  }
  if (pr_cols != length(.ms_meta_io_table_specs$Precursors)) {
    cli::cli_abort(
      "MS metadata manifest Precursors-Columns must be {length(.ms_meta_io_table_specs$Precursors)}.",
      call = call
    )
  }

  list(
    Format = unname(fields[["Format"]]),
    Version = unname(fields[["Version"]]),
    Delimiter = unname(fields[["Delimiter"]]),
    `StreamContext-Rows` = parse_count(
      fields[["StreamContext-Rows"]],
      "StreamContext-Rows"
    ),
    `StreamContext-Columns` = sc_cols,
    `StreamContext-SHA256` = check_sha(
      fields[["StreamContext-SHA256"]],
      "StreamContext-SHA256"
    ),
    `Precursors-Rows` = parse_count(
      fields[["Precursors-Rows"]],
      "Precursors-Rows"
    ),
    `Precursors-Columns` = pr_cols,
    `Precursors-SHA256` = check_sha(
      fields[["Precursors-SHA256"]],
      "Precursors-SHA256"
    )
  )
}

.ms_meta_io_reorder_rows <- function(tbl, table, call) {
  n <- nrow(tbl)
  if (n == 0L) {
    return(tbl)
  }
  raw_idx <- tbl$row_index
  if (
    anyNA(raw_idx) ||
      !all(grepl("^[1-9][0-9]*$", raw_idx, perl = TRUE)) ||
      any(as.double(raw_idx) > .Machine$integer.max)
  ) {
    cli::cli_abort(
      "MS metadata {.field {table}$row_index} must contain canonical positive integers.",
      call = call
    )
  }
  idx <- as.integer(raw_idx)
  if (anyDuplicated(idx) || !setequal(idx, seq_len(n))) {
    cli::cli_abort(
      "MS metadata {.field {table}$row_index} must form a contiguous 1..{n} sequence.",
      call = call
    )
  }
  tbl[order(idx, method = "radix"), , drop = FALSE]
}

.ms_meta_io_prepare_stream_context <- function(sc, call) {
  tibble::tibble(
    row_index = as.character(seq_len(nrow(sc))),
    stream_id = enc2utf8(sc$stream_id),
    technique = .acquisition_io_nullable_text(sc$technique),
    ionization_mode = .acquisition_io_nullable_text(sc$ionization_mode),
    ionization_energy = .record_format_double(
      sc$ionization_energy,
      call = call
    ),
    ionization_energy_unit = .acquisition_io_nullable_text(
      sc$ionization_energy_unit
    ),
    mass_resolution_mode = .acquisition_io_nullable_text(
      sc$mass_resolution_mode
    ),
    detector_offset = .record_format_double(sc$detector_offset, call = call),
    detector_offset_unit = .acquisition_io_nullable_text(
      sc$detector_offset_unit
    ),
    instrument_model = .acquisition_io_nullable_text(sc$instrument_model),
    analyzer = .acquisition_io_nullable_text(sc$analyzer),
    method_id = .acquisition_io_nullable_text(sc$method_id)
  )
}

.ms_meta_io_prepare_precursors <- function(pr, call) {
  tibble::tibble(
    row_index = as.character(seq_len(nrow(pr))),
    scan_id = enc2utf8(pr$scan_id),
    precursor_index = as.character(pr$precursor_index),
    precursor_scan_id = .acquisition_io_nullable_text(pr$precursor_scan_id),
    selected_ion_mz = .record_format_double(pr$selected_ion_mz, call = call),
    selected_ion_intensity = .record_format_double(
      pr$selected_ion_intensity,
      call = call
    ),
    selected_ion_charge = .acquisition_io_format_optional_positive(
      pr$selected_ion_charge
    ),
    isolation_target_mz = .record_format_double(
      pr$isolation_target_mz,
      call = call
    ),
    isolation_lower_offset = .record_format_double(
      pr$isolation_lower_offset,
      call = call
    ),
    isolation_upper_offset = .record_format_double(
      pr$isolation_upper_offset,
      call = call
    ),
    activation_method = .acquisition_io_nullable_text(pr$activation_method),
    collision_energy = .record_format_double(pr$collision_energy, call = call),
    collision_energy_unit = .acquisition_io_nullable_text(
      pr$collision_energy_unit
    )
  )
}

.ms_meta_io_parse_opt_pos_int <- function(x, field, required = FALSE, call) {
  out <- rep(NA_integer_, length(x))
  present <- which(nzchar(x))
  if (required && length(present) != length(x)) {
    cli::cli_abort("MS metadata {.field {field}} cannot be empty.", call = call)
  }
  if (length(present) > 0L) {
    tokens <- x[present]
    if (
      !all(grepl("^[1-9][0-9]*$", tokens, perl = TRUE)) ||
        any(as.double(tokens) > .Machine$integer.max)
    ) {
      cli::cli_abort(
        "MS metadata {.field {field}} must contain canonical positive integers.",
        call = call
      )
    }
    out[present] <- as.integer(tokens)
  }
  out
}

.ms_meta_io_parse_opt_dbl <- function(x, field, call) {
  if (any(x == "NA")) {
    cli::cli_abort(
      "MS metadata {.field {field}} must use an empty cell for missing numeric values.",
      call = call
    )
  }
  .record_parse_double(x, field, allow_missing = TRUE, call = call)
}

.ms_meta_io_decode_stream_context <- function(tbl, call) {
  if (nrow(tbl) == 0L) {
    return(.ms_meta_empty_stream_context())
  }
  tibble::tibble(
    stream_id = tbl$stream_id,
    technique = .record_io_nullable_text(tbl$technique),
    ionization_mode = .record_io_nullable_text(tbl$ionization_mode),
    ionization_energy = .ms_meta_io_parse_opt_dbl(
      tbl$ionization_energy,
      "ms_stream_context$ionization_energy",
      call = call
    ),
    ionization_energy_unit = .record_io_nullable_text(
      tbl$ionization_energy_unit
    ),
    mass_resolution_mode = .record_io_nullable_text(tbl$mass_resolution_mode),
    detector_offset = .ms_meta_io_parse_opt_dbl(
      tbl$detector_offset,
      "ms_stream_context$detector_offset",
      call = call
    ),
    detector_offset_unit = .record_io_nullable_text(tbl$detector_offset_unit),
    instrument_model = .record_io_nullable_text(tbl$instrument_model),
    analyzer = .record_io_nullable_text(tbl$analyzer),
    method_id = .record_io_nullable_text(tbl$method_id)
  )
}

.ms_meta_io_decode_precursors <- function(tbl, call) {
  if (nrow(tbl) == 0L) {
    return(.ms_meta_empty_precursors())
  }
  tibble::tibble(
    scan_id = tbl$scan_id,
    precursor_index = .ms_meta_io_parse_opt_pos_int(
      tbl$precursor_index,
      "ms_precursors$precursor_index",
      required = TRUE,
      call = call
    ),
    precursor_scan_id = .record_io_nullable_text(tbl$precursor_scan_id),
    selected_ion_mz = .ms_meta_io_parse_opt_dbl(
      tbl$selected_ion_mz,
      "ms_precursors$selected_ion_mz",
      call = call
    ),
    selected_ion_intensity = .ms_meta_io_parse_opt_dbl(
      tbl$selected_ion_intensity,
      "ms_precursors$selected_ion_intensity",
      call = call
    ),
    selected_ion_charge = .ms_meta_io_parse_opt_pos_int(
      tbl$selected_ion_charge,
      "ms_precursors$selected_ion_charge",
      required = FALSE,
      call = call
    ),
    isolation_target_mz = .ms_meta_io_parse_opt_dbl(
      tbl$isolation_target_mz,
      "ms_precursors$isolation_target_mz",
      call = call
    ),
    isolation_lower_offset = .ms_meta_io_parse_opt_dbl(
      tbl$isolation_lower_offset,
      "ms_precursors$isolation_lower_offset",
      call = call
    ),
    isolation_upper_offset = .ms_meta_io_parse_opt_dbl(
      tbl$isolation_upper_offset,
      "ms_precursors$isolation_upper_offset",
      call = call
    ),
    activation_method = .record_io_nullable_text(tbl$activation_method),
    collision_energy = .ms_meta_io_parse_opt_dbl(
      tbl$collision_energy,
      "ms_precursors$collision_energy",
      call = call
    ),
    collision_energy_unit = .record_io_nullable_text(tbl$collision_energy_unit)
  )
}
