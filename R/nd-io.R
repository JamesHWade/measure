#' Read and write native n-dimensional measurement bundles
#'
#' A native nD bundle is a directory containing a fixed manifest and three
#' UTF-8 CSV or TSV tables. It preserves the ordered coordinates and values,
#' dimension labels and units, list member order and labels, and the storage
#' type of each numeric column. Sparse and repeated coordinate tuples are
#' retained as observed.
#'
#' The bundle format is a bounded numerical interchange profile. It does not
#' store acquisition provenance, detector or sample identity, signal units,
#' source row lineage, masks, or transformation history. The writer accepts
#' only the standard core nD classes with attribute-free numeric and metadata
#' vectors; unsupported attributes are rejected instead of being discarded.
#' See the package's `measure-nd-v1.md` profile specification for the exact
#' table and manifest schema.
#'
#' The reader selects only the fixed payload names from the manifest. Other
#' directory entries are ignored and are not protected by the manifest. Hashes
#' detect payload changes but do not authenticate a bundle.
#'
#' @param x A structurally valid `measure_nd_tbl` or `measure_nd_list` using
#'   the standard core classes and supported attributes.
#' @param path For writing, a new local directory path whose parent already
#'   exists. For reading, a directory containing a complete bundle.
#' @param delim A comma or tab field delimiter used for all three payloads.
#' @param max_bytes A positive whole-number limit for the actual cumulative
#'   bytes read from the manifest and the three selected payloads.
#'
#' @return `write_measure_nd()` returns the normalized destination path
#'   invisibly. `read_measure_nd()` returns a `measure_nd_tbl` or
#'   `measure_nd_list` matching the root kind stored in the bundle.
#'
#' @section Bundle version 1:
#' The fixed payloads are `members.csv`, `axes.csv`, and `points.csv`, or the
#' corresponding `.tsv` files. The manifest has the exact fields `Format`,
#' `Version`, `Delimiter`, `Object-Type`, `Dimensions`, `List-Names`, and
#' `-Rows`, `-Columns`, and `-SHA256` fields for each payload. The tables store
#' member descriptors (including a list prototype at index 0), per-member axis
#' metadata and storage types, and ordered numerical points. Member, axis, and
#' point indices are explicit keys, so readers may restore order after table
#' row reordering. Double tokens preserve NA, NaN, infinities and signed zero.
#' The writer emits canonical finite decimal tokens; the reader also accepts
#' equivalent finite spellings allowed by the scalar numeric parser.
#'
#' Dimensions are limited to 2 through 1024. Existing objects with unsupported
#' attributes, non-automatic row names, or attributed numeric or metadata
#' vectors are outside this profile. The writer validates the full object
#' before creating staging files, verifies its staged bundle with the strict
#' reader, and never replaces an existing destination. A failed copy can leave
#' an incomplete destination without a manifest; the reader rejects it.
#'
#' @examples
#' measurement <- new_measure_nd_tbl(
#'   location_1 = c(1, 2, 2),
#'   location_2 = c(254L, 280L, 280L),
#'   value = c(0, -0, NA_real_),
#'   dim_names = c("time", "wavelength"),
#'   dim_units = c("min", "nm")
#' )
#' local({
#'   bundle <- tempfile("measure-nd-")
#'   on.exit(unlink(bundle, recursive = TRUE), add = TRUE)
#'   write_measure_nd(measurement, bundle)
#'   restored <- read_measure_nd(bundle)
#'   identical(measurement$location_2, restored$location_2)
#' })
#'
#' @name measure-nd-bundle
NULL

#' @rdname measure-nd-bundle
#' @export
write_measure_nd <- function(x, path, delim = c(",", "\t")) {
  delim <- rlang::arg_match(delim)
  prepared <- .nd_io_prepare(x)
  destination <- .record_io_destination(path)
  if (.record_io_path_exists(destination)) {
    cli::cli_abort("path already exists.")
  }

  stage <- .record_io_make_stage(dirname(destination), basename(destination))
  on.exit(unlink(stage, recursive = TRUE, force = TRUE), add = TRUE)

  hashes <- character(length(prepared$tables))
  names(hashes) <- names(prepared$tables)
  for (table in names(prepared$tables)) {
    filename <- .nd_io_filename(table, delim)
    staged_file <- file.path(stage, filename)
    .record_io_write_table(prepared$tables[[table]], staged_file, delim)
    bytes <- .record_io_staged_bytes(staged_file)
    hashes[[table]] <- digest::digest(bytes, algo = "sha256", serialize = FALSE)
  }

  manifest <- .nd_io_make_manifest(prepared$tables, hashes, delim, prepared)
  manifest_stage <- file.path(stage, "manifest.dcf")
  .nd_io_write_manifest(manifest, manifest_stage)
  staged_annotations <- .vocab_io_stage_sidecar(x, stage, delim)
  staged_parser <- .parser_io_stage_sidecar(x, stage, delim)

  staged_files <- c(
    "manifest.dcf",
    vapply(
      names(prepared$tables),
      .nd_io_filename,
      character(1),
      delim = delim
    ),
    staged_annotations$files,
    staged_parser$files
  )
  staged_bytes <- sum(file.info(file.path(stage, staged_files))$size)
  if (!is.finite(staged_bytes) || staged_bytes > .Machine$integer.max - 1) {
    cli::cli_abort("Staged nD bundle is too large to verify safely.")
  }
  staged <- read_measure_nd(stage, max_bytes = max(1, staged_bytes))
  if (!.nd_io_fidelity_equal(staged, x)) {
    cli::cli_abort("Staged nD bundle did not preserve the supplied object.")
  }

  if (!.record_io_reserve_destination(destination)) {
    cli::cli_abort(
      "Could not reserve the destination directory; it may have appeared during writing."
    )
  }
  for (table in names(prepared$tables)) {
    .record_io_copy_file(
      file.path(stage, .nd_io_filename(table, delim)),
      file.path(destination, .nd_io_filename(table, delim))
    )
  }
  .vocab_io_copy_sidecar(staged_annotations, stage, destination)
  .parser_io_copy_sidecar(staged_parser, stage, destination)
  .record_io_copy_file(manifest_stage, file.path(destination, "manifest.dcf"))
  invisible(destination)
}

#' @rdname measure-nd-bundle
#' @export
read_measure_nd <- function(path, max_bytes = 100 * 1024^2) {
  call <- rlang::current_env()
  max_bytes <- .record_io_max_bytes(max_bytes)
  directory <- .record_io_read_directory(path)
  manifest_path <- file.path(directory, "manifest.dcf")
  .record_io_check_member(manifest_path)
  manifest_raw <- .record_read_raw(manifest_path, max_bytes)
  remaining <- max_bytes - length(manifest_raw)
  manifest <- .nd_io_parse_manifest(manifest_raw)
  delim <- if (identical(manifest[["Delimiter"]], "csv")) "," else "\t"

  raw_tables <- vector("list", 3L)
  names(raw_tables) <- c("Members", "Axes", "Points")
  for (table in names(raw_tables)) {
    filename <- .nd_io_filename(table, delim)
    member <- file.path(directory, filename)
    .record_io_check_member(member)
    bytes <- .nd_io_read_cumulative_member(member, remaining)
    remaining <- remaining - length(bytes)
    actual_hash <- digest::digest(bytes, algo = "sha256", serialize = FALSE)
    if (!identical(actual_hash, manifest[[paste0(table, "-SHA256")]])) {
      cli::cli_abort(
        "Bundle payload hash does not match the manifest for {filename}."
      )
    }
    raw_tables[[table]] <- bytes
  }

  tables <- lapply(names(raw_tables), function(table) {
    .nd_io_parse_payload(
      raw_tables[[table]],
      table,
      delim,
      manifest,
      call = call
    )
  })
  names(tables) <- names(raw_tables)
  obj <- .nd_io_build_object(tables, manifest)
  sidecar <- .vocab_io_read_sidecar(
    directory = directory,
    delim = delim,
    remaining = remaining,
    target = obj,
    call = call
  )
  remaining <- sidecar$remaining
  if (!is.null(sidecar$annotations) && nrow(sidecar$annotations) > 0L) {
    attr(obj, "measure_annotations") <- sidecar$annotations
  }
  parser_sidecar <- .parser_io_read_sidecar(
    directory = directory,
    delim = delim,
    remaining = remaining,
    target = obj,
    call = call
  )
  if (!is.null(parser_sidecar$parser)) {
    attr(obj, "measure_parser") <- parser_sidecar$parser
  }
  obj
}

.nd_io_tbl_class <- c(
  "measure_nd_tbl",
  "measure_tbl",
  "tbl_df",
  "tbl",
  "data.frame"
)

.nd_io_list_class <- c(
  "measure_nd_list",
  "measure_list",
  "vctrs_list_of",
  "vctrs_vctr",
  "list"
)

.nd_io_table_specs <- list(
  Members = c(
    "member_index",
    "member_name",
    "member_name_missing",
    "dim_names_present",
    "dim_units_present",
    "value_type",
    "point_count"
  ),
  Axes = c(
    "member_index",
    "axis_index",
    "storage_type",
    "axis_name",
    "axis_unit"
  )
)

.nd_io_manifest_fields <- c(
  "Format",
  "Version",
  "Delimiter",
  "Object-Type",
  "Dimensions",
  "List-Names",
  unlist(
    lapply(names(.nd_io_table_specs), function(table) {
      paste0(table, c("-Rows", "-Columns", "-SHA256"))
    }),
    use.names = FALSE
  ),
  "Points-Rows",
  "Points-Columns",
  "Points-SHA256"
)

.nd_io_filename <- function(table, delim) {
  extension <- if (identical(delim, ",")) "csv" else "tsv"
  paste0(tolower(table), ".", extension)
}

.nd_io_table_columns <- function(table, ndim) {
  if (identical(table, "Points")) {
    return(c(
      "member_index",
      "point_index",
      paste0("location_", seq_len(ndim)),
      "value"
    ))
  }
  .nd_io_table_specs[[table]]
}

.nd_io_check_attributes <- function(
  x,
  allowed,
  arg,
  call = rlang::caller_env()
) {
  object_attributes <- attributes(x)
  if (is.null(object_attributes)) {
    return(invisible(NULL))
  }
  attribute_names <- names(object_attributes)
  if (
    is.null(attribute_names) ||
      length(attribute_names) != length(object_attributes) ||
      anyNA(attribute_names) ||
      anyDuplicated(attribute_names) ||
      !all(attribute_names %in% allowed)
  ) {
    cli::cli_abort(
      "{arg} has unsupported attributes for native nD interchange.",
      call = call
    )
  }
  invisible(NULL)
}

.nd_io_check_plain_vector <- function(
  x,
  type,
  arg,
  call = rlang::caller_env()
) {
  if (
    typeof(x) != type ||
      !is.null(dim(x)) ||
      !is.null(attributes(x)) ||
      is.object(x)
  ) {
    cli::cli_abort(
      "{arg} must be an attribute-free plain {type} vector.",
      call = call
    )
  }
  invisible(x)
}

.nd_io_validate_tbl <- function(
  x,
  arg = "x",
  allow_annotations = FALSE,
  call = rlang::caller_env()
) {
  if (!identical(class(x), .nd_io_tbl_class)) {
    cli::cli_abort(
      "{arg} must use the standard measure_nd_tbl class vector.",
      call = call
    )
  }
  allowed <- c(
    "class",
    "names",
    "row.names",
    "ndim",
    "dim_order",
    "dim_names",
    "dim_units"
  )
  if (isTRUE(allow_annotations)) {
    allowed <- c(allowed, "measure_annotations", "measure_parser")
  }
  .nd_io_check_attributes(x, allowed, arg, call = call)
  if (isTRUE(allow_annotations)) {
    .vocab_validate_attached(x, call = call)
    .parser_validate_attached(x, call = call)
  }
  .nd_validate_tbl(x, arg = arg)

  ndim <- attr(x, "ndim", exact = TRUE)
  if (ndim > 1024L) {
    cli::cli_abort(
      "Dimensions must not exceed 1024 for native nD interchange.",
      call = call
    )
  }
  if (!identical(row.names(x), as.character(seq_len(nrow(x))))) {
    cli::cli_abort("{arg} must have ordinary automatic row names.", call = call)
  }

  for (column in names(x)) {
    .nd_io_check_plain_vector(
      x[[column]],
      typeof(x[[column]]),
      paste0(arg, "$", column),
      call = call
    )
  }
  for (attribute in c("dim_names", "dim_units")) {
    metadata <- attr(x, attribute, exact = TRUE)
    if (!is.null(metadata)) {
      .nd_io_check_plain_vector(
        metadata,
        "character",
        paste0(arg, " attribute ", attribute),
        call = call
      )
    }
  }
  invisible(x)
}

.nd_io_validate_list <- function(x, arg = "x", call = rlang::caller_env()) {
  if (!identical(class(x), .nd_io_list_class)) {
    cli::cli_abort(
      "{arg} must use the standard measure_nd_list class vector.",
      call = call
    )
  }
  .nd_io_check_attributes(
    x,
    c("class", "names", "ptype", "measure_annotations", "measure_parser"),
    arg,
    call = call
  )
  .vocab_validate_attached(x, call = call)
  .parser_validate_attached(x, call = call)
  if (!is.list(x) || is.data.frame(x) || !is.null(dim(x))) {
    cli::cli_abort(
      "{arg} must be a one-dimensional measure_nd_list.",
      call = call
    )
  }

  member_names <- attr(x, "names", exact = TRUE)
  if (!is.null(member_names)) {
    .nd_io_check_plain_vector(
      member_names,
      "character",
      paste0(arg, " names"),
      call = call
    )
    if (length(member_names) != length(x)) {
      cli::cli_abort(
        "{arg} names must have one entry per member.",
        call = call
      )
    }
  }

  ptype <- attr(x, "ptype", exact = TRUE)
  if (is.null(ptype)) {
    cli::cli_abort(
      "{arg} must have a validated zero-row nD ptype.",
      call = call
    )
  }
  .nd_io_validate_tbl(ptype, paste0(arg, " ptype"), call = call)
  if (nrow(ptype) != 0L) {
    cli::cli_abort("{arg} ptype must have zero rows.", call = call)
  }

  for (i in seq_len(length(x))) {
    .nd_io_validate_tbl(x[[i]], paste0(arg, " member ", i), call = call)
  }
  .nd_validate_list(x)
  ptype_ndim <- attr(ptype, "ndim", exact = TRUE)
  if (length(x) > 0L) {
    member_ndims <- vapply(
      seq_len(length(x)),
      function(i) attr(x[[i]], "ndim", exact = TRUE),
      integer(1)
    )
    if (any(member_ndims != ptype_ndim)) {
      cli::cli_abort(
        "{arg} members must match the ptype dimensionality.",
        call = call
      )
    }
  }
  invisible(x)
}

.nd_io_prepare <- function(x, call = rlang::caller_env()) {
  if (identical(class(x), .nd_io_tbl_class)) {
    .nd_io_validate_tbl(x, allow_annotations = TRUE, call = call)
    descriptors <- list(list(index = 1L, object = x))
    object_type <- "tbl"
    list_names <- "absent"
    member_names <- NULL
    ndim <- attr(x, "ndim", exact = TRUE)
  } else if (identical(class(x), .nd_io_list_class)) {
    .nd_io_validate_list(x, call = call)
    ptype <- attr(x, "ptype", exact = TRUE)
    ndim <- attr(ptype, "ndim", exact = TRUE)
    member_names <- attr(x, "names", exact = TRUE)
    list_names <- if (is.null(member_names)) "absent" else "present"
    object_type <- "list"
    descriptors <- c(
      list(list(index = 0L, object = ptype)),
      lapply(seq_len(length(x)), function(i) {
        list(index = as.integer(i), object = x[[i]])
      })
    )
  } else {
    cli::cli_abort(
      "x must be a standard measure_nd_tbl or measure_nd_list.",
      call = call
    )
  }

  members <- lapply(descriptors, function(descriptor) {
    measurement <- descriptor$object
    is_prototype <- object_type == "list" && descriptor$index == 0L
    member_name <- if (object_type == "tbl" || is_prototype) {
      ""
    } else if (is.null(member_names)) {
      ""
    } else {
      .nd_io_text(member_names[[descriptor$index]])
    }
    member_name_missing <- object_type == "tbl" ||
      is_prototype ||
      is.null(member_names) ||
      is.na(member_names[[descriptor$index]])
    data.frame(
      member_index = as.character(descriptor$index),
      member_name = member_name,
      member_name_missing = if (member_name_missing) "1" else "0",
      dim_names_present = if (
        is.null(attr(measurement, "dim_names", exact = TRUE))
      ) {
        "0"
      } else {
        "1"
      },
      dim_units_present = if (
        is.null(attr(measurement, "dim_units", exact = TRUE))
      ) {
        "0"
      } else {
        "1"
      },
      value_type = typeof(measurement$value),
      point_count = as.character(nrow(measurement)),
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
  })
  members <- tibble::as_tibble(
    vctrs::vec_rbind(!!!members),
    .name_repair = "minimal"
  )

  axes <- lapply(descriptors, function(descriptor) {
    measurement <- descriptor$object
    dim_names <- attr(measurement, "dim_names", exact = TRUE)
    dim_units <- attr(measurement, "dim_units", exact = TRUE)
    data.frame(
      member_index = rep(as.character(descriptor$index), ndim),
      axis_index = as.character(seq_len(ndim)),
      storage_type = vapply(
        seq_len(ndim),
        function(axis) typeof(measurement[[paste0("location_", axis)]]),
        character(1)
      ),
      axis_name = if (is.null(dim_names)) {
        rep("", ndim)
      } else {
        .nd_io_metadata_text(dim_names)
      },
      axis_unit = if (is.null(dim_units)) {
        rep("", ndim)
      } else {
        .nd_io_metadata_text(dim_units)
      },
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
  })
  axes <- tibble::as_tibble(
    vctrs::vec_rbind(!!!axes),
    .name_repair = "minimal"
  )

  real_descriptors <- if (object_type == "tbl") {
    descriptors
  } else {
    descriptors[-1L]
  }
  point_columns <- .nd_io_table_columns("Points", ndim)
  point_parts <- lapply(real_descriptors, function(descriptor) {
    measurement <- descriptor$object
    n <- nrow(measurement)
    values <- list(
      member_index = rep(as.character(descriptor$index), n),
      point_index = as.character(seq_len(n))
    )
    for (axis in seq_len(ndim)) {
      column <- paste0("location_", axis)
      values[[column]] <- .nd_io_format_numeric(measurement[[column]])
    }
    values$value <- .nd_io_format_numeric(measurement$value)
    values
  })
  points <- if (length(point_parts) == 0L) {
    stats::setNames(
      lapply(point_columns, function(column) character()),
      point_columns
    )
  } else {
    stats::setNames(
      lapply(point_columns, function(column) {
        unlist(lapply(point_parts, `[[`, column), use.names = FALSE)
      }),
      point_columns
    )
  }
  points <- tibble::as_tibble(points, .name_repair = "minimal")

  list(
    tables = list(Members = members, Axes = axes, Points = points),
    object_type = object_type,
    list_names = list_names,
    ndim = ndim
  )
}

.nd_io_text <- function(x) {
  if (is.na(x)) "" else enc2utf8(x)
}

.nd_io_metadata_text <- function(x) {
  out <- enc2utf8(x)
  out[is.na(x)] <- ""
  out
}

.nd_io_make_manifest <- function(
  tables,
  hashes,
  delim,
  prepared,
  call = rlang::caller_env()
) {
  fields <- c(
    Format = "measure-nd",
    Version = "1",
    Delimiter = if (identical(delim, ",")) "csv" else "tsv",
    `Object-Type` = prepared$object_type,
    Dimensions = as.character(prepared$ndim),
    `List-Names` = prepared$list_names
  )
  for (table in names(tables)) {
    fields[paste0(table, "-Rows")] <- as.character(nrow(tables[[table]]))
    fields[paste0(table, "-Columns")] <- as.character(ncol(tables[[table]]))
    fields[paste0(table, "-SHA256")] <- hashes[[table]]
  }
  if (!identical(names(fields), .nd_io_manifest_fields)) {
    cli::cli_abort(
      "Internal nD bundle manifest schema is inconsistent.",
      call = call
    )
  }
  fields
}

.nd_io_write_manifest <- function(fields, path, call = rlang::caller_env()) {
  if (!identical(names(fields), .nd_io_manifest_fields)) {
    cli::cli_abort(
      "Internal nD bundle manifest schema is inconsistent.",
      call = call
    )
  }
  lines <- paste0(names(fields), ": ", unname(fields))
  con <- file(path, open = "wb")
  on.exit(close(con), add = TRUE)
  writeBin(charToRaw(paste0(paste(lines, collapse = "\n"), "\n")), con)
  invisible(path)
}

.nd_io_parse_manifest <- function(raw, call = rlang::caller_env()) {
  if (!is.raw(raw) || length(raw) == 0L || any(raw == as.raw(0))) {
    cli::cli_abort("Bundle manifest is empty or malformed.", call = call)
  }
  if (any(as.integer(raw) > 127L)) {
    cli::cli_abort(
      "Bundle manifest must contain only ASCII fields.",
      call = call
    )
  }
  text <- sub("\n$", "", rawToChar(raw))
  if (!nzchar(text)) {
    cli::cli_abort("Bundle manifest is empty or malformed.", call = call)
  }
  lines <- sub("\r$", "", strsplit(text, "\n", fixed = TRUE)[[1L]])
  field_lines <- lines[nzchar(lines) & !grepl("^[[:space:]]", lines)]
  field_keys <- sub(":.*$", "", field_lines)
  if (anyDuplicated(field_keys)) {
    cli::cli_abort("Bundle manifest has duplicate fields.", call = call)
  }
  connection <- textConnection(text, open = "r")
  on.exit(close(connection), add = TRUE)
  dcf <- tryCatch(
    read.dcf(connection, all = TRUE),
    error = function(error) {
      cli::cli_abort(
        "Bundle manifest is not a single fixed DCF record.",
        call = call
      )
    }
  )
  if (!is.data.frame(dcf) || nrow(dcf) != 1L) {
    cli::cli_abort(
      "Bundle manifest is not a single fixed DCF record.",
      call = call
    )
  }
  keys <- names(dcf)
  if (
    anyDuplicated(keys) ||
      length(keys) != length(.nd_io_manifest_fields) ||
      !setequal(keys, .nd_io_manifest_fields)
  ) {
    cli::cli_abort(
      "Bundle manifest has missing, duplicate, or unknown fields.",
      call = call
    )
  }
  fields <- unlist(dcf[1L, , drop = FALSE], use.names = TRUE)
  fields <- as.list(fields[.nd_io_manifest_fields])
  if (!identical(fields[["Format"]], "measure-nd")) {
    cli::cli_abort("Unsupported bundle format.", call = call)
  }
  if (!identical(fields[["Version"]], "1")) {
    cli::cli_abort("Unsupported measure-nd bundle version.", call = call)
  }
  if (!(fields[["Delimiter"]] %in% c("csv", "tsv"))) {
    cli::cli_abort("Unsupported bundle delimiter.", call = call)
  }
  if (!(fields[["Object-Type"]] %in% c("tbl", "list"))) {
    cli::cli_abort("Unsupported nD object type.", call = call)
  }
  if (!(fields[["List-Names"]] %in% c("absent", "present"))) {
    cli::cli_abort("Invalid List-Names manifest value.", call = call)
  }
  fields[["Dimensions"]] <- .record_io_parse_integer(
    fields[["Dimensions"]],
    "Dimensions",
    allow_missing = FALSE,
    allow_zero = FALSE,
    call = call
  )
  if (fields[["Dimensions"]] < 2L || fields[["Dimensions"]] > 1024L) {
    cli::cli_abort("Dimensions must be between 2 and 1024.", call = call)
  }
  if (
    identical(fields[["Object-Type"]], "tbl") &&
      !identical(fields[["List-Names"]], "absent")
  ) {
    cli::cli_abort(
      "A tbl bundle must declare List-Names: absent.",
      call = call
    )
  }
  for (table in c("Members", "Axes", "Points")) {
    rows_key <- paste0(table, "-Rows")
    columns_key <- paste0(table, "-Columns")
    fields[[rows_key]] <- .record_io_parse_integer(
      fields[[rows_key]],
      paste0(table, " rows"),
      allow_missing = FALSE,
      allow_zero = TRUE,
      call = call
    )
    fields[[columns_key]] <- .record_io_parse_integer(
      fields[[columns_key]],
      paste0(table, " columns"),
      allow_missing = FALSE,
      allow_zero = FALSE,
      call = call
    )
    expected_columns <- length(.nd_io_table_columns(
      table,
      fields[["Dimensions"]]
    ))
    if (fields[[columns_key]] != expected_columns) {
      cli::cli_abort(
        "Bundle manifest has an invalid field count for {table}.",
        call = call
      )
    }
    hash_key <- paste0(table, "-SHA256")
    if (!grepl("\\A[0-9a-f]{64}\\z", fields[[hash_key]], perl = TRUE)) {
      cli::cli_abort(
        "Bundle manifest has an invalid SHA256 field.",
        call = call
      )
    }
  }
  if (
    (identical(fields[["Object-Type"]], "tbl") &&
      fields[["Members-Rows"]] != 1L) ||
      (identical(fields[["Object-Type"]], "list") &&
        fields[["Members-Rows"]] < 1L)
  ) {
    cli::cli_abort(
      "Bundle manifest has an invalid member descriptor count.",
      call = call
    )
  }
  fields
}

.nd_io_read_cumulative_member <- function(
  path,
  remaining,
  call = rlang::caller_env()
) {
  if (remaining > 0L) {
    return(.record_read_raw(path, remaining, call = call))
  }
  con <- file(path, open = "rb")
  on.exit(close(con), add = TRUE)
  probe <- readBin(con, what = "raw", n = 1L)
  if (length(probe) > 0L) {
    cli::cli_abort("Bundle exceeds max_bytes while reading.", call = call)
  }
  raw()
}

.nd_io_parse_payload <- function(
  raw,
  table,
  delim,
  manifest,
  call = rlang::caller_env()
) {
  parsed <- .record_parse_delim(raw, delim, call = call)
  expected_columns <- .nd_io_table_columns(table, manifest[["Dimensions"]])
  if (!identical(names(parsed), expected_columns)) {
    cli::cli_abort(
      "Bundle payload has unexpected columns for {table}.",
      call = call
    )
  }
  if (nrow(parsed) != manifest[[paste0(table, "-Rows")]]) {
    cli::cli_abort(
      "Bundle payload row count does not match the manifest for {table}.",
      call = call
    )
  }
  if (ncol(parsed) != manifest[[paste0(table, "-Columns")]]) {
    cli::cli_abort(
      "Bundle payload column count does not match the manifest for {table}.",
      call = call
    )
  }
  parsed
}

.nd_io_parse_flag <- function(x, field, call = rlang::caller_env()) {
  if (!is.character(x) || anyNA(x) || !all(x %in% c("0", "1"))) {
    cli::cli_abort("Invalid flag in {field}.", call = call)
  }
  x == "1"
}

.nd_io_parse_key <- function(
  x,
  field,
  allow_zero = FALSE,
  call = rlang::caller_env()
) {
  parsed <- .record_io_parse_integer(
    x,
    field,
    allow_missing = FALSE,
    allow_zero = allow_zero,
    call = call
  )
  if (anyNA(parsed)) {
    cli::cli_abort("Invalid key in {field}.", call = call)
  }
  parsed
}

.nd_io_build_object <- function(tables, manifest, call = rlang::caller_env()) {
  ndim <- manifest[["Dimensions"]]
  members <- tables$Members
  axes <- tables$Axes
  points <- tables$Points
  object_type <- manifest[["Object-Type"]]
  is_list <- identical(object_type, "list")

  member_index <- .nd_io_parse_key(
    members$member_index,
    "members.member_index",
    allow_zero = TRUE,
    call = call
  )
  member_name_missing <- .nd_io_parse_flag(
    members$member_name_missing,
    "members.member_name_missing",
    call = call
  )
  dim_names_present <- .nd_io_parse_flag(
    members$dim_names_present,
    "members.dim_names_present",
    call = call
  )
  dim_units_present <- .nd_io_parse_flag(
    members$dim_units_present,
    "members.dim_units_present",
    call = call
  )
  point_count <- .nd_io_parse_key(
    members$point_count,
    "members.point_count",
    allow_zero = TRUE,
    call = call
  )
  if (
    !all(members$value_type %in% c("integer", "double")) ||
      anyNA(members$value_type)
  ) {
    cli::cli_abort("members.value_type must be integer or double.", call = call)
  }
  if (any(member_name_missing & members$member_name != "")) {
    cli::cli_abort(
      "Missing member names must have blank member_name cells.",
      call = call
    )
  }
  prototype_row <- if (is_list) which(member_index == 0L) else integer()
  real_rows <- which(member_index > 0L)
  n_real <- length(real_rows)
  if (is_list) {
    if (
      length(prototype_row) != 1L ||
        !member_name_missing[[prototype_row]] ||
        members$member_name[[prototype_row]] != "" ||
        point_count[[prototype_row]] != 0L ||
        n_real != nrow(members) - 1L
    ) {
      cli::cli_abort(
        "Invalid list prototype descriptor in members table.",
        call = call
      )
    }
    expected_member_index <- seq_len(n_real)
    if (!identical(sort(member_index[real_rows]), expected_member_index)) {
      cli::cli_abort(
        "List member indices must be contiguous from 1.",
        call = call
      )
    }
    descriptor_order <- c(
      prototype_row,
      real_rows[order(member_index[real_rows])]
    )
  } else {
    if (
      nrow(members) != 1L ||
        !identical(member_index, 1L) ||
        !member_name_missing[[1L]] ||
        members$member_name[[1L]] != ""
    ) {
      cli::cli_abort(
        "A tbl bundle must have one unnamed member descriptor at index 1.",
        call = call
      )
    }
    descriptor_order <- 1L
  }
  members <- members[descriptor_order, , drop = FALSE]
  member_index <- member_index[descriptor_order]
  member_name_missing <- member_name_missing[descriptor_order]
  dim_names_present <- dim_names_present[descriptor_order]
  dim_units_present <- dim_units_present[descriptor_order]
  point_count <- point_count[descriptor_order]

  if (!is_list && manifest[["List-Names"]] != "absent") {
    cli::cli_abort("A tbl bundle must not declare list names.", call = call)
  }
  if (is_list && identical(manifest[["List-Names"]], "absent")) {
    if (
      !all(member_name_missing[-1L]) ||
        !all(members$member_name[-1L] == "")
    ) {
      cli::cli_abort(
        "An unnamed list must have missing blank member names.",
        call = call
      )
    }
  }

  axis_member_index <- .nd_io_parse_key(
    axes$member_index,
    "axes.member_index",
    allow_zero = TRUE,
    call = call
  )
  axis_index <- .nd_io_parse_key(
    axes$axis_index,
    "axes.axis_index",
    call = call
  )
  if (
    !all(axes$storage_type %in% c("integer", "double")) ||
      anyNA(axes$storage_type)
  ) {
    cli::cli_abort("axes.storage_type must be integer or double.", call = call)
  }
  n_descriptors <- nrow(members)
  expected_axes_rows <- as.double(n_descriptors) * as.double(ndim)
  if (expected_axes_rows > .Machine$integer.max) {
    cli::cli_abort(
      "Axis reference count exceeds the supported range.",
      call = call
    )
  }
  if (nrow(axes) != expected_axes_rows) {
    cli::cli_abort(
      "Axes table does not contain one row per descriptor and dimension.",
      call = call
    )
  }
  axis_keys <- paste(axis_member_index, axis_index, sep = ":")
  expected_axis_keys <- unlist(
    lapply(member_index, function(index) {
      paste(index, seq_len(ndim), sep = ":")
    }),
    use.names = FALSE
  )
  if (
    anyDuplicated(axis_keys) ||
      length(axis_keys) != length(expected_axis_keys) ||
      !setequal(axis_keys, expected_axis_keys)
  ) {
    cli::cli_abort(
      "Axes table has missing, duplicate, or orphan axis references.",
      call = call
    )
  }
  axes$member_index <- axis_member_index
  axes$axis_index <- axis_index

  axis_data <- vector("list", n_descriptors)
  for (i in seq_len(n_descriptors)) {
    descriptor_index <- member_index[[i]]
    selected <- which(axes$member_index == descriptor_index)
    selected <- selected[order(axes$axis_index[selected])]
    axis_names <- axes$axis_name[selected]
    axis_units <- axes$axis_unit[selected]
    if (!dim_names_present[[i]] && any(axis_names != "")) {
      cli::cli_abort(
        "Absent dim_names metadata must have blank axes.axis_name cells.",
        call = call
      )
    }
    if (!dim_units_present[[i]] && any(axis_units != "")) {
      cli::cli_abort(
        "Absent dim_units metadata must have blank axes.axis_unit cells.",
        call = call
      )
    }
    dim_names <- if (dim_names_present[[i]]) {
      .nd_io_blank_to_missing(axis_names)
    } else {
      NULL
    }
    dim_units <- if (dim_units_present[[i]]) {
      .nd_io_blank_to_missing(axis_units)
    } else {
      NULL
    }
    .nd_check_dim_metadata(dim_names, "dim_names", ndim, unique = TRUE)
    .nd_check_dim_metadata(dim_units, "dim_units", ndim)
    axis_data[[i]] <- list(
      storage_type = axes$storage_type[selected],
      dim_names = dim_names,
      dim_units = dim_units
    )
  }

  point_member_index <- .nd_io_parse_key(
    points$member_index,
    "points.member_index",
    call = call
  )
  point_index <- .nd_io_parse_key(
    points$point_index,
    "points.point_index",
    call = call
  )
  real_member_indices <- member_index[
    if (is_list) -1L else seq_along(member_index)
  ]
  if (!all(point_member_index %in% real_member_indices)) {
    cli::cli_abort(
      "Points table contains orphan or prototype point references.",
      call = call
    )
  }
  if (
    sum(as.double(point_count[if (is_list) -1L else seq_along(point_count)])) !=
      nrow(points)
  ) {
    cli::cli_abort(
      "Member point_count values do not sum to the points row count.",
      call = call
    )
  }

  descriptor_start <- if (is_list) 2L else 1L
  output_positions <- if (descriptor_start > n_descriptors) {
    integer()
  } else {
    seq.int(descriptor_start, n_descriptors)
  }
  point_groups <- vector("list", length(output_positions))
  for (position in seq_along(output_positions)) {
    i <- output_positions[[position]]
    expected_index <- member_index[[i]]
    selected <- which(point_member_index == expected_index)
    if (length(selected) != point_count[[i]]) {
      cli::cli_abort(
        "members.point_count does not match point references.",
        call = call
      )
    }
    ordered <- selected[order(point_index[selected])]
    actual_indices <- point_index[ordered]
    if (!identical(actual_indices, seq_len(length(selected)))) {
      cli::cli_abort(
        "Point indices must be unique and contiguous within each member.",
        call = call
      )
    }
    point_groups[[position]] <- ordered
  }

  prototype <- NULL
  if (is_list) {
    prototype_data <- axis_data[[1L]]
    prototype <- .nd_io_new_tbl(
      lapply(prototype_data$storage_type, .nd_io_empty_numeric),
      value = .nd_io_empty_numeric(members$value_type[[1L]]),
      dim_names = prototype_data$dim_names,
      dim_units = prototype_data$dim_units
    )
  }

  output_members <- vector("list", length(output_positions))
  output_names <- if (is_list && manifest[["List-Names"]] == "present") {
    rep(NA_character_, n_descriptors - 1L)
  } else {
    NULL
  }
  for (position in seq_along(output_positions)) {
    i <- output_positions[[position]]
    output_index <- position
    expected_index <- member_index[[i]]
    ordered <- point_groups[[position]]
    numeric_columns <- vector("list", ndim + 1L)
    for (axis in seq_len(ndim)) {
      column <- paste0("location_", axis)
      type <- axis_data[[i]]$storage_type[[axis]]
      numeric_columns[[axis]] <- .nd_io_parse_numeric(
        points[[column]][ordered],
        type,
        paste0("points.", column, " for member ", expected_index),
        call = call
      )
    }
    numeric_columns[[ndim + 1L]] <- .nd_io_parse_numeric(
      points$value[ordered],
      members$value_type[[i]],
      paste0("points.value for member ", expected_index),
      call = call
    )
    measurement <- .nd_io_new_tbl(
      numeric_columns[seq_len(ndim)],
      value = numeric_columns[[ndim + 1L]],
      dim_names = axis_data[[i]]$dim_names,
      dim_units = axis_data[[i]]$dim_units
    )
    output_members[[output_index]] <- measurement
    if (!is.null(output_names)) {
      if (member_name_missing[[i]]) {
        output_names[[output_index]] <- NA_character_
      } else {
        output_names[[output_index]] <- enc2utf8(members$member_name[[i]])
      }
    }
  }

  if (!is_list) {
    return(output_members[[1L]])
  }
  out <- vctrs::new_list_of(
    output_members,
    ptype = prototype,
    class = c("measure_nd_list", "measure_list")
  )
  if (!is.null(output_names)) {
    attr(out, "names") <- output_names
  }
  out
}

.nd_io_blank_to_missing <- function(x) {
  x[x == ""] <- NA_character_
  x
}

.nd_io_empty_numeric <- function(type) {
  if (identical(type, "integer")) integer() else double()
}

.nd_io_new_tbl <- function(locations, value, dim_names, dim_units) {
  names(locations) <- paste0("location_", seq_along(locations))
  arguments <- c(
    locations,
    list(value = value, dim_names = dim_names, dim_units = dim_units)
  )
  do.call(new_measure_nd_tbl, arguments)
}

.nd_io_numeric_equal <- function(x, y) {
  if (!identical(typeof(x), typeof(y)) || length(x) != length(y)) {
    return(FALSE)
  }
  if (typeof(x) == "integer") {
    return(identical(x, y))
  }
  if (typeof(x) != "double") {
    return(FALSE)
  }
  state <- function(value) {
    out <- rep("finite", length(value))
    out[is.na(value) & !is.nan(value)] <- "NA"
    out[is.nan(value)] <- "NaN"
    out[is.infinite(value) & value > 0] <- "Inf"
    out[is.infinite(value) & value < 0] <- "-Inf"
    out
  }
  if (!identical(state(x), state(y))) {
    return(FALSE)
  }
  finite <- is.finite(x)
  if (!any(finite)) {
    return(TRUE)
  }
  finite_bytes <- function(value) {
    connection <- rawConnection(raw(), open = "wb")
    on.exit(close(connection), add = TRUE)
    writeBin(value, connection, size = 8L, endian = "little")
    rawConnectionValue(connection)
  }
  identical(finite_bytes(x[finite]), finite_bytes(y[finite]))
}

.nd_io_character_equal <- function(x, y) {
  if (is.null(x) || is.null(y)) {
    return(is.null(x) && is.null(y))
  }
  if (!is.character(x) || !is.character(y) || length(x) != length(y)) {
    return(FALSE)
  }
  missing_x <- is.na(x)
  missing_y <- is.na(y)
  identical(missing_x, missing_y) &&
    identical(enc2utf8(x[!missing_x]), enc2utf8(y[!missing_y]))
}

.nd_io_tbl_equal <- function(x, y) {
  if (
    !identical(class(x), class(y)) ||
      !identical(names(x), names(y)) ||
      nrow(x) != nrow(y) ||
      !identical(
        attr(x, "ndim", exact = TRUE),
        attr(y, "ndim", exact = TRUE)
      ) ||
      !.nd_io_character_equal(
        attr(x, "dim_names", exact = TRUE),
        attr(y, "dim_names", exact = TRUE)
      ) ||
      !.nd_io_character_equal(
        attr(x, "dim_units", exact = TRUE),
        attr(y, "dim_units", exact = TRUE)
      )
  ) {
    return(FALSE)
  }
  all(vapply(
    names(x),
    function(column) {
      .nd_io_numeric_equal(x[[column]], y[[column]])
    },
    logical(1)
  ))
}

.nd_io_fidelity_equal <- function(x, y) {
  if (
    !identical(
      attr(x, "measure_annotations", exact = TRUE),
      attr(y, "measure_annotations", exact = TRUE)
    ) ||
      !identical(
        attr(x, "measure_parser", exact = TRUE),
        attr(y, "measure_parser", exact = TRUE)
      )
  ) {
    return(FALSE)
  }
  if (
    identical(class(x), .nd_io_tbl_class) &&
      identical(class(y), .nd_io_tbl_class)
  ) {
    return(.nd_io_tbl_equal(x, y))
  }
  if (
    !identical(class(x), .nd_io_list_class) ||
      !identical(class(y), .nd_io_list_class) ||
      length(x) != length(y) ||
      !.nd_io_character_equal(
        attr(x, "names", exact = TRUE),
        attr(y, "names", exact = TRUE)
      )
  ) {
    return(FALSE)
  }
  x_ptype <- attr(x, "ptype", exact = TRUE)
  y_ptype <- attr(y, "ptype", exact = TRUE)
  if (!.nd_io_tbl_equal(x_ptype, y_ptype)) {
    return(FALSE)
  }
  all(vapply(
    seq_len(length(x)),
    function(i) {
      .nd_io_tbl_equal(x[[i]], y[[i]])
    },
    logical(1)
  ))
}
