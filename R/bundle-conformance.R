# ==============================================================================
# Native Bundle Conformance Checker (#232)
#
# Validates a native bundle directory (written by R or by any external language)
# against the `measure-record`, `measure-nd`, or `measure-acquisition` v1
# profile specification, plus optional vocabulary annotations (#231) and parser
# declarations (#232).
#
# Reports structured violations with `severity`, `table`, `key`, `rule`, and
# `message`. Passing this check establishes structural conformance only; it
# makes no claim that an external parser read its instrument file accurately.
# ==============================================================================

#' Check a native measurement bundle for structural conformance
#'
#' Validates a bundle directory produced by `measure` or by an externally
#' maintained parser in any language against the native `measure-record`,
#' `measure-nd`, or `measure-acquisition` profile specification. Every detected
#' violation is returned with the table, key, and rule involved.
#'
#' Passing `check_measure_bundle()` establishes **structural validity only**.
#' It verifies manifests, byte limits, SHA-256 payload digests, column schemas,
#' keys, foreign-key references, numeric encodings, vocabulary annotations, and
#' parser declarations. It does not establish whether an external parser read
#' the original instrument file accurately.
#'
#' @param path Directory path containing the native bundle to check.
#' @param profile Expected profile: `"auto"` (detect from `manifest.dcf`),
#'   `"measure-record"`, `"measure-nd"`, or `"measure-acquisition"`.
#' @param require_parser Logical. If `TRUE`, reports a
#'   `"missing_parser_declaration"` violation when the bundle does not carry a
#'   valid parser declaration sidecar.
#' @param max_bytes Positive whole-number cumulative byte limit across all
#'   bundle files read.
#'
#' @return An S3 list of class `measure_bundle_check` with components:
#'   - `valid`: logical scalar (`TRUE` when `violations` has zero `"error"`
#'     rows).
#'   - `path`: normalized bundle path (or original `path` if missing).
#'   - `profile`: detected or requested profile name (`NA_character_` if
#'     undetermined).
#'   - `profile_version`: declared version string (`NA_character_` if missing).
#'   - `supported_versions`: character vector of versions supported for
#'     `profile`.
#'   - `has_annotations`: logical scalar indicating whether valid annotations
#'     were present.
#'   - `has_parser_declaration`: logical scalar indicating whether a valid
#'     parser declaration was present.
#'   - `parser`: parsed [measure_parser_declaration()] or `NULL`.
#'   - `violations`: tibble with columns `severity`, `table`, `key`, `rule`,
#'     and `message`.
#'
#' @examples
#' fixture <- system.file(
#'   "extdata",
#'   "conformance",
#'   "valid-scalar",
#'   package = "measure"
#' )
#' if (nzchar(fixture)) {
#'   check_measure_bundle(fixture, require_parser = TRUE)
#' }
#'
#' @seealso [measure_parser_declaration()], [measure_bundle_checker_script()],
#'   [read_measure_record()], [read_measure_nd()], [read_measure_acquisition()]
#' @export
check_measure_bundle <- function(
  path,
  profile = c("auto", "measure-record", "measure-nd", "measure-acquisition"),
  require_parser = FALSE,
  max_bytes = 100 * 1024^2
) {
  call <- rlang::current_env()
  profile_arg <- rlang::arg_match(profile, error_call = call)
  if (
    !is.logical(require_parser) ||
      length(require_parser) != 1L ||
      is.na(require_parser)
  ) {
    cli::cli_abort(
      "{.arg require_parser} must be {.code TRUE} or {.code FALSE}.",
      call = call
    )
  }
  max_bytes <- .record_io_max_bytes(max_bytes, call = call)

  violations <- list()
  add_violation <- function(
    rule,
    message,
    table = NA_character_,
    key = NA_character_,
    severity = "error"
  ) {
    violations[[length(violations) + 1L]] <<- tibble::tibble(
      severity = severity,
      table = as.character(table),
      key = as.character(key),
      rule = as.character(rule),
      message = as.character(message)
    )
  }

  make_result <- function(
    norm_path,
    detected_profile = NA_character_,
    detected_version = NA_character_,
    has_annotations = FALSE,
    has_parser = FALSE,
    parser = NULL
  ) {
    viol_tbl <- if (length(violations) == 0L) {
      tibble::tibble(
        severity = character(),
        table = character(),
        key = character(),
        rule = character(),
        message = character()
      )
    } else {
      dplyr::bind_rows(violations)
    }
    supported <- if (
      !is.na(detected_profile) &&
        detected_profile %in% names(.parser_supported_profiles)
    ) {
      .parser_supported_profiles[[detected_profile]]
    } else {
      character()
    }
    structure(
      list(
        valid = !any(viol_tbl$severity == "error"),
        path = norm_path,
        profile = detected_profile,
        profile_version = detected_version,
        supported_versions = supported,
        has_annotations = has_annotations,
        has_parser_declaration = has_parser,
        parser = parser,
        violations = viol_tbl
      ),
      class = "measure_bundle_check"
    )
  }

  # 1. Directory check
  if (
    !is.character(path) || length(path) != 1L || is.na(path) || !nzchar(path)
  ) {
    add_violation(
      rule = "invalid_bundle_path",
      table = "bundle",
      key = NA_character_,
      message = "Bundle path must be a single non-empty directory path."
    )
    return(make_result(NA_character_))
  }
  expanded <- path.expand(path)
  if (!dir.exists(expanded)) {
    add_violation(
      rule = "missing_bundle_directory",
      table = "bundle",
      key = expanded,
      message = paste0("Bundle directory does not exist: ", expanded)
    )
    return(make_result(expanded))
  }
  directory <- normalizePath(expanded, mustWork = TRUE)

  # 2. Primary manifest presence & raw DCF inspection
  manifest_path <- file.path(directory, "manifest.dcf")
  if (.record_io_is_symlink(manifest_path)) {
    add_violation(
      rule = "symlink_member_forbidden",
      table = "manifest.dcf",
      key = "manifest.dcf",
      message = "manifest.dcf must not be a symbolic link."
    )
    return(make_result(directory))
  }
  if (
    !isTRUE(
      fs::file_info(manifest_path, follow = FALSE, fail = FALSE)$type == "file"
    )
  ) {
    add_violation(
      rule = "missing_manifest",
      table = "manifest.dcf",
      key = "manifest.dcf",
      message = "Bundle is missing required regular file manifest.dcf."
    )
    return(make_result(directory))
  }

  manifest_raw <- tryCatch(
    .record_read_raw(manifest_path, max_bytes),
    error = function(e) {
      add_violation(
        rule = "max_bytes_exceeded",
        table = "manifest.dcf",
        key = "manifest.dcf",
        message = conditionMessage(e)
      )
      NULL
    }
  )
  if (is.null(manifest_raw)) {
    return(make_result(directory))
  }

  raw_dcf <- .conformance_read_raw_dcf(manifest_raw)
  if (!isTRUE(raw_dcf$ok)) {
    add_violation(
      rule = raw_dcf$rule,
      table = "manifest.dcf",
      key = raw_dcf$key,
      message = raw_dcf$message
    )
    return(make_result(directory))
  }

  fields <- raw_dcf$fields
  detected_format <- if ("Format" %in% names(fields)) {
    fields[["Format"]]
  } else {
    NA_character_
  }
  detected_version <- if ("Version" %in% names(fields)) {
    fields[["Version"]]
  } else {
    NA_character_
  }
  detected_delim_name <- if ("Delimiter" %in% names(fields)) {
    fields[["Delimiter"]]
  } else {
    NA_character_
  }

  if (
    is.na(detected_format) ||
      !(detected_format %in% names(.parser_supported_profiles))
  ) {
    add_violation(
      rule = "unsupported_profile_format",
      table = "manifest.dcf",
      key = "Format",
      message = paste0(
        "Unsupported or missing Format in manifest.dcf: ",
        if (is.na(detected_format)) "<missing>" else detected_format,
        ". Expected one of: ",
        paste(names(.parser_supported_profiles), collapse = ", "),
        "."
      )
    )
    return(make_result(directory, detected_format, detected_version))
  }

  if (
    !identical(profile_arg, "auto") && !identical(detected_format, profile_arg)
  ) {
    add_violation(
      rule = "profile_mismatch",
      table = "manifest.dcf",
      key = "Format",
      message = paste0(
        "Expected profile '",
        profile_arg,
        "' but manifest.dcf declares '",
        detected_format,
        "'."
      )
    )
  }

  supported_versions <- .parser_supported_profiles[[detected_format]]
  if (is.na(detected_version) || !(detected_version %in% supported_versions)) {
    add_violation(
      rule = "unsupported_profile_version",
      table = "manifest.dcf",
      key = "Version",
      message = paste0(
        "Declared Version '",
        if (is.na(detected_version)) "<missing>" else detected_version,
        "' for profile '",
        detected_format,
        "' is not supported; supported versions: ",
        paste(supported_versions, collapse = ", "),
        "."
      )
    )
    return(make_result(directory, detected_format, detected_version))
  }

  if (
    is.na(detected_delim_name) || !(detected_delim_name %in% c("csv", "tsv"))
  ) {
    add_violation(
      rule = "unsupported_delimiter",
      table = "manifest.dcf",
      key = "Delimiter",
      message = "manifest.dcf Delimiter must be 'csv' or 'tsv'."
    )
    return(make_result(directory, detected_format, detected_version))
  }
  delim <- if (identical(detected_delim_name, "csv")) "," else "\t"

  # 3. Profile-specific manifest, payload file, hash, header, and row checks
  .conformance_check_payloads(
    directory = directory,
    profile = detected_format,
    fields = fields,
    delim = delim,
    add_violation = add_violation
  )

  # 4. If structural payload checks succeeded, run full profile reader for
  #    semantic, key, foreign-key, numeric, annotation, and parser checks
  has_annotations <- FALSE
  has_parser <- FALSE
  parsed_parser <- NULL

  if (length(violations) == 0L) {
    loaded <- tryCatch(
      {
        if (identical(detected_format, "measure-record")) {
          read_measure_record(directory, max_bytes = max_bytes)
        } else if (identical(detected_format, "measure-nd")) {
          read_measure_nd(directory, max_bytes = max_bytes)
        } else {
          read_measure_acquisition(directory, max_bytes = max_bytes)
        }
      },
      error = function(e) {
        classified <- .conformance_classify_error(conditionMessage(e))
        add_violation(
          rule = classified$rule,
          table = classified$table,
          key = classified$key,
          message = conditionMessage(e)
        )
        NULL
      }
    )

    if (!is.null(loaded)) {
      has_annotations <- nrow(measure_annotations(loaded)) > 0L
      parsed_parser <- measure_parser(loaded)
      has_parser <- !is.null(parsed_parser)
    }
  } else {
    # Even when primary payloads failed, still report sidecar presence/issues
    if (
      .record_io_path_exists(file.path(directory, .parser_io_manifest_name))
    ) {
      has_parser <- TRUE
    }
    if (.record_io_path_exists(file.path(directory, .vocab_io_manifest_name))) {
      has_annotations <- TRUE
    }
  }

  if (isTRUE(require_parser) && !isTRUE(has_parser)) {
    # Avoid duplicating if a parser sidecar error was already recorded
    existing_rules <- vapply(violations, function(v) v$rule, character(1))
    if (!any(grepl("parser", existing_rules, fixed = TRUE))) {
      add_violation(
        rule = "missing_parser_declaration",
        table = "Parser",
        key = .parser_io_manifest_name,
        message = "Bundle does not contain a parser declaration sidecar (parser-manifest.dcf + parser.csv/tsv)."
      )
    }
  }

  make_result(
    norm_path = directory,
    detected_profile = detected_format,
    detected_version = detected_version,
    has_annotations = has_annotations,
    has_parser = has_parser,
    parser = parsed_parser
  )
}

#' Test whether an object is a bundle conformance check result
#'
#' @param x Object to test.
#'
#' @return `TRUE` if `x` inherits from `measure_bundle_check`, otherwise
#'   `FALSE`.
#'
#' @export
is_measure_bundle_check <- function(x) {
  inherits(x, "measure_bundle_check")
}

#' Locate the command-line bundle conformance script
#'
#' Returns the path to the installed `check-measure-bundle.R` script that runs
#' [check_measure_bundle()] from the command line (`Rscript`).
#'
#' @return Single character file path to `inst/scripts/check-measure-bundle.R`.
#'
#' @examples
#' measure_bundle_checker_script()
#'
#' @seealso [check_measure_bundle()]
#' @export
measure_bundle_checker_script <- function() {
  system.file(
    "scripts",
    "check-measure-bundle.R",
    package = "measure",
    mustWork = TRUE
  )
}

#' @rdname check_measure_bundle
#' @param x A `measure_bundle_check` object to print.
#' @param ... Additional arguments; currently unused.
#' @export
print.measure_bundle_check <- function(x, ...) {
  status <- if (isTRUE(x$valid)) "PASS" else "FAIL"
  cat("<measure_bundle_check [", status, "]>\n", sep = "")
  cat("  Path: ", x$path %||% "<none>", "\n", sep = "")
  if (!is.na(x$profile)) {
    cat(
      "  Profile: ",
      x$profile,
      " v",
      if (is.na(x$profile_version)) "?" else x$profile_version,
      "\n",
      sep = ""
    )
  }
  cat(
    "  Annotations: ",
    if (isTRUE(x$has_annotations)) "present" else "absent",
    "\n",
    sep = ""
  )
  if (isTRUE(x$has_parser_declaration) && !is.null(x$parser)) {
    cat(
      "  Parser: ",
      x$parser$parser_name,
      " ",
      x$parser$parser_version,
      "\n",
      sep = ""
    )
  } else {
    cat(
      "  Parser: ",
      if (isTRUE(x$has_parser_declaration)) "present" else "absent",
      "\n",
      sep = ""
    )
  }
  cat("  Violations: ", nrow(x$violations), "\n", sep = "")
  if (nrow(x$violations) > 0L) {
    for (i in seq_len(nrow(x$violations))) {
      v <- x$violations[i, , drop = FALSE]
      loc <- paste(
        stats::na.omit(c(v$table, v$key)),
        collapse = " / "
      )
      cat(
        "    - [",
        v$rule,
        "] ",
        if (nzchar(loc)) paste0("(", loc, ") ") else "",
        v$message,
        "\n",
        sep = ""
      )
    }
  }
  invisible(x)
}

#' @rdname check_measure_bundle
#' @param object A `measure_bundle_check` object to summarize.
#' @export
summary.measure_bundle_check <- function(object, ...) {
  tibble::tibble(
    valid = object$valid,
    profile = object$profile,
    profile_version = object$profile_version,
    has_annotations = object$has_annotations,
    has_parser_declaration = object$has_parser_declaration,
    n_violations = nrow(object$violations),
    n_errors = sum(object$violations$severity == "error"),
    n_warnings = sum(object$violations$severity == "warning")
  )
}

#' Tidy a bundle conformance check result
#'
#' @param x A `measure_bundle_check` object.
#' @param ... Additional arguments; currently unused.
#'
#' @return The `violations` tibble with columns `severity`, `table`, `key`,
#'   `rule`, and `message`.
#'
#' @export
tidy.measure_bundle_check <- function(x, ...) {
  x$violations
}

# ==============================================================================
# Internal Conformance Helpers
# ==============================================================================

.conformance_read_raw_dcf <- function(raw) {
  if (!is.raw(raw) || length(raw) == 0L || any(raw == as.raw(0))) {
    return(list(
      ok = FALSE,
      rule = "malformed_manifest",
      key = "manifest.dcf",
      message = "manifest.dcf is empty or contains NUL bytes."
    ))
  }
  if (any(as.integer(raw) > 127L)) {
    return(list(
      ok = FALSE,
      rule = "non_ascii_manifest",
      key = "manifest.dcf",
      message = "manifest.dcf must contain ASCII characters only."
    ))
  }
  text <- sub("\n$", "", rawToChar(raw))
  if (!nzchar(text)) {
    return(list(
      ok = FALSE,
      rule = "malformed_manifest",
      key = "manifest.dcf",
      message = "manifest.dcf is empty."
    ))
  }
  lines <- sub("\r$", "", strsplit(text, "\n", fixed = TRUE)[[1L]])
  field_lines <- lines[nzchar(lines) & !grepl("^[[:space:]]", lines)]
  field_keys <- sub(":.*$", "", field_lines)
  if (anyDuplicated(field_keys)) {
    dup <- field_keys[duplicated(field_keys)][[1L]]
    return(list(
      ok = FALSE,
      rule = "duplicate_manifest_field",
      key = dup,
      message = paste0("manifest.dcf has duplicate field '", dup, "'.")
    ))
  }
  con <- textConnection(text, open = "r")
  on.exit(close(con), add = TRUE)
  dcf <- tryCatch(read.dcf(con, all = TRUE), error = function(e) NULL)
  if (!is.data.frame(dcf) || nrow(dcf) != 1L) {
    return(list(
      ok = FALSE,
      rule = "malformed_manifest",
      key = "manifest.dcf",
      message = "manifest.dcf is not a single fixed DCF record."
    ))
  }
  fields <- unlist(dcf[1L, , drop = FALSE], use.names = TRUE)
  list(ok = TRUE, fields = fields)
}

.conformance_check_payloads <- function(
  directory,
  profile,
  fields,
  delim,
  add_violation
) {
  expected_manifest_keys <- switch(
    profile,
    "measure-record" = .record_io_manifest_fields,
    "measure-nd" = .nd_io_manifest_fields,
    "measure-acquisition" = .acquisition_io_manifest_fields
  )

  missing_keys <- setdiff(expected_manifest_keys, names(fields))
  extra_keys <- setdiff(names(fields), expected_manifest_keys)
  for (k in missing_keys) {
    add_violation(
      rule = "missing_manifest_field",
      table = "manifest.dcf",
      key = k,
      message = paste0("manifest.dcf is missing required field '", k, "'.")
    )
  }
  for (k in extra_keys) {
    add_violation(
      rule = "unknown_manifest_field",
      table = "manifest.dcf",
      key = k,
      message = paste0("manifest.dcf has unknown field '", k, "'.")
    )
  }
  if (length(missing_keys) > 0L || length(extra_keys) > 0L) {
    return(invisible(NULL))
  }

  tables <- switch(
    profile,
    "measure-record" = names(.record_io_table_specs),
    "measure-nd" = c("Members", "Axes", "Points"),
    "measure-acquisition" = names(.acquisition_io_table_specs)
  )

  ndim <- NULL
  if (identical(profile, "measure-nd")) {
    ndim_val <- suppressWarnings(as.integer(fields[["Dimensions"]]))
    if (is.na(ndim_val) || ndim_val < 2L || ndim_val > 1024L) {
      add_violation(
        rule = "invalid_nd_dimensions",
        table = "manifest.dcf",
        key = "Dimensions",
        message = "Dimensions must be an integer between 2 and 1024."
      )
      return(invisible(NULL))
    }
    ndim <- ndim_val
  }

  for (table in tables) {
    filename <- switch(
      profile,
      "measure-record" = .record_io_filename(table, delim),
      "measure-nd" = .nd_io_filename(table, delim),
      "measure-acquisition" = .acquisition_io_filename(table, delim)
    )
    member_path <- file.path(directory, filename)
    if (.record_io_is_symlink(member_path)) {
      add_violation(
        rule = "symlink_member_forbidden",
        table = table,
        key = filename,
        message = paste0(
          "Payload file ",
          filename,
          " must not be a symbolic link."
        )
      )
      next
    }
    if (
      !isTRUE(
        fs::file_info(member_path, follow = FALSE, fail = FALSE)$type == "file"
      )
    ) {
      add_violation(
        rule = "missing_payload_file",
        table = table,
        key = filename,
        message = paste0("Missing required payload file ", filename, ".")
      )
      next
    }

    expected_sha <- fields[[paste0(table, "-SHA256")]]
    if (!grepl("\\A[0-9a-f]{64}\\z", expected_sha, perl = TRUE)) {
      add_violation(
        rule = "invalid_manifest_sha256",
        table = "manifest.dcf",
        key = paste0(table, "-SHA256"),
        message = paste0("Invalid SHA-256 format for ", table, "-SHA256.")
      )
      next
    }

    size <- file.info(member_path)$size
    bytes <- .record_read_raw(member_path, max(1L, as.integer(size)))
    actual_sha <- digest::digest(bytes, algo = "sha256", serialize = FALSE)
    if (!identical(actual_sha, expected_sha)) {
      add_violation(
        rule = "payload_hash_mismatch",
        table = table,
        key = paste0(table, "-SHA256"),
        message = paste0(
          "SHA-256 mismatch for ",
          filename,
          " (expected ",
          expected_sha,
          ", got ",
          actual_sha,
          ")."
        )
      )
      next
    }

    parsed <- tryCatch(
      .record_parse_delim(bytes, delim),
      error = function(e) {
        add_violation(
          rule = "malformed_delimited_payload",
          table = table,
          key = filename,
          message = conditionMessage(e)
        )
        NULL
      }
    )
    if (is.null(parsed)) {
      next
    }

    expected_cols <- switch(
      profile,
      "measure-record" = .record_io_table_specs[[table]],
      "measure-nd" = .nd_io_table_columns(table, ndim),
      "measure-acquisition" = .acquisition_io_table_specs[[table]]
    )
    if (!identical(names(parsed), expected_cols)) {
      add_violation(
        rule = "unexpected_columns",
        table = table,
        key = filename,
        message = paste0(
          "Payload ",
          filename,
          " columns [",
          paste(names(parsed), collapse = ", "),
          "] do not match expected [",
          paste(expected_cols, collapse = ", "),
          "]."
        )
      )
      next
    }

    expected_rows <- suppressWarnings(as.integer(fields[[paste0(
      table,
      "-Rows"
    )]]))
    expected_ncols <- suppressWarnings(as.integer(fields[[paste0(
      table,
      "-Columns"
    )]]))
    if (is.na(expected_rows) || nrow(parsed) != expected_rows) {
      add_violation(
        rule = "row_count_mismatch",
        table = table,
        key = paste0(table, "-Rows"),
        message = paste0(
          "Payload ",
          filename,
          " has ",
          nrow(parsed),
          " rows, but manifest declares ",
          fields[[paste0(table, "-Rows")]],
          "."
        )
      )
    }
    if (is.na(expected_ncols) || ncol(parsed) != expected_ncols) {
      add_violation(
        rule = "column_count_mismatch",
        table = table,
        key = paste0(table, "-Columns"),
        message = paste0(
          "Payload ",
          filename,
          " has ",
          ncol(parsed),
          " columns, but manifest declares ",
          fields[[paste0(table, "-Columns")]],
          "."
        )
      )
    }
  }
  invisible(NULL)
}

.conformance_classify_error <- function(msg) {
  lower <- tolower(msg)
  if (grepl("parser declaration", lower, fixed = TRUE)) {
    if (grepl("hash", lower, fixed = TRUE)) {
      return(list(
        rule = "parser_hash_mismatch",
        table = "Parser",
        key = "Parser-SHA256"
      ))
    }
    if (grepl("sha-256 for source", lower, fixed = TRUE)) {
      return(list(
        rule = "parser_source_digest_mismatch",
        table = "Parser",
        key = "source_digest"
      ))
    }
    return(list(
      rule = "invalid_parser_declaration",
      table = "Parser",
      key = "parser"
    ))
  }
  if (
    grepl("annotations", lower, fixed = TRUE) ||
      grepl("unknown vocabulary", lower, fixed = TRUE) ||
      grepl("malformed identifier", lower, fixed = TRUE)
  ) {
    if (grepl("hash", lower, fixed = TRUE)) {
      return(list(
        rule = "annotations_hash_mismatch",
        table = "Annotations",
        key = "Annotations-SHA256"
      ))
    }
    return(list(
      rule = "invalid_annotations",
      table = "Annotations",
      key = "annotations"
    ))
  }
  if (grepl("max_bytes", lower, fixed = TRUE)) {
    return(list(
      rule = "max_bytes_exceeded",
      table = "bundle",
      key = "max_bytes"
    ))
  }
  if (grepl("must refer to|orphan", lower)) {
    return(list(
      rule = "foreign_key_violation",
      table = "bundle",
      key = NA_character_
    ))
  }
  if (grepl("duplicate", lower, fixed = TRUE)) {
    return(list(rule = "duplicate_key", table = "bundle", key = NA_character_))
  }
  if (
    grepl("strictly increasing or strictly decreasing", lower, fixed = TRUE)
  ) {
    return(list(
      rule = "non_monotonic_location",
      table = "Points",
      key = "location"
    ))
  }
  if (grepl("point indices|point_index", lower)) {
    return(list(
      rule = "invalid_point_index",
      table = "Points",
      key = "point_index"
    ))
  }
  list(
    rule = "semantic_validation_failed",
    table = "bundle",
    key = NA_character_
  )
}
