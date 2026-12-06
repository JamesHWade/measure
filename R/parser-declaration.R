# ==============================================================================
# External Parser Declaration & Sidecar I/O (#232)
#
# Lets externally maintained parsers (written in any language) declare their
# identity, source format, instrument/software family (free text or published
# vocabulary term from #231), source file digests, omitted source fields, and
# parser assumptions alongside any native v1 bundle (`measure-record`,
# `measure-nd`, or `measure-acquisition`).
#
# Sidecar storage:
#   - `parser.csv` (or `parser.tsv`, matching bundle Delimiter) with 3 columns:
#     `field`, `key`, `value`
#   - `parser-manifest.dcf` with exact 6 fields:
#     Format, Version, Delimiter, Parser-Rows, Parser-Columns, Parser-SHA256
# ==============================================================================

.parser_supported_profiles <- list(
  "measure-record" = "1",
  "measure-nd" = "1",
  "measure-acquisition" = "1"
)

.parser_io_manifest_fields <- c(
  "Format",
  "Version",
  "Delimiter",
  "Parser-Rows",
  "Parser-Columns",
  "Parser-SHA256"
)

.parser_io_columns <- c("field", "key", "value")
.parser_io_manifest_name <- "parser-manifest.dcf"

.parser_io_filename <- function(delim) {
  extension <- if (identical(delim, ",")) "csv" else "tsv"
  paste0("parser.", extension)
}

#' Declare an external parser for a native measurement bundle
#'
#' Creates a validated `measure_parser_declaration` recording which parser
#' produced a native measurement bundle, which source format and instrument or
#' software family it read, the SHA-256 digests of the input source files, and
#' any source fields omitted or values derived/assumed during conversion.
#'
#' `source_format` and `instrument_family` accept either non-blank UTF-8 free
#' text or a validated [measure_term()] from a registered analytical vocabulary.
#' Passing a structural conformance check establishes bundle validity only; it
#' does not certify that the parser interpreted the instrument file correctly.
#'
#' @param parser_name Non-blank name of the parser (e.g., `"lab-ftir-parser"`).
#' @param parser_version Non-blank version string (e.g., `"1.4.2"`).
#' @param source_format Source file format description as a single non-blank
#'   string or a [measure_term()].
#' @param instrument_family Optional instrument or vendor software family as a
#'   single non-blank string, a [measure_term()], or `NULL`.
#' @param profile Target native bundle profile: `"measure-record"`,
#'   `"measure-nd"`, or `"measure-acquisition"`.
#' @param profile_version Target profile version string (currently `"1"`).
#' @param source_digests Optional source file SHA-256 digests as either a named
#'   character vector (`c(source_id = "<64-hex>")`) or a two-column data frame
#'   with `source_id` and `source_sha256`.
#' @param omitted_fields Optional character vector naming source fields not
#'   carried over into the bundle.
#' @param assumptions Optional character vector describing values derived or
#'   assumed by the parser.
#' @param declared_at Optional non-blank timestamp string (e.g., ISO-8601 UTC).
#'
#' @return An S3 list of class `measure_parser_declaration`.
#'
#' @examples
#' decl <- measure_parser_declaration(
#'   parser_name = "lab-jcamp-exporter",
#'   parser_version = "0.2.0",
#'   source_format = measure_term(
#'     "local",
#'     "local:vendor-ir-export",
#'     label = "Vendor IR ASCII export"
#'   ),
#'   instrument_family = "Spectrometer Family X",
#'   profile = "measure-record",
#'   source_digests = c(
#'     "file-01" = paste(rep("a", 64), collapse = "")
#'   ),
#'   omitted_fields = c("instrument_serial", "operator_initials"),
#'   assumptions = c("Converted %T to fractional transmittance by dividing by 100")
#' )
#' decl
#'
#' @seealso [measure_parser()], [measure_set_parser()], [check_measure_bundle()]
#' @export
measure_parser_declaration <- function(
  parser_name,
  parser_version,
  source_format,
  instrument_family = NULL,
  profile = c("measure-record", "measure-nd", "measure-acquisition"),
  profile_version = "1",
  source_digests = NULL,
  omitted_fields = character(),
  assumptions = character(),
  declared_at = NULL
) {
  call <- rlang::current_env()
  profile <- rlang::arg_match(profile, error_call = call)

  parser_name <- .vocab_scalar_text(parser_name, "parser_name", call = call)
  parser_version <- .vocab_scalar_text(
    parser_version,
    "parser_version",
    call = call
  )
  profile_version <- .vocab_scalar_text(
    profile_version,
    "profile_version",
    call = call
  )
  supported <- .parser_supported_profiles[[profile]]
  if (!(profile_version %in% supported)) {
    cli::cli_abort(
      "Unsupported {.arg profile_version} {.val {profile_version}} for profile {.val {profile}}; supported version{?s}: {.val {supported}}.",
      call = call
    )
  }

  fmt <- .parser_parse_text_or_term(
    source_format,
    "source_format",
    nullable = FALSE,
    call = call
  )
  inst <- .parser_parse_text_or_term(
    instrument_family,
    "instrument_family",
    nullable = TRUE,
    call = call
  )
  digests <- .parser_canonical_digests(source_digests, call = call)
  omitted <- .parser_canonical_string_list(
    omitted_fields,
    "omitted_fields",
    call = call
  )
  assumed <- .parser_canonical_string_list(
    assumptions,
    "assumptions",
    call = call
  )
  declared_at <- .vocab_scalar_text(
    declared_at,
    "declared_at",
    nullable = TRUE,
    call = call
  )

  out <- structure(
    list(
      parser_name = parser_name,
      parser_version = parser_version,
      source_format = fmt$text,
      source_format_term = fmt$term,
      instrument_family = inst$text,
      instrument_family_term = inst$term,
      profile = profile,
      profile_version = profile_version,
      source_digests = digests,
      omitted_fields = omitted,
      assumptions = assumed,
      declared_at = declared_at
    ),
    class = "measure_parser_declaration"
  )
  validate_measure_parser_declaration(out, call = call)
  out
}

#' Test whether an object is a parser declaration
#'
#' @param x Object to test.
#'
#' @return `TRUE` if `x` inherits from `measure_parser_declaration`, otherwise
#'   `FALSE`.
#'
#' @examples
#' decl <- measure_parser_declaration("p", "1.0.0", "CSV export")
#' is_measure_parser_declaration(decl)
#'
#' @export
is_measure_parser_declaration <- function(x) {
  inherits(x, "measure_parser_declaration")
}

#' Validate a parser declaration
#'
#' Rechecks all fields, optional vocabulary terms, source digests, and profile
#' compatibility of a `measure_parser_declaration`.
#'
#' @param x A `measure_parser_declaration` object.
#' @param target Optional measurement object to verify profile compatibility
#'   and source SHA-256 consistency against.
#' @param call Execution environment for error attribution.
#'
#' @return `x`, invisibly, if valid.
#'
#' @examples
#' decl <- measure_parser_declaration("p", "1.0.0", "CSV export")
#' validate_measure_parser_declaration(decl)
#'
#' @export
validate_measure_parser_declaration <- function(
  x,
  target = NULL,
  call = rlang::caller_env()
) {
  if (!is_measure_parser_declaration(x) || !is.list(x)) {
    cli::cli_abort(
      "{.arg x} must be a {.cls measure_parser_declaration} object.",
      call = call
    )
  }
  expected_fields <- c(
    "parser_name",
    "parser_version",
    "source_format",
    "source_format_term",
    "instrument_family",
    "instrument_family_term",
    "profile",
    "profile_version",
    "source_digests",
    "omitted_fields",
    "assumptions",
    "declared_at"
  )
  if (!identical(names(x), expected_fields)) {
    cli::cli_abort(
      "A {.cls measure_parser_declaration} must have canonical fields {.field {expected_fields}}.",
      call = call
    )
  }

  .vocab_scalar_text(x$parser_name, "parser_name", call = call)
  .vocab_scalar_text(x$parser_version, "parser_version", call = call)
  .vocab_scalar_text(x$source_format, "source_format", call = call)
  .vocab_scalar_text(
    x$instrument_family,
    "instrument_family",
    nullable = TRUE,
    call = call
  )
  if (!is.null(x$source_format_term)) {
    .parser_revalidate_term(
      x$source_format_term,
      "source_format_term",
      call = call
    )
  }
  if (!is.null(x$instrument_family_term)) {
    .parser_revalidate_term(
      x$instrument_family_term,
      "instrument_family_term",
      call = call
    )
  }
  if (
    !is.character(x$profile) ||
      length(x$profile) != 1L ||
      !(x$profile %in% names(.parser_supported_profiles))
  ) {
    cli::cli_abort(
      "Unsupported parser declaration profile {.val {x$profile}}.",
      call = call
    )
  }
  supported <- .parser_supported_profiles[[x$profile]]
  if (
    !is.character(x$profile_version) ||
      length(x$profile_version) != 1L ||
      !(x$profile_version %in% supported)
  ) {
    cli::cli_abort(
      "Unsupported profile version {.val {x$profile_version}} for {.val {x$profile}}.",
      call = call
    )
  }
  .parser_canonical_digests(x$source_digests, call = call)
  .parser_canonical_string_list(x$omitted_fields, "omitted_fields", call = call)
  .parser_canonical_string_list(x$assumptions, "assumptions", call = call)
  .vocab_scalar_text(x$declared_at, "declared_at", nullable = TRUE, call = call)

  if (!is.null(target)) {
    .parser_validate_target(x, target, call = call)
  }
  invisible(x)
}

#' Retrieve or attach a parser declaration
#'
#' `measure_parser()` retrieves the attached `measure_parser_declaration` from
#' a `measure_record`, `measure_nd_tbl`, `measure_nd_list`,
#' `measure_acquisition`, or `measure_results` object (returning `NULL` when
#' absent). `measure_set_parser()` attaches or removes a validated parser
#' declaration.
#'
#' @param x A `measure_record`, `measure_nd_tbl`, `measure_nd_list`,
#'   `measure_acquisition`, or `measure_results` object.
#' @param declaration A [measure_parser_declaration()] object, or `NULL` to
#'   remove any attached declaration.
#'
#' @return `measure_parser()` returns a `measure_parser_declaration` or `NULL`.
#'   `measure_set_parser()` returns `x` with the declaration attached or
#'   removed.
#'
#' @examples
#' rec <- measure_record()
#' decl <- measure_parser_declaration("demo-parser", "1.0.0", "CSV export")
#' rec <- measure_set_parser(rec, decl)
#' measure_parser(rec)
#'
#' @seealso [measure_parser_declaration()], [check_measure_bundle()]
#' @export
measure_parser <- function(x) {
  call <- rlang::current_env()
  if (!.vocab_is_annotatable(x)) {
    cli::cli_abort(
      "{.arg x} must be a supported measurement object or {.cls measure_results}.",
      call = call
    )
  }
  decl <- attr(x, "measure_parser", exact = TRUE)
  if (is.null(decl) && inherits(x, "measure_results")) {
    decl <- x$provenance$parser
  }
  if (is.null(decl)) {
    return(NULL)
  }
  validate_measure_parser_declaration(decl, target = x, call = call)
  decl
}

#' @rdname measure_parser
#' @export
measure_set_parser <- function(x, declaration) {
  call <- rlang::current_env()
  if (!.vocab_is_annotatable(x)) {
    cli::cli_abort(
      "{.arg x} must be a supported measurement object or {.cls measure_results}.",
      call = call
    )
  }
  if (is.null(declaration)) {
    attr(x, "measure_parser") <- NULL
    if (inherits(x, "measure_results") && !is.null(x$provenance)) {
      x$provenance$parser <- NULL
    }
    return(x)
  }
  validate_measure_parser_declaration(declaration, target = x, call = call)
  attr(x, "measure_parser") <- declaration
  if (inherits(x, "measure_results")) {
    x$provenance <- x$provenance %||% list()
    x$provenance$parser <- declaration
  }
  x
}

#' @rdname measure_parser_declaration
#' @param x A `measure_parser_declaration` to print.
#' @param ... Additional arguments; currently unused.
#' @export
print.measure_parser_declaration <- function(x, ...) {
  cat("<measure_parser_declaration>\n")
  cat("  Parser: ", x$parser_name, " ", x$parser_version, "\n", sep = "")
  cat("  Profile: ", x$profile, " v", x$profile_version, "\n", sep = "")
  fmt_extra <- if (!is.null(x$source_format_term)) {
    paste0(
      " [",
      x$source_format_term$vocabulary,
      ": ",
      x$source_format_term$term_id,
      "]"
    )
  } else {
    ""
  }
  cat("  Source format: ", x$source_format, fmt_extra, "\n", sep = "")
  if (!is.na(x$instrument_family)) {
    inst_extra <- if (!is.null(x$instrument_family_term)) {
      paste0(
        " [",
        x$instrument_family_term$vocabulary,
        ": ",
        x$instrument_family_term$term_id,
        "]"
      )
    } else {
      ""
    }
    cat(
      "  Instrument family: ",
      x$instrument_family,
      inst_extra,
      "\n",
      sep = ""
    )
  }
  cat("  Source digests: ", nrow(x$source_digests), "\n", sep = "")
  cat("  Omitted fields: ", length(x$omitted_fields), "\n", sep = "")
  cat("  Assumptions: ", length(x$assumptions), "\n", sep = "")
  invisible(x)
}

#' Tidy a parser declaration
#'
#' @param x A `measure_parser_declaration` object.
#' @param ... Additional arguments; currently unused.
#'
#' @return A three-column tibble (`field`, `key`, `value`) matching the native
#'   bundle sidecar table representation.
#'
#' @export
tidy.measure_parser_declaration <- function(x, ...) {
  validate_measure_parser_declaration(x)
  .parser_to_flat_table(x)
}

# ==============================================================================
# Internal Helpers & Sidecar I/O
# ==============================================================================

.parser_parse_text_or_term <- function(
  x,
  arg,
  nullable = FALSE,
  call = rlang::caller_env()
) {
  if (nullable && is.null(x)) {
    return(list(text = NA_character_, term = NULL))
  }
  if (is_measure_term(x)) {
    term <- .parser_revalidate_term(x, arg, call = call)
    text <- if (!is.na(term$label)) term$label else term$term_id
    return(list(text = text, term = term))
  }
  text <- .vocab_scalar_text(x, arg, nullable = nullable, call = call)
  list(text = text, term = NULL)
}

.parser_revalidate_term <- function(term, arg, call = rlang::caller_env()) {
  if (!is_measure_term(term)) {
    cli::cli_abort(
      "{.arg {arg}} must be a {.cls measure_term} object.",
      call = call
    )
  }
  measure_term(
    vocabulary = term$vocabulary,
    term_id = term$term_id,
    vocabulary_version = term$vocabulary_version,
    label = if (is.na(term$label)) NULL else term$label,
    note = if (is.na(term$note)) NULL else term$note
  )
}

.parser_canonical_digests <- function(x, call = rlang::caller_env()) {
  empty <- tibble::tibble(source_id = character(), source_sha256 = character())
  if (is.null(x)) {
    return(empty)
  }
  if (is.data.frame(x)) {
    if (!identical(names(x), c("source_id", "source_sha256"))) {
      cli::cli_abort(
        "{.arg source_digests} data frame must have exact columns {.field source_id} and {.field source_sha256}.",
        call = call
      )
    }
    if (nrow(x) == 0L) {
      return(empty)
    }
    ids <- .record_text(x$source_id, "source_digests$source_id")
    hashes <- .record_text(x$source_sha256, "source_digests$source_sha256")
  } else if (is.character(x) && is.null(dim(x)) && !is.object(x)) {
    if (length(x) == 0L) {
      return(empty)
    }
    nm <- names(x)
    if (is.null(nm) || anyNA(nm) || !all(nzchar(nm))) {
      cli::cli_abort(
        "Character {.arg source_digests} must be a named vector keyed by {.field source_id}.",
        call = call
      )
    }
    ids <- .record_text(unname(nm), "names(source_digests)")
    hashes <- .record_text(unname(x), "source_digests")
  } else {
    cli::cli_abort(
      "{.arg source_digests} must be a named character vector, a two-column data frame, or {.code NULL}.",
      call = call
    )
  }

  if (anyDuplicated(ids)) {
    dup <- ids[duplicated(ids)][[1L]]
    cli::cli_abort(
      "Duplicate {.field source_id} {.val {dup}} in {.arg source_digests}.",
      call = call
    )
  }
  invalid <- !grepl("\\A[0-9a-f]{64}\\z", hashes, perl = TRUE)
  if (any(invalid)) {
    cli::cli_abort(
      "Every {.arg source_digests} value must be a 64-character lowercase hexadecimal SHA-256 digest.",
      call = call
    )
  }
  tibble::tibble(source_id = ids, source_sha256 = hashes)
}

.parser_canonical_string_list <- function(x, arg, call = rlang::caller_env()) {
  if (is.null(x) || length(x) == 0L) {
    return(character())
  }
  if (!is.character(x) || !is.null(dim(x)) || is.object(x)) {
    cli::cli_abort("{.arg {arg}} must be a character vector.", call = call)
  }
  .record_text(x, arg, nullable = FALSE)
}

.parser_validate_target <- function(decl, target, call = rlang::caller_env()) {
  expected_profile <- if (is_measure_record(target)) {
    "measure-record"
  } else if (
    inherits(target, "measure_nd_tbl") || inherits(target, "measure_nd_list")
  ) {
    "measure-nd"
  } else if (is_measure_acquisition(target)) {
    "measure-acquisition"
  } else {
    NULL
  }
  if (
    !is.null(expected_profile) && !identical(decl$profile, expected_profile)
  ) {
    cli::cli_abort(
      "Parser declaration targets profile {.val {decl$profile}}, which does not match {.val {expected_profile}}.",
      call = call
    )
  }

  sources <- if (is_measure_record(target)) {
    target$sources
  } else if (is_measure_acquisition(target)) {
    target$record$sources
  } else {
    NULL
  }
  if (!is.null(sources) && nrow(decl$source_digests) > 0L) {
    for (i in seq_len(nrow(decl$source_digests))) {
      sid <- decl$source_digests$source_id[[i]]
      sha <- decl$source_digests$source_sha256[[i]]
      idx <- match(sid, sources$source_id)
      if (!is.na(idx) && !is.na(sources$source_sha256[[idx]])) {
        if (!identical(sources$source_sha256[[idx]], sha)) {
          cli::cli_abort(
            "Parser declaration SHA-256 for source {.val {sid}} does not match {.field sources$source_sha256}.",
            call = call
          )
        }
      }
    }
  }
  invisible(decl)
}

.parser_validate_attached <- function(x, call = rlang::caller_env()) {
  decl <- attr(x, "measure_parser", exact = TRUE)
  if (is.null(decl)) {
    return(invisible(NULL))
  }
  validate_measure_parser_declaration(decl, target = x, call = call)
  invisible(decl)
}

.parser_to_flat_table <- function(decl) {
  state <- new.env(parent = emptyenv())
  state$fields <- character()
  state$keys <- character()
  state$values <- character()

  add_row <- function(f, k, v) {
    state$fields <- c(state$fields, f)
    state$keys <- c(state$keys, k)
    state$values <- c(state$values, enc2utf8(v))
  }

  add_row("parser_name", "", decl$parser_name)
  add_row("parser_version", "", decl$parser_version)
  add_row("profile", "", decl$profile)
  add_row("profile_version", "", decl$profile_version)
  add_row("source_format", "", decl$source_format)
  if (!is.null(decl$source_format_term)) {
    add_row("source_format_vocabulary", "", decl$source_format_term$vocabulary)
    add_row("source_format_term_id", "", decl$source_format_term$term_id)
    add_row(
      "source_format_vocabulary_version",
      "",
      decl$source_format_term$vocabulary_version
    )
    if (!is.na(decl$source_format_term$label)) {
      add_row("source_format_label", "", decl$source_format_term$label)
    }
    if (!is.na(decl$source_format_term$note)) {
      add_row("source_format_note", "", decl$source_format_term$note)
    }
  }
  if (!is.na(decl$instrument_family)) {
    add_row("instrument_family", "", decl$instrument_family)
  }
  if (!is.null(decl$instrument_family_term)) {
    add_row(
      "instrument_family_vocabulary",
      "",
      decl$instrument_family_term$vocabulary
    )
    add_row(
      "instrument_family_term_id",
      "",
      decl$instrument_family_term$term_id
    )
    add_row(
      "instrument_family_vocabulary_version",
      "",
      decl$instrument_family_term$vocabulary_version
    )
    if (!is.na(decl$instrument_family_term$label)) {
      add_row("instrument_family_label", "", decl$instrument_family_term$label)
    }
    if (!is.na(decl$instrument_family_term$note)) {
      add_row("instrument_family_note", "", decl$instrument_family_term$note)
    }
  }
  if (!is.na(decl$declared_at)) {
    add_row("declared_at", "", decl$declared_at)
  }
  if (nrow(decl$source_digests) > 0L) {
    for (i in seq_len(nrow(decl$source_digests))) {
      add_row(
        "source_digest",
        decl$source_digests$source_id[[i]],
        decl$source_digests$source_sha256[[i]]
      )
    }
  }
  if (length(decl$omitted_fields) > 0L) {
    for (i in seq_along(decl$omitted_fields)) {
      add_row("omitted_field", as.character(i), decl$omitted_fields[[i]])
    }
  }
  if (length(decl$assumptions) > 0L) {
    for (i in seq_along(decl$assumptions)) {
      add_row("assumption", as.character(i), decl$assumptions[[i]])
    }
  }

  tibble::tibble(field = state$fields, key = state$keys, value = state$values)
}

.parser_from_flat_table <- function(tbl, call = rlang::caller_env()) {
  if (!is.data.frame(tbl) || !identical(names(tbl), .parser_io_columns)) {
    cli::cli_abort(
      "Parser declaration table must have exact columns {.field {(.parser_io_columns)}}.",
      call = call
    )
  }

  allowed_fields <- c(
    "parser_name",
    "parser_version",
    "profile",
    "profile_version",
    "source_format",
    "source_format_vocabulary",
    "source_format_term_id",
    "source_format_vocabulary_version",
    "source_format_label",
    "source_format_note",
    "instrument_family",
    "instrument_family_vocabulary",
    "instrument_family_term_id",
    "instrument_family_vocabulary_version",
    "instrument_family_label",
    "instrument_family_note",
    "declared_at",
    "source_digest",
    "omitted_field",
    "assumption"
  )
  unknown <- setdiff(unique(tbl$field), allowed_fields)
  if (length(unknown) > 0L) {
    cli::cli_abort(
      "Parser declaration has unknown field{?s}: {.val {unknown}}.",
      call = call
    )
  }

  get_scalar <- function(name, required = FALSE) {
    rows <- which(tbl$field == name)
    if (length(rows) == 0L) {
      if (required) {
        cli::cli_abort(
          "Parser declaration is missing required field {.field {name}}.",
          call = call
        )
      }
      return(NULL)
    }
    if (length(rows) > 1L) {
      cli::cli_abort(
        "Parser declaration has duplicate scalar field {.field {name}}.",
        call = call
      )
    }
    key_val <- tbl$key[[rows[[1L]]]]
    if (!is.na(key_val) && nzchar(key_val)) {
      cli::cli_abort(
        "Parser declaration scalar field {.field {name}} must have an empty key, not {.val {key_val}}.",
        call = call
      )
    }
    tbl$value[[rows[[1L]]]]
  }

  parser_name <- get_scalar("parser_name", required = TRUE)
  parser_version <- get_scalar("parser_version", required = TRUE)
  profile <- get_scalar("profile", required = TRUE)
  profile_version <- get_scalar("profile_version", required = TRUE)
  source_format_text <- get_scalar("source_format", required = TRUE)

  fmt_vocab <- get_scalar("source_format_vocabulary")
  fmt_id <- get_scalar("source_format_term_id")
  fmt_ver <- get_scalar("source_format_vocabulary_version")
  fmt_label <- get_scalar("source_format_label")
  fmt_note <- get_scalar("source_format_note")
  source_format <- if (
    !is.null(fmt_vocab) || !is.null(fmt_id) || !is.null(fmt_ver)
  ) {
    if (is.null(fmt_vocab) || is.null(fmt_id) || is.null(fmt_ver)) {
      cli::cli_abort(
        "Incomplete {.field source_format} vocabulary term in parser declaration.",
        call = call
      )
    }
    measure_term(
      vocabulary = fmt_vocab,
      term_id = fmt_id,
      vocabulary_version = fmt_ver,
      label = fmt_label %||% NA_character_,
      note = fmt_note %||% NA_character_
    )
  } else {
    if (!is.null(fmt_label) || !is.null(fmt_note)) {
      cli::cli_abort(
        "Parser declaration has {.field source_format_label}/{.field source_format_note} without a complete {.field source_format} term.",
        call = call
      )
    }
    source_format_text
  }

  inst_text <- get_scalar("instrument_family")
  inst_vocab <- get_scalar("instrument_family_vocabulary")
  inst_id <- get_scalar("instrument_family_term_id")
  inst_ver <- get_scalar("instrument_family_vocabulary_version")
  inst_label <- get_scalar("instrument_family_label")
  inst_note <- get_scalar("instrument_family_note")
  instrument_family <- if (
    !is.null(inst_vocab) || !is.null(inst_id) || !is.null(inst_ver)
  ) {
    if (is.null(inst_vocab) || is.null(inst_id) || is.null(inst_ver)) {
      cli::cli_abort(
        "Incomplete {.field instrument_family} vocabulary term in parser declaration.",
        call = call
      )
    }
    measure_term(
      vocabulary = inst_vocab,
      term_id = inst_id,
      vocabulary_version = inst_ver,
      label = inst_label %||% NA_character_,
      note = inst_note %||% NA_character_
    )
  } else {
    if (!is.null(inst_label) || !is.null(inst_note)) {
      cli::cli_abort(
        "Parser declaration has {.field instrument_family_label}/{.field instrument_family_note} without a complete {.field instrument_family} term.",
        call = call
      )
    }
    inst_text %||% NA_character_
  }

  declared_at <- get_scalar("declared_at")

  digest_rows <- which(tbl$field == "source_digest")
  source_digests <- if (length(digest_rows) > 0L) {
    src_ids <- tbl$key[digest_rows]
    if (anyNA(src_ids) || !all(nzchar(src_ids))) {
      cli::cli_abort(
        "Parser declaration {.field source_digest} rows must specify a non-empty key.",
        call = call
      )
    }
    if (anyDuplicated(src_ids)) {
      cli::cli_abort(
        "Parser declaration has duplicate {.field source_digest} key {.val {src_ids[duplicated(src_ids)][[1L]]}}.",
        call = call
      )
    }
    tibble::tibble(
      source_id = src_ids,
      source_sha256 = tbl$value[digest_rows]
    )
  } else {
    NULL
  }

  parse_indexed_field <- function(rows, field_name) {
    if (length(rows) == 0L) {
      return(character())
    }
    idx_vals <- .record_io_parse_integer(
      tbl$key[rows],
      paste("parser", field_name, "key"),
      allow_missing = FALSE,
      allow_zero = FALSE,
      call = call
    )
    if (anyDuplicated(idx_vals)) {
      dup <- idx_vals[duplicated(idx_vals)][[1L]]
      cli::cli_abort(
        "Parser declaration has duplicate {.field {field_name}} key {.val {dup}}.",
        call = call
      )
    }
    ord <- order(idx_vals)
    sorted <- idx_vals[ord]
    if (!identical(sorted, seq_along(sorted))) {
      cli::cli_abort(
        "Parser declaration {.field {field_name}} keys must be contiguous 1..{length(sorted)}.",
        call = call
      )
    }
    tbl$value[rows[ord]]
  }

  omitted_fields <- parse_indexed_field(
    which(tbl$field == "omitted_field"),
    "omitted_field"
  )
  assumptions <- parse_indexed_field(
    which(tbl$field == "assumption"),
    "assumption"
  )

  measure_parser_declaration(
    parser_name = parser_name,
    parser_version = parser_version,
    source_format = source_format,
    instrument_family = instrument_family,
    profile = profile,
    profile_version = profile_version,
    source_digests = source_digests,
    omitted_fields = omitted_fields,
    assumptions = assumptions,
    declared_at = declared_at
  )
}

.parser_io_stage_sidecar <- function(
  x,
  stage,
  delim,
  call = rlang::caller_env()
) {
  decl <- .parser_validate_attached(x, call = call)
  if (is.null(decl)) {
    return(NULL)
  }

  filename <- .parser_io_filename(delim)
  staged_table <- file.path(stage, filename)
  flat <- .parser_to_flat_table(decl)
  .record_io_write_table(flat, staged_table, delim)
  bytes <- .record_io_staged_bytes(staged_table, call = call)
  sha256 <- digest::digest(bytes, algo = "sha256", serialize = FALSE)

  parsed <- .record_parse_delim(bytes, delim, call = call)
  if (!identical(names(parsed), names(flat)) || nrow(parsed) != nrow(flat)) {
    cli::cli_abort(
      "Staged parser declaration sidecar did not preserve its table shape.",
      call = call
    )
  }
  for (col in names(flat)) {
    if (!identical(parsed[[col]], flat[[col]])) {
      cli::cli_abort(
        "Staged parser declaration sidecar did not preserve column {.field {col}}.",
        call = call
      )
    }
  }

  manifest <- c(
    Format = "measure-parser-declaration",
    Version = "1",
    Delimiter = if (identical(delim, ",")) "csv" else "tsv",
    `Parser-Rows` = as.character(nrow(flat)),
    `Parser-Columns` = as.character(ncol(flat)),
    `Parser-SHA256` = sha256
  )
  manifest_path <- file.path(stage, .parser_io_manifest_name)
  lines <- paste0(names(manifest), ": ", unname(manifest))
  con <- file(manifest_path, open = "wb")
  on.exit(close(con), add = TRUE)
  writeBin(charToRaw(paste0(paste(lines, collapse = "\n"), "\n")), con)

  list(
    files = c(filename, .parser_io_manifest_name),
    manifest = manifest
  )
}

.parser_io_copy_sidecar <- function(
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

.parser_io_read_sidecar <- function(
  directory,
  delim,
  remaining,
  target,
  call = rlang::caller_env()
) {
  manifest_path <- file.path(directory, .parser_io_manifest_name)
  payload_name <- .parser_io_filename(delim)
  payload_path <- file.path(directory, payload_name)
  alt_delim <- if (identical(delim, ",")) "\t" else ","
  alt_payload_path <- file.path(directory, .parser_io_filename(alt_delim))

  has_manifest <- .record_io_path_exists(manifest_path)
  has_payload <- .record_io_path_exists(payload_path)
  has_alt_payload <- .record_io_path_exists(alt_payload_path)

  if (!has_manifest && !has_payload && !has_alt_payload) {
    return(list(parser = NULL, remaining = remaining))
  }
  if (has_manifest && !has_payload) {
    cli::cli_abort(
      "Bundle has {.file {(.parser_io_manifest_name)}} without matching {.file {payload_name}}.",
      call = call
    )
  }
  if (!has_manifest && (has_payload || has_alt_payload)) {
    cli::cli_abort(
      "Bundle has a parser declaration table without {.file {(.parser_io_manifest_name)}}.",
      call = call
    )
  }

  .record_io_check_member(manifest_path, call = call)
  if (remaining <= 0L) {
    cli::cli_abort(
      "Bundle exceeds max_bytes while reading parser declaration manifest.",
      call = call
    )
  }
  manifest_raw <- .record_read_raw(manifest_path, remaining, call = call)
  remaining <- remaining - length(manifest_raw)
  manifest <- .parser_io_parse_manifest(
    manifest_raw,
    expected_delim = delim,
    call = call
  )

  .record_io_check_member(payload_path, call = call)
  if (remaining <= 0L) {
    cli::cli_abort(
      "Bundle exceeds max_bytes while reading parser declaration payload.",
      call = call
    )
  }
  payload_raw <- .record_read_raw(payload_path, remaining, call = call)
  remaining <- remaining - length(payload_raw)

  actual_hash <- digest::digest(payload_raw, algo = "sha256", serialize = FALSE)
  if (!identical(actual_hash, manifest[["Parser-SHA256"]])) {
    cli::cli_abort(
      "Bundle parser declaration payload hash does not match {.file {(.parser_io_manifest_name)}}.",
      call = call
    )
  }

  parsed <- .record_parse_delim(payload_raw, delim, call = call)
  if (!identical(names(parsed), .parser_io_columns)) {
    cli::cli_abort(
      "Bundle parser declaration payload has unexpected columns.",
      call = call
    )
  }
  if (nrow(parsed) != manifest[["Parser-Rows"]]) {
    cli::cli_abort(
      "Bundle parser declaration row count does not match {.file {(.parser_io_manifest_name)}}.",
      call = call
    )
  }
  if (ncol(parsed) != manifest[["Parser-Columns"]]) {
    cli::cli_abort(
      "Bundle parser declaration column count does not match {.file {(.parser_io_manifest_name)}}.",
      call = call
    )
  }

  decl <- .parser_from_flat_table(parsed, call = call)
  validate_measure_parser_declaration(decl, target = target, call = call)

  list(parser = decl, remaining = remaining)
}

.parser_io_parse_manifest <- function(
  raw,
  expected_delim,
  call = rlang::caller_env()
) {
  if (!is.raw(raw) || length(raw) == 0L || any(raw == as.raw(0))) {
    cli::cli_abort(
      "Parser declaration manifest is empty or malformed.",
      call = call
    )
  }
  if (any(as.integer(raw) > 127L)) {
    cli::cli_abort(
      "Parser declaration manifest must contain only ASCII fields.",
      call = call
    )
  }
  text <- sub("\n$", "", rawToChar(raw))
  if (!nzchar(text)) {
    cli::cli_abort(
      "Parser declaration manifest is empty or malformed.",
      call = call
    )
  }
  lines <- sub("\r$", "", strsplit(text, "\n", fixed = TRUE)[[1L]])
  field_lines <- lines[nzchar(lines) & !grepl("^[[:space:]]", lines)]
  field_keys <- sub(":.*$", "", field_lines)
  if (anyDuplicated(field_keys)) {
    cli::cli_abort(
      "Parser declaration manifest has duplicate fields.",
      call = call
    )
  }
  con <- textConnection(text, open = "r")
  on.exit(close(con), add = TRUE)
  dcf <- tryCatch(
    read.dcf(con, all = TRUE),
    error = function(e) {
      cli::cli_abort(
        "Parser declaration manifest is not a single fixed DCF record.",
        call = call
      )
    }
  )
  if (!is.data.frame(dcf) || nrow(dcf) != 1L) {
    cli::cli_abort(
      "Parser declaration manifest is not a single fixed DCF record.",
      call = call
    )
  }
  keys <- names(dcf)
  if (
    anyDuplicated(keys) ||
      length(keys) != length(.parser_io_manifest_fields) ||
      !setequal(keys, .parser_io_manifest_fields)
  ) {
    cli::cli_abort(
      "Parser declaration manifest has missing, duplicate, or unknown fields.",
      call = call
    )
  }
  fields <- as.list(unlist(dcf[1L, , drop = FALSE], use.names = TRUE))
  fields <- fields[.parser_io_manifest_fields]
  if (!identical(fields[["Format"]], "measure-parser-declaration")) {
    cli::cli_abort(
      "Unsupported parser declaration manifest format.",
      call = call
    )
  }
  if (!identical(fields[["Version"]], "1")) {
    cli::cli_abort(
      "Unsupported parser declaration manifest version.",
      call = call
    )
  }
  expected_delim_name <- if (identical(expected_delim, ",")) "csv" else "tsv"
  if (!identical(fields[["Delimiter"]], expected_delim_name)) {
    cli::cli_abort(
      "Parser declaration manifest delimiter does not match the bundle delimiter.",
      call = call
    )
  }
  fields[["Parser-Rows"]] <- .record_io_parse_integer(
    fields[["Parser-Rows"]],
    "parser declaration rows",
    allow_missing = FALSE,
    allow_zero = FALSE,
    call = call
  )
  fields[["Parser-Columns"]] <- .record_io_parse_integer(
    fields[["Parser-Columns"]],
    "parser declaration columns",
    allow_missing = FALSE,
    allow_zero = FALSE,
    call = call
  )
  if (fields[["Parser-Columns"]] != length(.parser_io_columns)) {
    cli::cli_abort(
      "Parser declaration manifest has an invalid column count.",
      call = call
    )
  }
  if (!grepl("\\A[0-9a-f]{64}\\z", fields[["Parser-SHA256"]], perl = TRUE)) {
    cli::cli_abort(
      "Parser declaration manifest has an invalid SHA256 field.",
      call = call
    )
  }
  fields
}
