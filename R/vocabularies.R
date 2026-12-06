# ==============================================================================
# Published Analytical Vocabulary Annotations (#231)
#
# Optional, declared vocabulary annotations for scalar records (`measure_record`),
# n-dimensional measurements (`measure_nd_tbl`, `measure_nd_list`),
# acquisitions (`measure_acquisition`), and processed results
# (`measure_results`).
#
# Nothing is inferred: a term is present only when an importer, technique pack,
# or analyst explicitly declares it. Unknown vocabularies and malformed term
# identifiers are rejected on construction, attachment, write, and read.
# ==============================================================================

.measure_vocab_registry <- new.env(parent = emptyenv())

.vocab_target_types <- c(
  "record",
  "sample",
  "injection",
  "channel",
  "curve",
  "axis",
  "value",
  "source",
  "stream",
  "scan",
  "array",
  "result",
  "processing"
)

.vocab_elements <- c(
  "technique",
  "quantity_kind",
  "unit",
  "sample_role",
  "axis_quantity_kind",
  "axis_unit",
  "value_quantity_kind",
  "value_unit",
  "scan_property",
  "processing_step",
  "source_format",
  "instrument_family",
  "custom"
)

.vocab_annotation_columns <- c(
  "target_type",
  "target_id",
  "element",
  "vocabulary",
  "term_id",
  "vocabulary_version",
  "label",
  "declared_by",
  "note"
)

.measure_vocab_registry_reset <- function() {
  .measure_vocab_registry$vocabularies <- tibble::tibble(
    vocabulary = character(),
    name = character(),
    license = character(),
    default_version = character(),
    id_pattern = character(),
    owner = character(),
    url = character(),
    description = character()
  )
  invisible(NULL)
}

.register_core_vocabularies <- function() {
  builtins <- list(
    list(
      vocabulary = "chmo",
      name = "Chemical Methods Ontology",
      license = "CC BY 4.0",
      default_version = "2024-06-01",
      id_pattern = "\\ACHMO:[0-9]{7}\\z",
      owner = "core",
      url = "https://obofoundry.org/ontology/chmo.html",
      description = "Analytical measurement techniques and experimental methods"
    ),
    list(
      vocabulary = "qudt",
      name = "QUDT Quantities, Units, Dimensions and Data Types",
      license = "CC BY 4.0",
      default_version = "2.1.40",
      id_pattern = "\\A(quantitykind|unit):[A-Za-z][A-Za-z0-9._-]*\\z",
      owner = "core",
      url = "https://qudt.org/",
      description = "Physical quantity kinds and machine-readable unit IRIs"
    ),
    list(
      vocabulary = "ucum",
      name = "Unified Code for Units of Measure",
      license = "UCUM License",
      default_version = "2.1",
      id_pattern = "\\A[!-~]+\\z",
      owner = "core",
      url = "https://ucum.org/",
      description = "Case-sensitive machine-readable unit codes"
    ),
    list(
      vocabulary = "afo",
      name = "Allotrope Foundation Ontology",
      license = "CC BY 4.0",
      default_version = "2024-09",
      id_pattern = "\\AAF[EOPQRX]_[0-9]{7}\\z",
      owner = "core",
      url = "https://www.allotrope.org/ontologies",
      description = "Analytical quantity kinds, roles, and laboratory entities"
    ),
    list(
      vocabulary = "prov",
      name = "W3C PROV Ontology",
      license = "W3C Software and Document License",
      default_version = "2013-04-30",
      id_pattern = "\\Aprov:[A-Za-z][A-Za-z0-9_-]*\\z",
      owner = "core",
      url = "https://www.w3.org/TR/prov-o/",
      description = "Processing activities, agents, and derivation provenance"
    ),
    list(
      vocabulary = "psi-ms",
      name = "HUPO PSI-MS Controlled Vocabulary",
      license = "CC BY 4.0",
      default_version = "4.1.150",
      id_pattern = "\\AMS:[0-9]{7}\\z",
      owner = "pack",
      url = "https://www.psidev.info/groups/mass-spectrometry",
      description = "Mass spectrometry scan, polarity, and analyzer terms"
    ),
    list(
      vocabulary = "nmrcv",
      name = "nmrCV NMR Controlled Vocabulary",
      license = "CC BY 4.0",
      default_version = "1.1.0",
      id_pattern = "\\ANMR:[0-9]{7}\\z",
      owner = "pack",
      url = "https://nmrml.org/cv/",
      description = "NMR spectroscopy nucleus, pulse sequence, and acquisition terms"
    ),
    list(
      vocabulary = "local",
      name = "Explicit local term namespace",
      license = "Local declaration",
      default_version = "local",
      id_pattern = "\\Alocal:[a-z0-9][a-z0-9._-]*\\z",
      owner = "core",
      url = NA_character_,
      description = "Explicit local identifier when no published vocabulary term fits"
    )
  )

  for (entry in builtins) {
    register_measure_vocabulary(
      vocabulary = entry$vocabulary,
      name = entry$name,
      license = entry$license,
      default_version = entry$default_version,
      id_pattern = entry$id_pattern,
      owner = entry$owner,
      url = entry$url,
      description = entry$description
    )
  }
  invisible(NULL)
}

#' List supported analytical vocabularies
#'
#' Returns the registry of published analytical vocabularies (plus the explicit
#' `"local"` fallback namespace) that can be used to annotate measurement
#' records and results.
#'
#' Core `measure` owns technique-neutral vocabularies (`chmo`, `qudt`, `ucum`,
#' `afo`, `prov`, and `local`). Technique-specific vocabularies (`psi-ms`,
#' `nmrcv`, and any vocabularies registered via [register_measure_vocabulary()])
#' are owned by technique packs and domain importers.
#'
#' @return A tibble with columns `vocabulary`, `name`, `license`,
#'   `default_version`, `id_pattern`, `owner`, `url`, and `description`.
#'
#' @examples
#' measure_vocabularies()
#'
#' @seealso [register_measure_vocabulary()], [measure_term()],
#'   [measure_annotate()]
#' @export
measure_vocabularies <- function() {
  if (is.null(.measure_vocab_registry$vocabularies)) {
    .measure_vocab_registry_reset()
    .register_core_vocabularies()
  }
  tibble::as_tibble(.measure_vocab_registry$vocabularies)
}

#' Register an analytical vocabulary
#'
#' Registers a published analytical vocabulary for use in [measure_term()] and
#' [measure_annotate()]. Technique packs should call this from `.onLoad()` when
#' introducing a domain-specific controlled vocabulary. Registration is
#' idempotent on `vocabulary`.
#'
#' @param vocabulary Short lowercase identifier (e.g., `"psi-ms"`, `"obi"`).
#'   Must match `^[a-z][a-z0-9-]*$`.
#' @param name Full human-readable vocabulary name.
#' @param license License or reuse terms for referencing identifiers.
#' @param default_version Default published release string used when a caller
#'   omits `vocabulary_version` in [measure_term()].
#' @param id_pattern Regular expression (Perl-compatible) that valid `term_id`
#'   values in this vocabulary must match.
#' @param owner Ownership scope, typically `"pack"` (or `"pack:<name>"`) or
#'   `"core"`.
#' @param url Optional reference URL for the published vocabulary.
#' @param description Optional short summary of the vocabulary scope.
#'
#' @return `TRUE`, invisibly.
#'
#' @examples
#' measure_vocabularies()[, c("vocabulary", "license", "owner")]
#'
#' @seealso [measure_vocabularies()], [measure_term()]
#' @export
register_measure_vocabulary <- function(
  vocabulary,
  name,
  license,
  default_version,
  id_pattern,
  owner = "pack",
  url = NA_character_,
  description = ""
) {
  call <- rlang::current_env()
  if (is.null(.measure_vocab_registry$vocabularies)) {
    .measure_vocab_registry_reset()
  }

  vocabulary <- .vocab_scalar_text(vocabulary, "vocabulary", call = call)
  if (!grepl("\\A[a-z][a-z0-9-]*\\z", vocabulary, perl = TRUE)) {
    cli::cli_abort(
      "{.arg vocabulary} must be lowercase letters, digits, or hyphens starting with a letter.",
      call = call
    )
  }
  name <- .vocab_scalar_text(name, "name", call = call)
  license <- .vocab_scalar_text(license, "license", call = call)
  default_version <- .vocab_scalar_text(
    default_version,
    "default_version",
    call = call
  )
  id_pattern <- .vocab_scalar_text(id_pattern, "id_pattern", call = call)
  owner <- .vocab_scalar_text(owner, "owner", call = call)
  url <- .vocab_scalar_text(url, "url", nullable = TRUE, call = call)
  if (is.null(description) || identical(description, "")) {
    description <- ""
  } else {
    description <- .vocab_scalar_text(description, "description", call = call)
  }

  pattern_ok <- tryCatch(
    {
      grepl(id_pattern, "", perl = TRUE)
      TRUE
    },
    error = function(e) FALSE
  )
  if (!isTRUE(pattern_ok)) {
    cli::cli_abort(
      "{.arg id_pattern} must be a valid Perl-compatible regular expression.",
      call = call
    )
  }

  entry <- tibble::tibble(
    vocabulary = vocabulary,
    name = name,
    license = license,
    default_version = default_version,
    id_pattern = id_pattern,
    owner = owner,
    url = url,
    description = description
  )

  existing <- .measure_vocab_registry$vocabularies
  keep <- existing$vocabulary != vocabulary
  .measure_vocab_registry$vocabularies <- dplyr::bind_rows(
    existing[keep, , drop = FALSE],
    entry
  )
  invisible(TRUE)
}

#' Map core sample roles to published vocabulary terms
#'
#' Returns the core mapping between `measure` sample roles (`"blank"`,
#' `"standard"`, `"qc"`, `"reference"`, and `"sample"`) and published
#' vocabulary identifiers. Where no single unambiguous published term covers
#' the exact laboratory convention, an explicit `"local"` term is recorded
#' rather than a near match.
#'
#' @return A tibble with columns `role`, `vocabulary`, `term_id`,
#'   `vocabulary_version`, `label`, and `note`.
#'
#' @examples
#' measure_role_vocabulary_map()
#'
#' @seealso [measure_vocabularies()], [set_measure_roles()]
#' @export
measure_role_vocabulary_map <- function() {
  tibble::tribble(
    ~role       , ~vocabulary , ~term_id      , ~vocabulary_version , ~label                  , ~note                                             ,
    "blank"     , "afo"       , "AFR_0001122" , "2024-09"           , "blank role"            , "Allotrope sample role for analytical blank"      ,
    "standard"  , "afo"       , "AFR_0001124" , "2024-09"           , "standard role"         , "Allotrope sample role for calibration standard"  ,
    "qc"        , "afo"       , "AFR_0001123" , "2024-09"           , "control sample role"   , "Allotrope sample role for quality-control check" ,
    "reference" , "afo"       , "AFR_0001125" , "2024-09"           , "reference sample role" , "Allotrope sample role for reference material"    ,
    "sample"    , "afo"       , "AFR_0001119" , "2024-09"           , "sample role"           , "Allotrope sample role for analytical specimen"
  )
}

#' Construct a validated vocabulary term
#'
#' Creates a `measure_term` referencing an identifier from a registered
#' analytical vocabulary (see [measure_vocabularies()]). Unknown vocabularies
#' and malformed identifiers are rejected immediately. When no published term
#' fits accurately, use `vocabulary = "local"` with a `local:<slug>` identifier
#' rather than an approximate published match.
#'
#' @param vocabulary Registered vocabulary key (e.g., `"chmo"`, `"qudt"`,
#'   `"ucum"`, `"afo"`, `"prov"`, `"psi-ms"`, `"nmrcv"`, or `"local"`).
#' @param term_id Machine-readable identifier in `vocabulary` (e.g.,
#'   `"CHMO:0000630"`, `"quantitykind:Wavenumber"`, `"cm-1"`).
#' @param vocabulary_version Published release or version string for
#'   `vocabulary`. Defaults to the registry's `default_version` for that
#'   vocabulary when `NULL`.
#' @param label Optional human-readable label for the term.
#' @param note Optional clarifying note (for example, explaining why a `local`
#'   term was chosen).
#'
#' @return An S3 list of class `measure_term` containing `vocabulary`,
#'   `term_id`, `vocabulary_version`, `label`, and `note`.
#'
#' @examples
#' measure_term(
#'   vocabulary = "chmo",
#'   term_id = "CHMO:0000630",
#'   label = "Fourier transform infrared spectroscopy"
#' )
#'
#' measure_term(
#'   vocabulary = "local",
#'   term_id = "local:endpoint-baseline-band-area",
#'   label = "Absorbance area above straight endpoint baseline",
#'   note = "No published term fixes this endpoint-line baseline convention."
#' )
#'
#' @seealso [measure_vocabularies()], [measure_annotate()],
#'   [is_measure_term()]
#' @export
measure_term <- function(
  vocabulary,
  term_id,
  vocabulary_version = NULL,
  label = NULL,
  note = NULL
) {
  call <- rlang::current_env()
  vocab_table <- measure_vocabularies()
  vocabulary <- .vocab_scalar_text(vocabulary, "vocabulary", call = call)
  idx <- match(vocabulary, vocab_table$vocabulary)
  if (is.na(idx)) {
    cli::cli_abort(
      c(
        "Unknown vocabulary {.val {vocabulary}}.",
        "i" = "Registered vocabularies: {.val {vocab_table$vocabulary}}.",
        "i" = "Use {.val local} for an explicit local term or register a pack vocabulary with {.fn register_measure_vocabulary}."
      ),
      call = call
    )
  }

  term_id <- .vocab_scalar_text(term_id, "term_id", call = call)
  .vocab_check_term_id(
    vocabulary = vocabulary,
    term_id = term_id,
    pattern = vocab_table$id_pattern[[idx]],
    call = call
  )

  if (is.null(vocabulary_version)) {
    vocabulary_version <- vocab_table$default_version[[idx]]
  } else {
    vocabulary_version <- .vocab_scalar_text(
      vocabulary_version,
      "vocabulary_version",
      call = call
    )
  }
  label <- .vocab_scalar_text(label, "label", nullable = TRUE, call = call)
  note <- .vocab_scalar_text(note, "note", nullable = TRUE, call = call)

  structure(
    list(
      vocabulary = vocabulary,
      term_id = term_id,
      vocabulary_version = vocabulary_version,
      label = label,
      note = note
    ),
    class = "measure_term"
  )
}

#' Test whether an object is a vocabulary term
#'
#' @param x Object to test.
#'
#' @return `TRUE` if `x` inherits from `measure_term`, otherwise `FALSE`.
#'
#' @examples
#' is_measure_term(measure_term("ucum", "cm-1"))
#' is_measure_term("cm-1")
#'
#' @export
is_measure_term <- function(x) {
  inherits(x, "measure_term")
}

#' @rdname measure_term
#' @param x A `measure_term` to print.
#' @param ... Additional arguments; currently unused.
#' @export
print.measure_term <- function(x, ...) {
  label_part <- if (!is.na(x$label)) paste0(" (", x$label, ")") else ""
  cat(
    "<measure_term> [",
    x$vocabulary,
    "@",
    x$vocabulary_version,
    "] ",
    x$term_id,
    label_part,
    "\n",
    sep = ""
  )
  invisible(x)
}

#' Retrieve or construct vocabulary annotations
#'
#' When `x` is a supported measurement object (`measure_record`,
#' `measure_nd_tbl`, `measure_nd_list`, `measure_acquisition`, or
#' `measure_results`), returns its attached `measure_annotations` table (or an
#' empty typed `measure_annotations` tibble when unannotated). When `x` is a
#' data frame or `NULL`, constructs and validates a `measure_annotations`
#' tibble directly.
#'
#' @param x A measurement record, nD measurement, acquisition, processed
#'   results object, data frame of annotation rows, or `NULL`.
#'
#' @return A tibble with class `measure_annotations` and nine canonical
#'   character columns: `target_type`, `target_id`, `element`, `vocabulary`,
#'   `term_id`, `vocabulary_version`, `label`, `declared_by`, and `note`.
#'
#' @examples
#' record <- measure_record()
#' measure_annotations(record)
#'
#' @seealso [measure_annotate()], [validate_measure_annotations()],
#'   [measure_term()]
#' @export
measure_annotations <- function(x = NULL) {
  call <- rlang::current_env()
  if (is.null(x)) {
    return(.vocab_empty_annotations())
  }
  if (.vocab_is_annotatable(x)) {
    attached <- attr(x, "measure_annotations", exact = TRUE)
    if (is.null(attached)) {
      return(.vocab_empty_annotations())
    }
    return(validate_measure_annotations(attached, target = x, call = call))
  }
  if (is.data.frame(x)) {
    return(.vocab_canonical_annotations(x, call = call))
  }
  cli::cli_abort(
    "{.arg x} must be a supported measurement object, a data frame, or {.code NULL}.",
    call = call
  )
}

#' Test whether an object is a vocabulary annotation table
#'
#' @param x Object to test.
#'
#' @return `TRUE` if `x` inherits from `measure_annotations`, otherwise `FALSE`.
#'
#' @examples
#' is_measure_annotations(measure_annotations())
#'
#' @export
is_measure_annotations <- function(x) {
  inherits(x, "measure_annotations")
}

#' Validate a vocabulary annotation table
#'
#' Checks schema, controlled target types and elements, registered
#' vocabularies, vocabulary-specific identifier syntax, non-blank provenance
#' fields, uniqueness, and (when `target` is supplied) referential integrity
#' against the target record or acquisition.
#'
#' @param annotations A `measure_annotations` table or data frame with
#'   annotation columns.
#' @param target Optional `measure_record`, `measure_nd_tbl`,
#'   `measure_nd_list`, `measure_acquisition`, or `measure_results` to check
#'   target references against.
#' @param call Execution environment for error attribution.
#'
#' @return A validated `measure_annotations` tibble.
#'
#' @examples
#' ann <- measure_annotations(tibble::tibble(
#'   target_type = "record",
#'   target_id = NA_character_,
#'   element = "technique",
#'   vocabulary = "chmo",
#'   term_id = "CHMO:0000630",
#'   vocabulary_version = "2024-06-01",
#'   label = "Fourier transform infrared spectroscopy",
#'   declared_by = "analyst",
#'   note = NA_character_
#' ))
#' validate_measure_annotations(ann)
#'
#' @seealso [measure_annotate()], [measure_annotations()]
#' @export
validate_measure_annotations <- function(
  annotations,
  target = NULL,
  call = rlang::caller_env()
) {
  canonical <- .vocab_canonical_annotations(annotations, call = call)
  if (!is.null(target)) {
    .vocab_validate_target_refs(canonical, target, call = call)
  }
  canonical
}

#' Annotate a measurement object with published vocabulary terms
#'
#' Attaches declared vocabulary annotations to a `measure_record`,
#' `measure_nd_tbl`, `measure_nd_list`, `measure_acquisition`, or
#' `measure_results` object without modifying its measurements or inferring
#' undeclared semantics.
#'
#' You can supply either a full data frame via `annotations`, or a single
#' declaration via `target_type`, `element`, and either `term = measure_term(...)`
#' or `vocabulary` + `term_id`. By default, new annotations are appended to any
#' existing annotations; set `replace = TRUE` to replace them.
#'
#' @param x A `measure_record`, `measure_nd_tbl`, `measure_nd_list`,
#'   `measure_acquisition`, or `measure_results` object.
#' @param annotations Optional data frame or `measure_annotations` table of
#'   annotation rows to attach. Cannot be combined with single-term arguments.
#' @param target_type Element kind being annotated: one of `"record"`,
#'   `"sample"`, `"injection"`, `"channel"`, `"curve"`, `"axis"`, `"value"`,
#'   `"source"`, `"stream"`, `"scan"`, `"array"`, `"result"`, or
#'   `"processing"`.
#' @param target_id Identifier of the annotated element. May be `NULL` or
#'   `NA_character_` for whole-object targets (`"record"`, `"result"`,
#'   `"processing"`).
#' @param element Semantic role of the annotation: one of `"technique"`,
#'   `"quantity_kind"`, `"unit"`, `"sample_role"`, `"axis_quantity_kind"`,
#'   `"axis_unit"`, `"value_quantity_kind"`, `"value_unit"`,
#'   `"scan_property"`, `"processing_step"`, `"source_format"`,
#'   `"instrument_family"`, or `"custom"`.
#' @param term Optional [measure_term()] object.
#' @param vocabulary Registered vocabulary name (used when `term` is `NULL`).
#' @param term_id Machine-readable term identifier (used when `term` is `NULL`).
#' @param vocabulary_version Published vocabulary version (defaults to the
#'   registered default version when `NULL`).
#' @param label Optional human-readable label.
#' @param declared_by Non-blank string recording who declared the term (e.g.,
#'   `"analyst"`, `"importer:measure_read_jcamp"`, `"pack:measure.sec"`).
#' @param note Optional clarifying note.
#' @param replace If `FALSE` (default), appends to existing annotations on `x`.
#'   If `TRUE`, replaces existing annotations.
#'
#' @return `x` with validated annotations attached (or with the annotation
#'   attribute removed when `replace = TRUE` and zero rows remain).
#'
#' @examples
#' rec <- measure_record(
#'   samples = tibble::tibble(sample_id = "s1"),
#'   injections = tibble::tibble(injection_id = "inj1", sample_id = "s1"),
#'   channels = tibble::tibble(channel_id = "ir", channel_name = "FTIR"),
#'   curves = tibble::tibble(
#'     curve_id = "c1",
#'     injection_id = "inj1",
#'     channel_id = "ir",
#'     axis_name = "wavenumber",
#'     axis_unit = "1/cm",
#'     value_name = "absorbance",
#'     value_unit = "AU",
#'     .measures = list(new_measure_tbl(c(1700, 1750), c(0.1, 0.5)))
#'   )
#' )
#' rec <- measure_annotate(
#'   rec,
#'   target_type = "record",
#'   element = "technique",
#'   term = measure_term("chmo", "CHMO:0000630", label = "FTIR spectroscopy"),
#'   declared_by = "analyst"
#' )
#' measure_annotations(rec)
#'
#' @seealso [measure_annotations()], [measure_term()], [measure_vocabularies()]
#' @export
measure_annotate <- function(
  x,
  annotations = NULL,
  target_type = NULL,
  target_id = NULL,
  element = NULL,
  term = NULL,
  vocabulary = NULL,
  term_id = NULL,
  vocabulary_version = NULL,
  label = NULL,
  declared_by = "analyst",
  note = NULL,
  replace = FALSE
) {
  call <- rlang::current_env()
  if (!.vocab_is_annotatable(x)) {
    cli::cli_abort(
      "{.arg x} must be a {.cls measure_record}, {.cls measure_nd_tbl}, {.cls measure_nd_list}, {.cls measure_acquisition}, or {.cls measure_results}.",
      call = call
    )
  }
  if (!is.logical(replace) || length(replace) != 1L || is.na(replace)) {
    cli::cli_abort(
      "{.arg replace} must be {.code TRUE} or {.code FALSE}.",
      call = call
    )
  }

  single_supplied <- !is.null(target_type) ||
    !is.null(target_id) ||
    !is.null(element) ||
    !is.null(term) ||
    !is.null(vocabulary) ||
    !is.null(term_id)

  if (!is.null(annotations) && single_supplied) {
    cli::cli_abort(
      "Supply either {.arg annotations} or single-term arguments ({.arg target_type}, {.arg element}, {.arg term}/{.arg vocabulary}), not both.",
      call = call
    )
  }

  if (is.null(annotations) && !single_supplied) {
    if (isTRUE(replace)) {
      attr(x, "measure_annotations") <- NULL
      return(x)
    }
    cli::cli_abort(
      "Provide {.arg annotations} or single-term annotation arguments.",
      call = call
    )
  }

  if (!is.null(annotations)) {
    new_rows <- .vocab_canonical_annotations(annotations, call = call)
  } else {
    if (is.null(target_type) || is.null(element)) {
      cli::cli_abort(
        "{.arg target_type} and {.arg element} are required when annotating a single term.",
        call = call
      )
    }
    if (!is.null(term)) {
      if (!is_measure_term(term)) {
        cli::cli_abort(
          "{.arg term} must be a {.cls measure_term} object.",
          call = call
        )
      }
      if (!is.null(vocabulary) || !is.null(term_id)) {
        cli::cli_abort(
          "Supply either {.arg term} or {.arg vocabulary}/{.arg term_id}, not both.",
          call = call
        )
      }
      resolved_term <- term
      if (!is.null(vocabulary_version)) {
        resolved_term <- measure_term(
          vocabulary = term$vocabulary,
          term_id = term$term_id,
          vocabulary_version = vocabulary_version,
          label = label %||% term$label,
          note = note %||% term$note
        )
      } else {
        if (!is.null(label)) {
          resolved_term$label <- .vocab_scalar_text(
            label,
            "label",
            nullable = TRUE,
            call = call
          )
        }
        if (!is.null(note)) {
          resolved_term$note <- .vocab_scalar_text(
            note,
            "note",
            nullable = TRUE,
            call = call
          )
        }
      }
    } else {
      if (is.null(vocabulary) || is.null(term_id)) {
        cli::cli_abort(
          "Supply {.arg term} or both {.arg vocabulary} and {.arg term_id}.",
          call = call
        )
      }
      resolved_term <- measure_term(
        vocabulary = vocabulary,
        term_id = term_id,
        vocabulary_version = vocabulary_version,
        label = label,
        note = note
      )
    }

    target_id_val <- target_id %||% NA_character_
    new_rows <- .vocab_canonical_annotations(
      tibble::tibble(
        target_type = target_type,
        target_id = target_id_val,
        element = element,
        vocabulary = resolved_term$vocabulary,
        term_id = resolved_term$term_id,
        vocabulary_version = resolved_term$vocabulary_version,
        label = resolved_term$label,
        declared_by = declared_by,
        note = resolved_term$note
      ),
      call = call
    )
  }

  combined <- if (isTRUE(replace)) {
    new_rows
  } else {
    existing <- attr(x, "measure_annotations", exact = TRUE)
    if (is.null(existing)) {
      new_rows
    } else {
      .vocab_canonical_annotations(
        dplyr::bind_rows(
          .vocab_canonical_annotations(existing, call = call),
          new_rows
        ),
        call = call
      )
    }
  }

  combined <- validate_measure_annotations(combined, target = x, call = call)
  if (nrow(combined) == 0L) {
    attr(x, "measure_annotations") <- NULL
  } else {
    attr(x, "measure_annotations") <- combined
  }
  x
}

#' @rdname measure_annotations
#' @param x A `measure_annotations` tibble to print.
#' @param ... Additional arguments forwarded to tibble printing.
#' @export
print.measure_annotations <- function(x, ...) {
  cat(
    "<measure_annotations [",
    nrow(x),
    " term",
    if (nrow(x) == 1L) "" else "s",
    "]>\n",
    sep = ""
  )
  NextMethod()
}

# ==============================================================================
# Internal Validation Helpers
# ==============================================================================

.vocab_is_annotatable <- function(x) {
  is_measure_record(x) ||
    inherits(x, "measure_nd_tbl") ||
    inherits(x, "measure_nd_list") ||
    is_measure_acquisition(x) ||
    inherits(x, "measure_results")
}

.vocab_empty_annotations <- function() {
  out <- tibble::tibble(
    target_type = character(),
    target_id = character(),
    element = character(),
    vocabulary = character(),
    term_id = character(),
    vocabulary_version = character(),
    label = character(),
    declared_by = character(),
    note = character()
  )
  class(out) <- c("measure_annotations", class(out))
  out
}

.vocab_scalar_text <- function(
  x,
  arg,
  nullable = FALSE,
  call = rlang::caller_env()
) {
  if (nullable && is.null(x)) {
    return(NA_character_)
  }
  if (!is.character(x) || length(x) != 1L || !is.null(dim(x)) || is.object(x)) {
    cli::cli_abort(
      "{.arg {arg}} must be a single character string.",
      call = call
    )
  }
  if (is.na(x)) {
    if (nullable) {
      return(NA_character_)
    }
    cli::cli_abort("{.arg {arg}} must not be missing.", call = call)
  }
  x <- unname(enc2utf8(x))
  if (identical(Encoding(x), "bytes") || !validUTF8(x)) {
    cli::cli_abort("{.arg {arg}} must be valid UTF-8 text.", call = call)
  }
  if (!nzchar(x) || .record_is_blank(x)) {
    cli::cli_abort("{.arg {arg}} must not be empty or blank.", call = call)
  }
  x
}

.vocab_check_term_id <- function(
  vocabulary,
  term_id,
  pattern,
  call = rlang::caller_env()
) {
  if (
    grepl("[\\r\\n]", term_id, perl = TRUE) ||
      !grepl(pattern, term_id, perl = TRUE)
  ) {
    cli::cli_abort(
      c(
        "Malformed identifier {.val {term_id}} for vocabulary {.val {vocabulary}}.",
        "i" = "Expected format matching regex {.code {pattern}}."
      ),
      call = call
    )
  }
  if (identical(vocabulary, "ucum")) {
    # Enforce balanced annotation braces {} and brackets [] in UCUM codes
    if (
      grepl("\\s", term_id, perl = TRUE) ||
        !.vocab_balanced_delims(term_id, "{", "}") ||
        !.vocab_balanced_delims(term_id, "[", "]")
    ) {
      cli::cli_abort(
        "Malformed UCUM code {.val {term_id}}: must not contain whitespace and must have balanced braces/brackets.",
        call = call
      )
    }
  }
  invisible(TRUE)
}

.vocab_balanced_delims <- function(text, open, close) {
  chars <- strsplit(text, "", fixed = TRUE)[[1L]]
  depth <- 0L
  for (ch in chars) {
    if (identical(ch, open)) {
      depth <- depth + 1L
    } else if (identical(ch, close)) {
      depth <- depth - 1L
      if (depth < 0L) {
        return(FALSE)
      }
    }
  }
  depth == 0L
}

.vocab_canonical_annotations <- function(x, call = rlang::caller_env()) {
  if (is.null(x)) {
    return(.vocab_empty_annotations())
  }
  if (!is.data.frame(x)) {
    cli::cli_abort(
      "Annotations must be a data frame or {.cls measure_annotations}.",
      call = call
    )
  }
  input_names <- names(x)
  if (
    is.null(input_names) ||
      anyNA(input_names) ||
      any(input_names == "") ||
      anyDuplicated(input_names)
  ) {
    cli::cli_abort(
      "Annotations table must have unique non-empty column names.",
      call = call
    )
  }
  unknown <- setdiff(input_names, .vocab_annotation_columns)
  if (length(unknown) > 0L) {
    cli::cli_abort(
      "Annotations table has unknown column{?s}: {.field {unknown}}.",
      call = call
    )
  }
  required <- c(
    "target_type",
    "element",
    "vocabulary",
    "term_id",
    "declared_by"
  )
  missing_cols <- setdiff(required, input_names)
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      "Annotations table is missing required column{?s}: {.field {missing_cols}}.",
      call = call
    )
  }

  n <- nrow(x)
  if (n == 0L) {
    return(.vocab_empty_annotations())
  }

  vocab_table <- measure_vocabularies()

  get_col <- function(col, nullable = FALSE) {
    if (!(col %in% input_names)) {
      return(rep(NA_character_, n))
    }
    vals <- x[[col]]
    if (is.character(vals) && is.null(dim(vals)) && !is.object(vals)) {
      vals <- unname(enc2utf8(vals))
    } else {
      cli::cli_abort(
        "Annotations column {.field {col}} must be a plain character vector.",
        call = call
      )
    }
    if (
      any(Encoding(vals) == "bytes") || any(!is.na(vals) & !validUTF8(vals))
    ) {
      cli::cli_abort(
        "Annotations column {.field {col}} must contain valid UTF-8 text.",
        call = call
      )
    }
    if (!nullable && anyNA(vals)) {
      cli::cli_abort(
        "Annotations column {.field {col}} must not contain missing values.",
        call = call
      )
    }
    blank <- vapply(
      vals,
      function(v) !is.na(v) && (!nzchar(v) || .record_is_blank(v)),
      logical(1)
    )
    if (any(blank)) {
      cli::cli_abort(
        "Annotations column {.field {col}} must not contain blank strings.",
        call = call
      )
    }
    vals
  }

  target_type <- get_col("target_type", nullable = FALSE)
  bad_target <- setdiff(unique(target_type), .vocab_target_types)
  if (length(bad_target) > 0L) {
    cli::cli_abort(
      c(
        "Unsupported annotation {.field target_type}: {.val {bad_target}}.",
        "i" = "Allowed values: {.val {.vocab_target_types}}."
      ),
      call = call
    )
  }

  target_id <- get_col("target_id", nullable = TRUE)
  needs_id <- !(target_type %in% c("record", "result", "processing"))
  if (any(needs_id & is.na(target_id))) {
    cli::cli_abort(
      "Annotations with {.field target_type} {.val {unique(target_type[needs_id & is.na(target_id)])}} require a non-missing {.field target_id}.",
      call = call
    )
  }

  element <- get_col("element", nullable = FALSE)
  bad_element <- setdiff(unique(element), .vocab_elements)
  if (length(bad_element) > 0L) {
    cli::cli_abort(
      c(
        "Unsupported annotation {.field element}: {.val {bad_element}}.",
        "i" = "Allowed values: {.val {.vocab_elements}}."
      ),
      call = call
    )
  }

  vocabulary <- get_col("vocabulary", nullable = FALSE)
  unknown_vocab <- setdiff(unique(vocabulary), vocab_table$vocabulary)
  if (length(unknown_vocab) > 0L) {
    cli::cli_abort(
      c(
        "Unknown vocabulary in annotations: {.val {unknown_vocab}}.",
        "i" = "Registered vocabularies: {.val {vocab_table$vocabulary}}."
      ),
      call = call
    )
  }

  term_id <- get_col("term_id", nullable = FALSE)
  for (i in seq_len(n)) {
    idx <- match(vocabulary[[i]], vocab_table$vocabulary)
    .vocab_check_term_id(
      vocabulary = vocabulary[[i]],
      term_id = term_id[[i]],
      pattern = vocab_table$id_pattern[[idx]],
      call = call
    )
  }

  if ("vocabulary_version" %in% input_names) {
    vocabulary_version <- get_col("vocabulary_version", nullable = FALSE)
  } else {
    vocabulary_version <- vocab_table$default_version[match(
      vocabulary,
      vocab_table$vocabulary
    )]
  }

  label <- get_col("label", nullable = TRUE)
  declared_by <- get_col("declared_by", nullable = FALSE)
  note <- get_col("note", nullable = TRUE)

  key <- paste(
    target_type,
    ifelse(is.na(target_id), "<NA>", target_id),
    element,
    vocabulary,
    term_id,
    sep = "\r"
  )
  if (anyDuplicated(key)) {
    dup_idx <- which(duplicated(key))[[1L]]
    cli::cli_abort(
      "Duplicate annotation for {.field {target_type[[dup_idx]]}} ({.val {element[[dup_idx]]}}: {.val {vocabulary[[dup_idx]]}}/{.val {term_id[[dup_idx]]}}).",
      call = call
    )
  }

  out <- tibble::tibble(
    target_type = target_type,
    target_id = target_id,
    element = element,
    vocabulary = vocabulary,
    term_id = term_id,
    vocabulary_version = vocabulary_version,
    label = label,
    declared_by = declared_by,
    note = note
  )
  class(out) <- c("measure_annotations", class(out))
  out
}

.vocab_validate_target_refs <- function(
  annotations,
  target,
  call = rlang::caller_env()
) {
  if (nrow(annotations) == 0L) {
    return(invisible(annotations))
  }

  check_ids <- function(type, allowed_ids, label_name, allow_na = FALSE) {
    rows <- which(annotations$target_type == type)
    if (length(rows) == 0L) {
      return(invisible(NULL))
    }
    vals <- annotations$target_id[rows]
    if (allow_na) {
      vals <- vals[!is.na(vals)]
    }
    missing_ids <- setdiff(vals, allowed_ids)
    if (length(missing_ids) > 0L) {
      cli::cli_abort(
        "Annotation references unknown {label_name} ID{?s}: {.val {missing_ids}}.",
        call = call
      )
    }
  }

  reject_forbidden <- function(forbidden_types, cls_label) {
    forbidden <- intersect(unique(annotations$target_type), forbidden_types)
    if (length(forbidden) > 0L) {
      cli::cli_abort(
        "Target type {.val {forbidden}} is not valid on a {.cls {cls_label}}.",
        call = call
      )
    }
  }

  nd_allowed_axes <- function(nd_tbl) {
    ndim <- attr(nd_tbl, "ndim", exact = TRUE)
    if (
      is.null(ndim) || !is.numeric(ndim) || length(ndim) != 1L || is.na(ndim)
    ) {
      return(character())
    }
    allowed_axes <- paste0("axis_", seq_len(as.integer(ndim)))
    dim_names <- attr(nd_tbl, "dim_names", exact = TRUE)
    if (!is.null(dim_names)) {
      allowed_axes <- unique(c(allowed_axes, dim_names[!is.na(dim_names)]))
    }
    allowed_axes
  }

  if (is_measure_record(target)) {
    reject_forbidden(c("stream", "scan", "array", "result"), "measure_record")
    check_ids("sample", target$samples$sample_id, "sample")
    check_ids("injection", target$injections$injection_id, "injection")
    check_ids("channel", target$channels$channel_id, "channel")
    check_ids("curve", target$curves$curve_id, "curve")
    check_ids("source", target$sources$source_id, "source")
    check_ids("axis", target$curves$curve_id, "curve (for axis)")
    check_ids("value", target$curves$curve_id, "curve (for value)")
  } else if (is_measure_acquisition(target)) {
    reject_forbidden("result", "measure_acquisition")
    check_ids("sample", target$record$samples$sample_id, "sample")
    check_ids("injection", target$record$injections$injection_id, "injection")
    check_ids("channel", target$record$channels$channel_id, "channel")
    check_ids("curve", target$record$curves$curve_id, "curve")
    check_ids("source", target$record$sources$source_id, "source")
    check_ids("stream", target$streams$stream_id, "stream")
    check_ids("scan", target$scans$scan_id, "scan")
    check_ids("array", target$arrays$array_id, "array")
    axis_val_ids <- unique(c(
      target$record$curves$curve_id,
      target$streams$stream_id,
      target$arrays$array_id
    ))
    check_ids("axis", axis_val_ids, "curve/stream/array (for axis)")
    check_ids("value", axis_val_ids, "curve/stream/array (for value)")
  } else if (inherits(target, "measure_nd_tbl")) {
    reject_forbidden(
      c(
        "sample",
        "injection",
        "channel",
        "curve",
        "source",
        "stream",
        "scan",
        "array",
        "result"
      ),
      "measure_nd_tbl"
    )
    check_ids("axis", nd_allowed_axes(target), "nD axis")
    check_ids("value", "value", "nD value")
  } else if (inherits(target, "measure_nd_list")) {
    reject_forbidden(
      c(
        "sample",
        "injection",
        "channel",
        "curve",
        "source",
        "stream",
        "scan",
        "array",
        "result"
      ),
      "measure_nd_list"
    )
    if (length(target) == 0L) {
      ptype <- attr(target, "ptype", exact = TRUE)
      allowed_axes <- if (inherits(ptype, "measure_nd_tbl")) {
        nd_allowed_axes(ptype)
      } else {
        character()
      }
    } else {
      member_axes <- lapply(target, nd_allowed_axes)
      allowed_axes <- Reduce(intersect, member_axes) %||% character()
    }
    check_ids("axis", allowed_axes, "nD axis")
    check_ids("value", "value", "nD value")
  } else if (inherits(target, "measure_results")) {
    reject_forbidden(
      c("injection", "curve", "source", "stream", "scan", "array"),
      "measure_results"
    )
    data <- target$data
    is_df <- is.data.frame(data) &&
      !is_measure_tbl(data) &&
      !inherits(data, "measure_nd_tbl")
    retained_results <- unique(c(
      if (is_df) names(data) else character(),
      target$measures %||% character()
    ))
    if (
      length(retained_results) == 0L &&
        (is_measure_tbl(data) ||
          inherits(data, "measure_nd_tbl") ||
          inherits(data, "measure_list"))
    ) {
      retained_results <- "value"
    }
    check_ids("result", retained_results, "result", allow_na = TRUE)
    if ("sample" %in% annotations$target_type) {
      sample_ids <- character()
      if (is_df) {
        if ("sample_id" %in% names(data)) {
          sample_ids <- as.character(data[["sample_id"]])
        } else if (length(target$id_cols) > 0L) {
          valid_id_cols <- intersect(target$id_cols, names(data))
          if (length(valid_id_cols) > 0L) {
            sample_ids <- unique(unlist(lapply(valid_id_cols, function(col) {
              as.character(data[[col]])
            })))
          }
        }
      }
      check_ids("sample", sample_ids, "sample")
    }
    if ("channel" %in% annotations$target_type) {
      channel_ids <- if (is_df) names(data) else character()
      check_ids("channel", channel_ids, "channel")
    }
    if (
      "axis" %in%
        annotations$target_type ||
        "value" %in% annotations$target_type
    ) {
      meas_names <- target$measures %||% character()
      if (inherits(data, "measure_nd_tbl")) {
        axis_ids <- nd_allowed_axes(data)
        value_ids <- "value"
      } else if (inherits(data, "measure_nd_list")) {
        axis_ids <- if (length(data) > 0L) {
          Reduce(intersect, lapply(data, nd_allowed_axes)) %||% character()
        } else {
          ptype <- attr(data, "ptype", exact = TRUE)
          if (inherits(ptype, "measure_nd_tbl")) {
            nd_allowed_axes(ptype)
          } else {
            character()
          }
        }
        value_ids <- "value"
      } else if (is_df) {
        meas_cols <- find_measure_cols(data)
        nd_cols <- intersect(
          meas_cols,
          names(data)[vapply(data, inherits, logical(1), "measure_nd_list")]
        )
        nd_axes <- unique(unlist(lapply(nd_cols, function(col) {
          col_val <- data[[col]]
          if (length(col_val) > 0L) {
            Reduce(intersect, lapply(col_val, nd_allowed_axes)) %||% character()
          } else {
            ptype <- attr(col_val, "ptype", exact = TRUE)
            if (inherits(ptype, "measure_nd_tbl")) {
              nd_allowed_axes(ptype)
            } else {
              character()
            }
          }
        })))
        axis_ids <- unique(c(meas_cols, meas_names, nd_axes))
        value_ids <- unique(c(meas_cols, meas_names))
      } else {
        axis_ids <- unique(c("location", meas_names))
        value_ids <- unique(c("value", meas_names))
      }
      check_ids("axis", axis_ids, "axis")
      check_ids("value", value_ids, "value")
    }
  }

  invisible(annotations)
}

.vocab_validate_attached <- function(x, call = rlang::caller_env()) {
  attached <- attr(x, "measure_annotations", exact = TRUE)
  if (is.null(attached)) {
    return(invisible(NULL))
  }
  validate_measure_annotations(attached, target = x, call = call)
  invisible(attached)
}
