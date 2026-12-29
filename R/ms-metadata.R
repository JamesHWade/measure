# ==============================================================================
# Optional MS Acquisition Metadata (Stream Context & MS/MS Precursors)
#
# Attaches validated stream-level context (technique, ionization mode/energy,
# mass resolution mode, paired detector offsets, instrument/analyzer, method
# link) and scan-level MS/MS precursor metadata (precursor scan ref, selected
# ion, isolation window, activation, collision energy) to a `measure_acquisition`
# without altering the fixed `measure-acquisition` v1 core tables.
# ==============================================================================

.ms_meta_stream_cols <- c(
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
)

.ms_meta_precursor_cols <- c(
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

.ms_meta_resolution_modes <- c("nominal", "high_resolution")

#' Create MS stream context and MS/MS precursor metadata
#'
#' Construct a validated `measure_ms_metadata` object holding optional
#' stream-level acquisition context (such as ionization mode, detector time
#' offsets for paired DAD/MS runs, and instrument/method identifiers) and
#' scan-level MS/MS precursor metadata (precursor scan reference, selected ion,
#' isolation window offsets, activation method, and collision energy).
#'
#' Attach the metadata to a [measure_acquisition()] with
#' [measure_set_ms_metadata()] and inspect it with [measure_get_ms_metadata()].
#' When saved with [write_measure_acquisition()], non-empty metadata is stored
#' in an optional `measure-ms-metadata` v1 sidecar, leaving the twelve core v1
#' tables unchanged.
#'
#' @param stream_context Optional data frame with required column `stream_id`
#'   (unique) and optional columns `technique`, `ionization_mode`,
#'   `ionization_energy`, `ionization_energy_unit`, `mass_resolution_mode`
#'   (`"nominal"` or `"high_resolution"`), `detector_offset`,
#'   `detector_offset_unit`, `instrument_model`, `analyzer`, and `method_id`.
#'   `NULL` creates a typed empty table.
#' @param precursors Optional data frame with required column `scan_id` and
#'   optional columns `precursor_index` (defaults to `1L` within each scan when
#'   omitted and unique per scan), `precursor_scan_id`, `selected_ion_mz`,
#'   `selected_ion_intensity`, `selected_ion_charge`, `isolation_target_mz`,
#'   `isolation_lower_offset`, `isolation_upper_offset`, `activation_method`,
#'   `collision_energy`, and `collision_energy_unit`. `NULL` creates a typed
#'   empty table.
#'
#' @details
#' Nothing is inferred: omitted fields stay typed missing values. Physical
#' quantities with units (`ionization_energy`, `detector_offset`, and
#' `collision_energy`) require a nonblank matching unit column whenever a
#' numeric value is supplied. Unknown columns and duplicate keys are rejected.
#'
#' `stream_context$stream_id` may refer to either an `"ms"` stream or an `"nd"`
#' stream (for example, to record a declared detector delay between a paired
#' DAD array stream and an MS stream). `precursors$scan_id` must refer to a
#' scan in the acquisition when attached; `precursor_scan_id` is opaque text
#' and need not appear in `scans$scan_id` so windowed MS2 subsets retain their
#' parent reference.
#'
#' @return An S3 list of class `measure_ms_metadata` with components
#'   `stream_context` and `precursors`.
#'
#' @seealso [measure_acquisition()], [measure_get_ms_metadata()],
#'   [measure_set_ms_metadata()]
#' @examples
#' meta <- measure_ms_metadata(
#'   stream_context = tibble::tibble(
#'     stream_id = c("dad", "ms1"),
#'     technique = c("lc-dad", "lc-ms"),
#'     ionization_mode = c(NA_character_, "esi"),
#'     detector_offset = c(0, 0.08),
#'     detector_offset_unit = c("min", "min")
#'   ),
#'   precursors = tibble::tibble(
#'     scan_id = "scan=2",
#'     precursor_index = 1L,
#'     precursor_scan_id = "scan=1",
#'     selected_ion_mz = 415.211,
#'     selected_ion_charge = 1L,
#'     isolation_target_mz = 415.2,
#'     isolation_lower_offset = 0.5,
#'     isolation_upper_offset = 0.5,
#'     activation_method = "CID",
#'     collision_energy = 20,
#'     collision_energy_unit = "eV"
#'   )
#' )
#' meta
#' @export
measure_ms_metadata <- function(stream_context = NULL, precursors = NULL) {
  call <- rlang::current_env()
  stream_context <- .ms_meta_canonical_stream_context(
    stream_context,
    call = call
  )
  precursors <- .ms_meta_canonical_precursors(precursors, call = call)
  out <- structure(
    list(
      stream_context = stream_context,
      precursors = precursors
    ),
    class = c("measure_ms_metadata", "list")
  )
  validate_measure_ms_metadata(out)
  out
}

#' Test whether an object is MS acquisition metadata
#'
#' @param x Object to test.
#'
#' @return `TRUE` if `x` inherits from `measure_ms_metadata`, else `FALSE`.
#'
#' @export
is_measure_ms_metadata <- function(x) {
  inherits(x, "measure_ms_metadata")
}

#' Validate MS acquisition metadata
#'
#' Rechecks schema, numeric ranges, unit pairing, uniqueness, and (when
#' `target` is supplied) foreign-key references against a
#' [measure_acquisition()].
#'
#' @param x A `measure_ms_metadata` object.
#' @param target Optional [measure_acquisition()] to validate `stream_id` and
#'   `scan_id` references against.
#'
#' @return `x`, invisibly, when valid.
#'
#' @export
validate_measure_ms_metadata <- function(x, target = NULL) {
  .ms_meta_validate(x, target = target, call = rlang::current_env())
  invisible(x)
}

#' Retrieve or attach MS metadata on an acquisition
#'
#' `measure_get_ms_metadata()` returns the validated [measure_ms_metadata()]
#' attached to a [measure_acquisition()], or `NULL` when none is attached.
#' `measure_set_ms_metadata()` validates `metadata` against `x` and attaches it
#' (or removes it when `metadata` is `NULL` or empty).
#'
#' @param x A [measure_acquisition()].
#' @param metadata A [measure_ms_metadata()] object, or `NULL` to clear
#'   attached MS metadata.
#'
#' @return `measure_get_ms_metadata()` returns a `measure_ms_metadata` object
#'   or `NULL`. `measure_set_ms_metadata()` returns the updated
#'   `measure_acquisition`.
#'
#' @seealso [measure_ms_metadata()], [measure_acquisition()]
#' @examples
#' rec <- measure_record(
#'   samples = tibble::tibble(sample_id = "s1"),
#'   injections = tibble::tibble(injection_id = "inj1", sample_id = "s1"),
#'   channels = tibble::tibble(channel_id = "ms")
#' )
#' acq <- measure_acquisition(
#'   rec,
#'   streams = tibble::tibble(
#'     stream_id = "ms1", injection_id = "inj1", channel_id = "ms",
#'     kind = "ms", time_unit = "s", mz_unit = "m/z"
#'   ),
#'   scans = tibble::tibble(
#'     scan_id = "scan=1", stream_id = "ms1", scan_index = 1L,
#'     scan_status = "acquired", retention_time = 10,
#'     polarity = "positive", ms_level = 1L, spectrum_type = "centroid",
#'     .measures = list(new_measure_tbl(100, 50))
#'   )
#' )
#' meta <- measure_ms_metadata(
#'   stream_context = tibble::tibble(
#'     stream_id = "ms1",
#'     technique = "gc-ms",
#'     ionization_mode = "ei",
#'     ionization_energy = 70,
#'     ionization_energy_unit = "eV",
#'     mass_resolution_mode = "nominal"
#'   )
#' )
#' acq <- measure_set_ms_metadata(acq, meta)
#' measure_get_ms_metadata(acq)
#' @export
measure_get_ms_metadata <- function(x) {
  call <- rlang::current_env()
  if (!is_measure_acquisition(x)) {
    cli::cli_abort(
      "{.arg x} must be a {.cls measure_acquisition} object.",
      call = call
    )
  }
  meta <- attr(x, "measure_ms_metadata", exact = TRUE)
  if (is.null(meta)) {
    return(NULL)
  }
  .ms_meta_validate(meta, target = x, call = call)
  meta
}

#' @rdname measure_get_ms_metadata
#' @export
measure_set_ms_metadata <- function(x, metadata) {
  call <- rlang::current_env()
  if (!is_measure_acquisition(x)) {
    cli::cli_abort(
      "{.arg x} must be a {.cls measure_acquisition} object.",
      call = call
    )
  }
  validate_measure_acquisition(x)
  if (is.null(metadata)) {
    attr(x, "measure_ms_metadata") <- NULL
    return(x)
  }
  .ms_meta_validate(metadata, target = x, call = call)
  if (.ms_meta_is_empty(metadata)) {
    attr(x, "measure_ms_metadata") <- NULL
    return(x)
  }
  attr(x, "measure_ms_metadata") <- metadata
  validate_measure_acquisition(x)
  x
}

#' @rdname measure_ms_metadata
#' @param x A `measure_ms_metadata` object.
#' @param ... Additional arguments; currently unused.
#' @export
print.measure_ms_metadata <- function(x, ...) {
  validate_measure_ms_metadata(x)
  cat("<measure_ms_metadata>\n")
  cat("  Stream context rows: ", nrow(x$stream_context), "\n", sep = "")
  cat("  Precursor rows: ", nrow(x$precursors), "\n", sep = "")
  invisible(x)
}

#' Tidy MS acquisition metadata
#'
#' Return either the `precursors` table or the `stream_context` table from a
#' [measure_ms_metadata()] object.
#'
#' @param x A [measure_ms_metadata()] object.
#' @param type Which table to return: `"precursors"` or `"stream_context"`.
#' @param ... Reserved; currently unused.
#'
#' @return A tibble.
#'
#' @export
tidy.measure_ms_metadata <- function(
  x,
  type = c("precursors", "stream_context"),
  ...
) {
  rlang::check_dots_empty()
  validate_measure_ms_metadata(x)
  type <- rlang::arg_match(type)
  x[[type]]
}

# ------------------------------------------------------------------------------
# Internal canonicalizers and validators
# ------------------------------------------------------------------------------

.ms_meta_is_empty <- function(x) {
  nrow(x$stream_context) == 0L && nrow(x$precursors) == 0L
}

.ms_meta_empty_stream_context <- function() {
  tibble::tibble(
    stream_id = character(),
    technique = character(),
    ionization_mode = character(),
    ionization_energy = double(),
    ionization_energy_unit = character(),
    mass_resolution_mode = character(),
    detector_offset = double(),
    detector_offset_unit = character(),
    instrument_model = character(),
    analyzer = character(),
    method_id = character()
  )
}

.ms_meta_empty_precursors <- function() {
  tibble::tibble(
    scan_id = character(),
    precursor_index = integer(),
    precursor_scan_id = character(),
    selected_ion_mz = double(),
    selected_ion_intensity = double(),
    selected_ion_charge = integer(),
    isolation_target_mz = double(),
    isolation_lower_offset = double(),
    isolation_upper_offset = double(),
    activation_method = character(),
    collision_energy = double(),
    collision_energy_unit = character()
  )
}

.ms_meta_check_input_df <- function(x, table, columns, required, call) {
  if (is.null(x)) {
    return(NULL)
  }
  if (!is.data.frame(x)) {
    cli::cli_abort("{.arg {table}} must be a data frame or NULL.", call = call)
  }
  col_names <- names(x)
  if (is.null(col_names) || anyNA(col_names) || anyDuplicated(col_names)) {
    cli::cli_abort(
      "{.arg {table}} must have unique, nonmissing column names.",
      call = call
    )
  }
  unknown <- setdiff(col_names, columns)
  if (length(unknown) > 0L) {
    cli::cli_abort(
      "{.arg {table}} contains unknown column{?s}: {.field {unknown}}.",
      call = call
    )
  }
  missing <- setdiff(required, col_names)
  if (length(missing) > 0L) {
    cli::cli_abort(
      "{.arg {table}} is missing required column{?s}: {.field {missing}}.",
      call = call
    )
  }
  x
}

.ms_meta_canonical_text <- function(x, field, nullable = TRUE, call) {
  if (is.null(x)) {
    cli::cli_abort("{.field {field}} cannot be NULL.", call = call)
  }
  if (typeof(x) != "character" || !is.null(attributes(x))) {
    cli::cli_abort(
      "{.field {field}} must be a plain character vector.",
      call = call
    )
  }
  if (any(Encoding(x) == "bytes") || !all(validUTF8(x))) {
    cli::cli_abort("{.field {field}} must contain valid UTF-8.", call = call)
  }
  if (!nullable && anyNA(x)) {
    cli::cli_abort(
      "{.field {field}} cannot contain missing values.",
      call = call
    )
  }
  present <- !is.na(x)
  if (!all(nzchar(trimws(x[present])))) {
    cli::cli_abort(
      "{.field {field}} cannot contain blank strings; use NA for unknown values.",
      call = call
    )
  }
  enc2utf8(x)
}

.ms_meta_canonical_double <- function(
  x,
  field,
  positive = FALSE,
  nonnegative = FALSE,
  call
) {
  if (!typeof(x) %in% c("integer", "double") || !is.null(attributes(x))) {
    cli::cli_abort(
      "{.field {field}} must be a plain numeric vector.",
      call = call
    )
  }
  out <- as.double(x)
  if (any(is.nan(out)) || any(!is.na(out) & !is.finite(out))) {
    cli::cli_abort(
      "{.field {field}} must contain finite numeric values or NA.",
      call = call
    )
  }
  present <- !is.na(out)
  if (positive && any(out[present] <= 0)) {
    cli::cli_abort(
      "{.field {field}} must contain strictly positive values or NA.",
      call = call
    )
  }
  if (nonnegative && any(out[present] < 0)) {
    cli::cli_abort(
      "{.field {field}} must contain nonnegative values or NA.",
      call = call
    )
  }
  out[present & out == 0] <- 0
  out
}

.ms_meta_canonical_int <- function(
  x,
  field,
  nullable = TRUE,
  positive = TRUE,
  call
) {
  if (!typeof(x) %in% c("integer", "double") || !is.null(attributes(x))) {
    cli::cli_abort(
      "{.field {field}} must be a plain integer vector.",
      call = call
    )
  }
  if (typeof(x) == "double") {
    if (any(is.nan(x)) || any(!is.na(x) & !is.finite(x))) {
      cli::cli_abort(
        "{.field {field}} must contain whole numbers or NA.",
        call = call
      )
    }
    present <- !is.na(x)
    if (
      any(x[present] != floor(x[present])) ||
        any(abs(x[present]) > .Machine$integer.max)
    ) {
      cli::cli_abort(
        "{.field {field}} must contain representable whole numbers.",
        call = call
      )
    }
    x <- as.integer(x)
  }
  if (!nullable && anyNA(x)) {
    cli::cli_abort(
      "{.field {field}} cannot contain missing values.",
      call = call
    )
  }
  present <- !is.na(x)
  if (positive && any(x[present] < 1L)) {
    cli::cli_abort(
      "{.field {field}} must contain positive integers.",
      call = call
    )
  }
  x
}

.ms_meta_canonical_stream_context <- function(x, call) {
  x <- .ms_meta_check_input_df(
    x,
    table = "stream_context",
    columns = .ms_meta_stream_cols,
    required = "stream_id",
    call = call
  )
  if (is.null(x) || nrow(x) == 0L) {
    return(.ms_meta_empty_stream_context())
  }
  n <- nrow(x)
  get_chr <- function(col, nullable = TRUE) {
    vals <- if (col %in% names(x)) x[[col]] else rep(NA_character_, n)
    .ms_meta_canonical_text(
      vals,
      paste0("stream_context$", col),
      nullable = nullable,
      call = call
    )
  }
  get_dbl <- function(col, positive = FALSE) {
    vals <- if (col %in% names(x)) x[[col]] else rep(NA_real_, n)
    .ms_meta_canonical_double(
      vals,
      paste0("stream_context$", col),
      positive = positive,
      call = call
    )
  }
  tibble::tibble(
    stream_id = get_chr("stream_id", nullable = FALSE),
    technique = get_chr("technique"),
    ionization_mode = get_chr("ionization_mode"),
    ionization_energy = get_dbl("ionization_energy", positive = TRUE),
    ionization_energy_unit = get_chr("ionization_energy_unit"),
    mass_resolution_mode = get_chr("mass_resolution_mode"),
    detector_offset = get_dbl("detector_offset"),
    detector_offset_unit = get_chr("detector_offset_unit"),
    instrument_model = get_chr("instrument_model"),
    analyzer = get_chr("analyzer"),
    method_id = get_chr("method_id")
  )
}

.ms_meta_canonical_precursors <- function(x, call) {
  x <- .ms_meta_check_input_df(
    x,
    table = "precursors",
    columns = .ms_meta_precursor_cols,
    required = "scan_id",
    call = call
  )
  if (is.null(x) || nrow(x) == 0L) {
    return(.ms_meta_empty_precursors())
  }
  n <- nrow(x)
  scan_id <- .ms_meta_canonical_text(
    x$scan_id,
    "precursors$scan_id",
    nullable = FALSE,
    call = call
  )
  if ("precursor_index" %in% names(x)) {
    precursor_index <- .ms_meta_canonical_int(
      x$precursor_index,
      "precursors$precursor_index",
      nullable = FALSE,
      positive = TRUE,
      call = call
    )
  } else {
    if (anyDuplicated(scan_id)) {
      cli::cli_abort(
        "{.field precursors$precursor_index} is required when a scan has multiple precursors.",
        call = call
      )
    }
    precursor_index <- rep(1L, n)
  }

  get_chr <- function(col) {
    vals <- if (col %in% names(x)) x[[col]] else rep(NA_character_, n)
    .ms_meta_canonical_text(vals, paste0("precursors$", col), call = call)
  }
  get_dbl <- function(col, positive = FALSE, nonnegative = FALSE) {
    vals <- if (col %in% names(x)) x[[col]] else rep(NA_real_, n)
    .ms_meta_canonical_double(
      vals,
      paste0("precursors$", col),
      positive = positive,
      nonnegative = nonnegative,
      call = call
    )
  }
  charge <- if ("selected_ion_charge" %in% names(x)) {
    .ms_meta_canonical_int(
      x$selected_ion_charge,
      "precursors$selected_ion_charge",
      nullable = TRUE,
      positive = TRUE,
      call = call
    )
  } else {
    rep(NA_integer_, n)
  }

  tibble::tibble(
    scan_id = scan_id,
    precursor_index = precursor_index,
    precursor_scan_id = get_chr("precursor_scan_id"),
    selected_ion_mz = get_dbl("selected_ion_mz", positive = TRUE),
    selected_ion_intensity = get_dbl(
      "selected_ion_intensity",
      nonnegative = TRUE
    ),
    selected_ion_charge = charge,
    isolation_target_mz = get_dbl("isolation_target_mz", positive = TRUE),
    isolation_lower_offset = get_dbl(
      "isolation_lower_offset",
      nonnegative = TRUE
    ),
    isolation_upper_offset = get_dbl(
      "isolation_upper_offset",
      nonnegative = TRUE
    ),
    activation_method = get_chr("activation_method"),
    collision_energy = get_dbl("collision_energy", nonnegative = TRUE),
    collision_energy_unit = get_chr("collision_energy_unit")
  )
}

.ms_meta_validate_table_shape <- function(tbl, expected_cols, table, call) {
  if (
    !tibble::is_tibble(tbl) ||
      !identical(class(tbl), .acq_table_class) ||
      !identical(names(tbl), expected_cols)
  ) {
    cli::cli_abort(
      "MS metadata component {.field {table}} must be a canonical tibble with columns {.field {expected_cols}}.",
      call = call
    )
  }
  .acq_check_attributes(
    tbl,
    c("row.names", "names", "class"),
    paste0("ms_metadata$", table)
  )
  if (!identical(row.names(tbl), as.character(seq_len(nrow(tbl))))) {
    cli::cli_abort(
      "MS metadata component {.field {table}} must have automatic row names.",
      call = call
    )
  }
  if (any(lengths(tbl) != nrow(tbl))) {
    cli::cli_abort(
      "MS metadata component {.field {table}} has mismatched column lengths.",
      call = call
    )
  }
  invisible(tbl)
}

.ms_meta_validate <- function(x, target = NULL, call = rlang::caller_env()) {
  if (
    !is.list(x) ||
      !identical(class(x), c("measure_ms_metadata", "list"))
  ) {
    cli::cli_abort(
      "{.arg x} must be a {.cls measure_ms_metadata} object.",
      call = call
    )
  }
  .acq_check_attributes(x, c("names", "class"), "ms_metadata")
  if (!identical(names(x), c("stream_context", "precursors"))) {
    cli::cli_abort(
      "A {.cls measure_ms_metadata} must have components {.field stream_context} and {.field precursors} in order.",
      call = call
    )
  }

  sc <- .ms_meta_validate_table_shape(
    x$stream_context,
    .ms_meta_stream_cols,
    "stream_context",
    call
  )
  pr <- .ms_meta_validate_table_shape(
    x$precursors,
    .ms_meta_precursor_cols,
    "precursors",
    call
  )

  # Validate stream_context columns and semantics
  .ms_meta_canonical_text(
    sc$stream_id,
    "stream_context$stream_id",
    nullable = FALSE,
    call = call
  )
  if (anyDuplicated(sc$stream_id)) {
    cli::cli_abort(
      "{.field stream_context$stream_id} must be unique.",
      call = call
    )
  }
  for (col in c(
    "technique",
    "ionization_mode",
    "ionization_energy_unit",
    "mass_resolution_mode",
    "detector_offset_unit",
    "instrument_model",
    "analyzer",
    "method_id"
  )) {
    .ms_meta_canonical_text(
      sc[[col]],
      paste0("stream_context$", col),
      nullable = TRUE,
      call = call
    )
  }
  if (
    any(
      !is.na(sc$mass_resolution_mode) &
        !sc$mass_resolution_mode %in% .ms_meta_resolution_modes
    )
  ) {
    cli::cli_abort(
      "{.field stream_context$mass_resolution_mode} must be {.val nominal}, {.val high_resolution}, or NA.",
      call = call
    )
  }
  for (col in c("ionization_energy", "detector_offset")) {
    if (typeof(sc[[col]]) != "double" || !is.null(attributes(sc[[col]]))) {
      cli::cli_abort(
        "{.field stream_context${col}} must be a plain double vector.",
        call = call
      )
    }
    .ms_meta_canonical_double(
      sc[[col]],
      paste0("stream_context$", col),
      positive = identical(col, "ionization_energy"),
      call = call
    )
    if (
      any(!is.na(sc[[col]]) & sc[[col]] == 0 & .ms_meta_signbit_neg(sc[[col]]))
    ) {
      cli::cli_abort(
        "{.field stream_context${col}} must not contain negative zero.",
        call = call
      )
    }
  }
  if (any(!is.na(sc$ionization_energy) & is.na(sc$ionization_energy_unit))) {
    cli::cli_abort(
      "{.field stream_context$ionization_energy_unit} is required whenever {.field ionization_energy} is supplied.",
      call = call
    )
  }
  if (any(!is.na(sc$detector_offset) & is.na(sc$detector_offset_unit))) {
    cli::cli_abort(
      "{.field stream_context$detector_offset_unit} is required whenever {.field detector_offset} is supplied.",
      call = call
    )
  }

  # Validate precursors columns and semantics
  .ms_meta_canonical_text(
    pr$scan_id,
    "precursors$scan_id",
    nullable = FALSE,
    call = call
  )
  if (
    typeof(pr$precursor_index) != "integer" ||
      !is.null(attributes(pr$precursor_index))
  ) {
    cli::cli_abort(
      "{.field precursors$precursor_index} must be a plain integer vector.",
      call = call
    )
  }
  .ms_meta_canonical_int(
    pr$precursor_index,
    "precursors$precursor_index",
    nullable = FALSE,
    positive = TRUE,
    call = call
  )
  if (nrow(pr) > 0L) {
    keys <- data.frame(
      scan_id = pr$scan_id,
      precursor_index = pr$precursor_index,
      stringsAsFactors = FALSE
    )
    if (anyDuplicated(keys)) {
      cli::cli_abort(
        "{.field precursors$precursor_index} must be unique within each {.field scan_id}.",
        call = call
      )
    }
  }
  for (col in c(
    "precursor_scan_id",
    "activation_method",
    "collision_energy_unit"
  )) {
    .ms_meta_canonical_text(
      pr[[col]],
      paste0("precursors$", col),
      nullable = TRUE,
      call = call
    )
  }
  if (
    typeof(pr$selected_ion_charge) != "integer" ||
      !is.null(attributes(pr$selected_ion_charge))
  ) {
    cli::cli_abort(
      "{.field precursors$selected_ion_charge} must be a plain integer vector.",
      call = call
    )
  }
  .ms_meta_canonical_int(
    pr$selected_ion_charge,
    "precursors$selected_ion_charge",
    nullable = TRUE,
    positive = TRUE,
    call = call
  )
  dbl_specs <- list(
    selected_ion_mz = list(positive = TRUE, nonnegative = FALSE),
    selected_ion_intensity = list(positive = FALSE, nonnegative = TRUE),
    isolation_target_mz = list(positive = TRUE, nonnegative = FALSE),
    isolation_lower_offset = list(positive = FALSE, nonnegative = TRUE),
    isolation_upper_offset = list(positive = FALSE, nonnegative = TRUE),
    collision_energy = list(positive = FALSE, nonnegative = TRUE)
  )
  for (col in names(dbl_specs)) {
    if (typeof(pr[[col]]) != "double" || !is.null(attributes(pr[[col]]))) {
      cli::cli_abort(
        "{.field precursors${col}} must be a plain double vector.",
        call = call
      )
    }
    .ms_meta_canonical_double(
      pr[[col]],
      paste0("precursors$", col),
      positive = dbl_specs[[col]]$positive,
      nonnegative = dbl_specs[[col]]$nonnegative,
      call = call
    )
    if (
      any(!is.na(pr[[col]]) & pr[[col]] == 0 & .ms_meta_signbit_neg(pr[[col]]))
    ) {
      cli::cli_abort(
        "{.field precursors${col}} must not contain negative zero.",
        call = call
      )
    }
  }
  if (any(!is.na(pr$collision_energy) & is.na(pr$collision_energy_unit))) {
    cli::cli_abort(
      "{.field precursors$collision_energy_unit} is required whenever {.field collision_energy} is supplied.",
      call = call
    )
  }

  # Foreign-key checks when validated against a measure_acquisition
  if (!is.null(target)) {
    if (!is_measure_acquisition(target)) {
      cli::cli_abort(
        "{.arg target} must be a {.cls measure_acquisition} or NULL.",
        call = call
      )
    }
    if (nrow(sc) > 0L && !all(sc$stream_id %in% target$streams$stream_id)) {
      unknown <- setdiff(sc$stream_id, target$streams$stream_id)
      cli::cli_abort(
        "MS metadata {.field stream_context$stream_id} references unknown stream{?s}: {.val {unknown}}.",
        call = call
      )
    }
    if (nrow(pr) > 0L && !all(pr$scan_id %in% target$scans$scan_id)) {
      unknown <- setdiff(pr$scan_id, target$scans$scan_id)
      cli::cli_abort(
        "MS metadata {.field precursors$scan_id} references unknown scan{?s}: {.val {unknown}}.",
        call = call
      )
    }
  }

  invisible(x)
}

.ms_meta_signbit_neg <- function(x) {
  out <- logical(length(x))
  zero <- which(!is.na(x) & x == 0)
  if (length(zero) > 0L) {
    out[zero] <- grepl("^-", sprintf("%a", x[zero]))
  }
  out
}

.ms_meta_validate_attached <- function(x, call = rlang::caller_env()) {
  meta <- attr(x, "measure_ms_metadata", exact = TRUE)
  if (is.null(meta)) {
    return(invisible(NULL))
  }
  .ms_meta_validate(meta, target = x, call = call)
  invisible(meta)
}
