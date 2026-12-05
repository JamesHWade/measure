# ==============================================================================
# Batch Quantitation Record Lineage
#
# Links scalar batch quantitation results back to measure_record injections,
# curves, parsed source-row spans/ordinals, source digests, candidate peak
# assignments, and calibration revisions with optional referential verification.
# ==============================================================================

#' Extract record-linked lineage from a quantified batch
#'
#' `measure_batch_lineage()` extracts a structured, audit-ready lineage view
#' from a [measure_quantify_batch()] result, connecting quantified outcomes back
#' to `measure_record` samples, injections, curves, source digests, parsed
#' source-row intervals and exact row ordinals, candidate peak assignments,
#' method parameters, and `calibration_revision`.
#'
#' When `record` is supplied, `measure_batch_lineage()` revalidates the
#' [measure_record()] and verifies referential integrity between the batch
#' result and `record` (channel membership, injection-to-sample links,
#' curve-to-injection/channel/source links, source SHA-256 digests, and peak
#' `.source_rows` containment).
#'
#' @param batch A `measure_batch_results` object returned by
#'   [measure_quantify_batch()].
#' @param record Optional [measure_record()] object to verify referential
#'   integrity against. When `NULL` (default), lineage is assembled from the
#'   provenance carried on `batch` and `method$record_verified` is `FALSE`.
#'
#' @return A `measure_batch_lineage` object (an S3 list) with five tibble
#'   components:
#'   - `method`: One-row tibble summarizing declared method settings,
#'     `result_type`, `response_mode`, `calibration_revision`, quantitation range,
#'     units, `record_verified`, and `measure_version`.
#'   - `sources`: Deduplicated source-file table (`source_id`, `source_name`,
#'     `source_sha256`, `n_curves`, `source_row_start`, `source_row_end`).
#'   - `assignments`: Per-injection, per-window (`"analyte"` and optional
#'     `"istd"`) peak assignment table with `n_peak_points`,
#'     `peak_source_row_start`, `peak_source_row_end`, and `.source_rows`
#'     (list-column of exact integer parsed source-row ordinals).
#'   - `candidates`: All in-window candidate peaks (`batch$candidates`),
#'     including non-selected ambiguous candidates in interfered injections.
#'   - `results`: The quantified per-injection results table (`batch$results`).
#'
#' @seealso [measure_quantify_batch()], [measure_record()],
#'   [measure_record_curves()]
#'
#' @examples
#' path <- system.file(
#'   "extdata",
#'   "lc_batch_control.csv",
#'   package = "measure",
#'   mustWork = TRUE
#' )
#' manifest_path <- system.file(
#'   "extdata",
#'   "lc_batch_manifest.csv",
#'   package = "measure",
#'   mustWork = TRUE
#' )
#' cols <- c(
#'   sample_id = "sample_id",
#'   injection_id = "injection_id",
#'   channel_id = "channel_id",
#'   channel_name = "channel_name",
#'   curve_id = "curve_id",
#'   axis_name = "axis_name",
#'   axis_unit = "axis_unit",
#'   value_name = "value_name",
#'   value_unit = "value_unit",
#'   location = "location",
#'   value = "value"
#' )
#' rec <- read_measure_record_delim(path, cols, source_id = "lc-batch-control")
#' manifest <- utils::read.csv(manifest_path, stringsAsFactors = FALSE)
#' batch <- measure_quantify_batch(
#'   rec,
#'   manifest,
#'   window = c(4.8, 5.6),
#'   analyte = "caffeine_control",
#'   conc_unit = "mg/L",
#'   calibration_revision = "cal-control-v1",
#'   min_prominence = 1.0
#' )
#' lin <- measure_batch_lineage(batch, record = rec)
#' lin
#' tidy(lin, type = "assignments")
#'
#' @export
measure_batch_lineage <- function(batch, record = NULL) {
  if (!is_measure_batch_results(batch)) {
    cli::cli_abort(
      "{.arg batch} must be a {.cls measure_batch_results} object from {.fn measure_quantify_batch}."
    )
  }

  record_verified <- FALSE
  if (!is.null(record)) {
    .verify_batch_record_lineage(batch, record)
    record_verified <- TRUE
  }

  res <- batch$results
  m <- batch$method

  # Build deduplicated source table
  has_source <- !is.na(res$source_id)
  if (any(has_source)) {
    src_ids <- unique(res$source_id[has_source])
    src_rows_list <- lapply(src_ids, function(sid) {
      sub <- res[has_source & res$source_id == sid, , drop = FALSE]
      starts <- sub$source_row_start[!is.na(sub$source_row_start)]
      ends <- sub$source_row_end[!is.na(sub$source_row_end)]
      tibble::tibble(
        source_id = sid,
        source_name = sub$source_name[[1L]],
        source_sha256 = sub$source_sha256[[1L]],
        n_curves = nrow(sub),
        source_row_start = if (length(starts) > 0L) {
          min(starts)
        } else {
          NA_integer_
        },
        source_row_end = if (length(ends) > 0L) max(ends) else NA_integer_
      )
    })
    sources_tbl <- purrr::list_rbind(src_rows_list)
  } else {
    sources_tbl <- tibble::tibble(
      source_id = character(),
      source_name = character(),
      source_sha256 = character(),
      n_curves = integer(),
      source_row_start = integer(),
      source_row_end = integer()
    )
  }

  # Attach batch-level injection outcome metadata to per-window peak assignments
  assignments_base <- batch$.peak_lineage
  if (!is.data.frame(assignments_base)) {
    cli::cli_abort(
      c(
        "{.arg batch} is missing internal peak lineage metadata ({.field .peak_lineage}).",
        "i" = "Re-run {.fn measure_quantify_batch} to generate a lineage-enabled batch result."
      )
    )
  }
  res_match <- match(assignments_base$injection_id, res$injection_id)
  assignments_tbl <- tibble::add_column(
    assignments_base,
    injection_type = res$injection_type[res_match],
    result_type = res$result_type[res_match],
    calibration_revision = res$calibration_revision[res_match],
    outcome = res$outcome[res_match],
    qc_status = res$qc_status[res_match],
    .after = "channel_id"
  )

  method_tbl <- tibble::tibble(
    result_type = m$result_type,
    response_mode = m$response_mode,
    analyte = m$analyte,
    istd_name = m$istd_name %||% NA_character_,
    channel_id = m$channel_id,
    window_min = as.numeric(m$window[[1L]]),
    window_max = as.numeric(m$window[[2L]]),
    istd_window_min = if (!is.null(m$istd_window)) {
      as.numeric(m$istd_window[[1L]])
    } else {
      NA_real_
    },
    istd_window_max = if (!is.null(m$istd_window)) {
      as.numeric(m$istd_window[[2L]])
    } else {
      NA_real_
    },
    istd_conc_source = m$istd_conc_source %||% "none",
    calibration_revision = m$calibration_revision,
    model = m$model,
    weights = m$weights,
    origin = isTRUE(m$origin),
    lloq = as.numeric(m$lloq),
    uloq = as.numeric(m$uloq),
    r_squared = as.numeric(batch$calibration$diagnostics$r_squared),
    conc_unit = m$conc_unit %||% NA_character_,
    axis_unit = if (length(m$axis_unit) > 0L) {
      paste(m$axis_unit, collapse = ", ")
    } else {
      NA_character_
    },
    value_unit = if (length(m$value_unit) > 0L) {
      paste(m$value_unit, collapse = ", ")
    } else {
      NA_character_
    },
    peak_algorithm = m$peak_algorithm,
    integration_method = m$integration_method,
    baseline = m$baseline,
    qc_acceptance_pct = as.numeric(m$qc_acceptance_pct),
    n_injections = nrow(res),
    n_sources = nrow(sources_tbl),
    record_verified = record_verified,
    measure_version = as.character(utils::packageVersion("measure"))
  )

  structure(
    list(
      method = method_tbl,
      sources = sources_tbl,
      assignments = assignments_tbl,
      candidates = batch$candidates,
      results = res
    ),
    class = c("measure_batch_lineage", "list")
  )
}

#' Test whether an object is a batch lineage summary
#'
#' @param x Object to test.
#'
#' @return `TRUE` if `x` inherits from `measure_batch_lineage`; otherwise
#'   `FALSE`.
#'
#' @export
is_measure_batch_lineage <- function(x) {
  inherits(x, "measure_batch_lineage")
}

#' @rdname measure_batch_lineage
#' @param x A `measure_batch_lineage` object.
#' @param ... Additional arguments (unused).
#' @export
print.measure_batch_lineage <- function(x, ...) {
  m <- x$method
  cat("<measure_batch_lineage>\n")
  cat(
    "  Analyte: ",
    m$analyte[[1L]],
    " (channel: ",
    m$channel_id[[1L]],
    ", revision: ",
    m$calibration_revision[[1L]],
    ")\n",
    sep = ""
  )
  cat(
    "  Result type: ",
    m$result_type[[1L]],
    " (",
    m$response_mode[[1L]],
    ")\n",
    sep = ""
  )
  if (!is.na(m$istd_name[[1L]])) {
    cat("  Internal standard: ", m$istd_name[[1L]], "\n", sep = "")
  }
  cat(
    "  Record verified: ",
    if (isTRUE(m$record_verified[[1L]])) "yes" else "no",
    "\n",
    sep = ""
  )
  cat(
    "  Tables: ",
    nrow(x$results),
    " results, ",
    nrow(x$assignments),
    " peak assignments, ",
    nrow(x$candidates),
    " window candidates, ",
    nrow(x$sources),
    " source",
    if (nrow(x$sources) == 1L) "" else "s",
    "\n",
    sep = ""
  )
  invisible(x)
}

#' @rdname measure_batch_lineage
#' @param type Which lineage table to return: `"results"` (default),
#'   `"assignments"`, `"candidates"`, `"sources"`, or `"method"`.
#' @importFrom generics tidy
#' @export
tidy.measure_batch_lineage <- function(
  x,
  type = c("results", "assignments", "candidates", "sources", "method"),
  ...
) {
  type <- rlang::arg_match(type)
  x[[type]]
}

# ==============================================================================
# Internal record referential-integrity check
# ==============================================================================

.verify_batch_record_lineage <- function(
  batch,
  record,
  call = rlang::caller_env()
) {
  validate_measure_record(record)
  res <- batch$results
  channel_id <- batch$method$channel_id

  if (!channel_id %in% record$channels$channel_id) {
    cli::cli_abort(
      "Batch channel {.val {channel_id}} was not found in {.field record$channels}.",
      call = call
    )
  }

  # Verify injection -> sample links
  inj_idx <- match(res$injection_id, record$injections$injection_id)
  if (anyNA(inj_idx)) {
    missing_inj <- res$injection_id[is.na(inj_idx)]
    cli::cli_abort(
      "Batch injection{?s} not found in {.field record$injections}: {.val {missing_inj}}.",
      call = call
    )
  }
  rec_sample_id <- record$injections$sample_id[inj_idx]
  bad_sample <- res$sample_id != rec_sample_id
  if (any(bad_sample)) {
    bad_inj <- res$injection_id[bad_sample][[1L]]
    cli::cli_abort(
      "Sample ID mismatch for injection {.val {bad_inj}} between batch results and {.arg record}.",
      call = call
    )
  }

  # Verify curve -> injection, channel, source links
  curve_idx <- match(res$curve_id, record$curves$curve_id)
  if (anyNA(curve_idx)) {
    missing_curves <- res$curve_id[is.na(curve_idx)]
    cli::cli_abort(
      "Batch curve{?s} not found in {.field record$curves}: {.val {missing_curves}}.",
      call = call
    )
  }
  rec_curve_inj <- record$curves$injection_id[curve_idx]
  if (any(res$injection_id != rec_curve_inj)) {
    bad_curve <- res$curve_id[res$injection_id != rec_curve_inj][[1L]]
    cli::cli_abort(
      "Curve {.val {bad_curve}} does not belong to its recorded injection in {.arg record}.",
      call = call
    )
  }
  rec_curve_ch <- record$curves$channel_id[curve_idx]
  if (any(res$channel_id != rec_curve_ch)) {
    bad_curve <- res$curve_id[res$channel_id != rec_curve_ch][[1L]]
    cli::cli_abort(
      "Curve {.val {bad_curve}} does not belong to channel {.val {channel_id}} in {.arg record}.",
      call = call
    )
  }

  rec_curve_src <- record$curves$source_id[curve_idx]
  src_mismatch <- (is.na(res$source_id) != is.na(rec_curve_src)) |
    (!is.na(res$source_id) & res$source_id != rec_curve_src)
  if (any(src_mismatch)) {
    bad_curve <- res$curve_id[src_mismatch][[1L]]
    cli::cli_abort(
      "Source ID mismatch for curve {.val {bad_curve}} between batch results and {.arg record}.",
      call = call
    )
  }

  # Verify source metadata and SHA-256 digests for declared sources
  has_src <- !is.na(res$source_id)
  if (any(has_src)) {
    src_idx <- match(res$source_id[has_src], record$sources$source_id)
    if (anyNA(src_idx)) {
      missing_src <- unique(res$source_id[has_src][is.na(src_idx)])
      cli::cli_abort(
        "Batch source{?s} not found in {.field record$sources}: {.val {missing_src}}.",
        call = call
      )
    }

    batch_sha <- res$source_sha256[has_src]
    rec_sha <- record$sources$source_sha256[src_idx]
    sha_mismatch <- (is.na(batch_sha) != is.na(rec_sha)) |
      (!is.na(batch_sha) & batch_sha != rec_sha)
    if (any(sha_mismatch)) {
      bad_src <- res$source_id[has_src][sha_mismatch][[1L]]
      cli::cli_abort(
        "Source SHA-256 digest mismatch for source {.val {bad_src}} between batch results and {.arg record}.",
        call = call
      )
    }

    batch_name <- res$source_name[has_src]
    rec_name <- record$sources$source_name[src_idx]
    name_mismatch <- (is.na(batch_name) != is.na(rec_name)) |
      (!is.na(batch_name) & batch_name != rec_name)
    if (any(name_mismatch)) {
      bad_src <- res$source_id[has_src][name_mismatch][[1L]]
      cli::cli_abort(
        "Source name mismatch for source {.val {bad_src}} between batch results and {.arg record}.",
        call = call
      )
    }
  }

  # Verify peak .source_rows are contained within each curve's parsed .source_rows
  assignments <- batch$.peak_lineage
  if (is.data.frame(assignments) && nrow(assignments) > 0L) {
    has_any_pk_rows <- any(vapply(
      assignments$.source_rows,
      function(r) length(r) > 0L,
      logical(1)
    ))
    if (has_any_pk_rows) {
      if (
        !(".source_rows" %in% names(record$curves)) ||
          !is.list(record$curves$.source_rows)
      ) {
        cli::cli_abort(
          "Record verification requires {.field record$curves$.source_rows} to be a list-column of integer source-row ordinals.",
          call = call
        )
      }
      a_curve_idx <- match(assignments$curve_id, record$curves$curve_id)
      for (i in seq_len(nrow(assignments))) {
        pk_rows <- assignments$.source_rows[[i]]
        if (length(pk_rows) > 0L) {
          c_idx <- a_curve_idx[[i]]
          rec_rows <- if (!is.na(c_idx)) {
            record$curves$.source_rows[[c_idx]]
          } else {
            NULL
          }
          if (
            is.null(rec_rows) ||
              !is.integer(rec_rows) ||
              !all(pk_rows %in% rec_rows)
          ) {
            cli::cli_abort(
              "Peak source-row ordinals for injection {.val {assignments$injection_id[[i]]}} ({assignments$window_role[[i]]}) are not contained in {.field record$curves$.source_rows}.",
              call = call
            )
          }
        }
      }
    }
  }

  invisible(TRUE)
}
