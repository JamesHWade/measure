#' Prepare one correspondence track for retention-model fitting
#'
#' Select a track from [measure_correspondence()] and match its observations
#' to a run manifest. The track ID becomes the fitting identifier, even for
#' an unknown compound. A reference match remains separate evidence.
#'
#' The manifest supplies the method revision and declares that locations
#' are detector times in minutes. Check the assignments and units before
#' fitting. To evaluate a held-out gradient, construct the correspondence
#' from training runs alone. Matching peaks across the entire campaign can
#' let held-out observations influence the training assignments.
#'
#' @param correspondence A [measure_correspondence()] result, optionally
#'   revised with [measure_correspondence_revise()].
#' @param track_id One track identifier in `summary(correspondence)`.
#' @param runs A data frame of character columns with one row per run.
#'   Supply `run_id`, `method_id`, `method_revision`, `source_id` and
#'   `time_unit` (always `"min"`). Optional `source_sha256` values must
#'   agree with any digest supplied for the corresponding feature.
#'
#' @return A tibble in manifest order for [measure_retention_fit()].
#'   Only a detection without a conflict supplies an observed time.
#'   Ambiguity, a conflict or a manual removal that is still unresolved
#'   gives `"unresolved"`. Other empty cells are `"missing"`.
#'   The result keeps the assignment revision per cell and the active
#'   `correspondence_revision`, along with the original detection status,
#'   track label and record level, reference ID and feature evidence.
#'
#' @examples
#' obs <- tibble::tibble(
#'   run_id = c("r1", "r2"), feature_id = c("p1", "p1"),
#'   location = c(4, 4.1), method_id = "screen",
#'   source_id = c("file-1", "file-2")
#' )
#' corr <- measure_correspondence(obs, rt_sigma = 1)
#' manifest <- tibble::tibble(
#'   run_id = c("r2", "r1"), method_id = "screen",
#'   method_revision = "method-v1", source_id = c("file-2", "file-1"),
#'   time_unit = "min"
#' )
#' measure_retention_track(corr, corr$tracks$track_id[[1]], manifest)
#' @export
measure_retention_track <- function(correspondence, track_id, runs) {
  if (!is_measure_correspondence(correspondence)) {
    cli::cli_abort("Supply a {.cls measure_correspondence} object.")
  }
  .retention_id(track_id, "track_id")
  rlang::check_data_frame(runs)
  manifest <- .retention_manifest(runs)
  revision <- correspondence$method$assignment_revision
  .retention_id(revision, "correspondence_revision")
  track <- .correspondence_track(correspondence, track_id, manifest$run_id)
  cells <- track$cells
  hit <- track$hit
  declared <- function(x) !is.na(x) & nzchar(trimws(x))
  for (field in intersect(
    c("method_id", "method_revision", "source_id"),
    names(hit)
  )) {
    mismatch <- declared(hit[[field]]) & hit[[field]] != manifest[[field]]
    if (any(mismatch)) {
      cli::cli_abort(
        "Correspondence {.field {field}} does not match the run manifest for {.val {manifest$run_id[mismatch]}}."
      )
    }
  }
  digest <- hit$source_sha256
  if ("source_sha256" %in% names(manifest)) {
    supplied <- manifest$source_sha256
    if (any(declared(digest) & declared(supplied) & digest != supplied)) {
      cli::cli_abort(
        "Correspondence source digest does not match the run manifest."
      )
    }
    digest[declared(supplied)] <- supplied[declared(supplied)]
  }

  status <- track$status
  unresolved <- status == "unresolved"
  cells$location[unresolved] <- NA_real_
  cells$feature_id[unresolved] <- NA_character_

  out <- tibble::tibble(
    run_id = manifest$run_id,
    method_id = manifest$method_id,
    method_revision = manifest$method_revision,
    analyte_id = track_id,
    assignment_revision = cells$assignment_revision,
    source_id = manifest$source_id,
    status = status,
    time_unit = manifest$time_unit,
    location = cells$location,
    feature_id = cells$feature_id,
    record_level = cells$record_level,
    analyte_label = cells$analyte_label,
    reference_analyte_id = cells$reference_analyte_id,
    observation_type = hit$observation_type,
    assignment_status = cells$assignment_status,
    detection_status = cells$detection_status,
    conflict_flag = hit$conflict_flag,
    correspondence_revision = revision,
    correspondence_feature_id = hit$feature_id,
    source_sha256 = digest
  )
  .retention_observations(out)
}

# One track across runs: its matrix cells, the observation behind each cell, and
# whether that observation can be used.
.correspondence_track <- function(correspondence, track_id, run_id) {
  rlang::local_error_call(rlang::caller_env())
  cells <- .retention_cells(correspondence, track_id, run_id)
  assignments <- correspondence$assignments
  key <- c("run_id", "feature_id")
  index <- vctrs::vec_match(cells[key], assignments[key])
  # Missing cells deliberately index an all-NA assignment row.
  hit <- assignments[index, , drop = FALSE]

  # Repeating an unassignment records no previous track. Look up the
  # last actual removal for each feature that is still unassigned.
  history <- correspondence$history
  removal <- history$action == "unassign" & !is.na(history$previous_track_id)
  removed <- history[removal, ]
  removed <- removed[!duplicated(removed[key], fromLast = TRUE), ]
  current <- assignments[vctrs::vec_match(removed[key], assignments[key]), ]
  active <- removed$previous_track_id == track_id &
    current$assignment_status == "unresolved_manual"
  manual <- is.na(index) & cells$run_id %in% removed$run_id[active]
  cells$assignment_status[manual] <- "unresolved_manual"

  conflict <- !is.na(hit$conflict_flag) & nzchar(trimws(hit$conflict_flag))
  status <- rep("missing", nrow(cells))
  status[cells$detection_status == "detected"] <- "observed"
  unresolved <- manual |
    conflict |
    cells$detection_status == "unresolved_ambiguous"
  status[unresolved] <- "unresolved"
  list(cells = cells, hit = hit, status = status)
}

.retention_manifest <- function(runs) {
  rlang::local_error_call(rlang::caller_env())
  required <- c(
    "run_id",
    "method_id",
    "method_revision",
    "source_id",
    "time_unit"
  )
  if (anyDuplicated(names(runs)) || !all(required %in% names(runs))) {
    cli::cli_abort(
      "Supply unique manifest columns including {.field {required}}."
    )
  }
  manifest <- tibble::as_tibble(runs)
  for (field in intersect(c(required, "source_sha256"), names(manifest))) {
    x <- manifest[[field]]
    if (!is.character(x) || !is.null(dim(x))) {
      cli::cli_abort("Manifest {.field {field}} must be a character vector.")
    }
    if (field != "source_sha256" && (anyNA(x) || !all(nzchar(trimws(x))))) {
      cli::cli_abort("Manifest {.field {field}} must be non-empty.")
    }
  }
  if (anyDuplicated(manifest$run_id) || any(manifest$time_unit != "min")) {
    cli::cli_abort(
      'Supply one row per run and set {.field time_unit} to "min".'
    )
  }
  manifest
}

.retention_cells <- function(correspondence, track_id, run_id) {
  rlang::local_error_call(rlang::caller_env())
  assignments <- correspondence$assignments
  tracks <- correspondence$tracks
  if (!setequal(run_id, assignments$run_id)) {
    cli::cli_abort("Manifest runs must match the correspondence runs exactly.")
  }
  track <- tracks[tracks$track_id %in% track_id, , drop = FALSE]
  if (nrow(track) != 1L) {
    cli::cli_abort("Track {.val {track_id}} was not found in correspondence.")
  }
  revision <- correspondence$method$assignment_revision
  selected <- assignments$track_id %in% track_id
  if (
    !identical(track$assignment_revision, revision) ||
      anyDuplicated(assignments$run_id[selected]) ||
      anyDuplicated(assignments[c("run_id", "feature_id")])
  ) {
    cli::cli_abort(
      "The correspondence track is stale or has duplicate assignments."
    )
  }

  # Replay the selected grid from the active graph. A revision label alone
  # cannot detect a cached time or detection status from an older analysis.
  expected <- .build_correspondence_matrix(
    assignments,
    track,
    correspondence$edges,
    run_id,
    revision
  )
  matrix <- correspondence$matrix
  cells <- matrix[matrix$track_id %in% track_id, , drop = FALSE]
  if (nrow(cells) != length(run_id) || !setequal(cells$run_id, run_id)) {
    cli::cli_abort("The selected track must have one matrix cell per run.")
  }
  cells <- cells[match(run_id, cells$run_id), , drop = FALSE]
  if (!identical(cells, expected)) {
    cli::cli_abort(
      "The correspondence matrix is stale for its active revision."
    )
  }
  cells
}
