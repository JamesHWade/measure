# ==============================================================================
# Cross-Run Peak, Component & Analyte Correspondence Graph
#
# Tracks known and unknown analytes across chromatography/MS runs with explicit
# multi-modal evidence (retention time / predicted retention, peak width,
# UV/DAD spectra, polarity-specific MS spectra), conflict/split/merge/bridge
# detection, separate reference-standard matching, and non-destructive
# versioned assignment revisions.
# ==============================================================================

#' Track features and analytes across runs with explicit correspondence evidence
#'
#' `measure_correspondence()` links observed peaks, deconvolved components, or
#' ion features across multiple runs using explicit, recorded similarity
#' evidence (retention time or predicted retention time, peak width, UV/DAD
#' spectra, and polarity-specific MS spectra).
#'
#' Similarity scores are heuristic matching metrics, not calibrated
#' probabilities of chemical identity. Observed peaks, deconvolved components,
#' ion features, putative analytes, and chemically confirmed compounds remain
#' distinct `record_level` states, and unknown components are tracked as
#' first-class objects (`track_id`).
#'
#' Ambiguous competitions, same-run transitive bridges, split/merge candidates,
#' and polarity or method incompatibilities are explicitly represented rather
#' than silently forced into a single track. Reference-standard matches are
#' computed and stored separately from automatic cross-run clustering.
#'
#' @param observations Data frame with required columns:
#'   - `run_id`: Non-empty character run or injection identifier.
#'   - `feature_id`: Non-empty character feature identifier (unique within each
#'     `run_id`).
#'   - `location`: Finite numeric retention time (or axis coordinate).
#'   Optional columns:
#'   - `predicted_location`: Finite numeric retention coordinate projected onto
#'     a common reference retention axis or method (used for cross-method
#'     matching when available on both observations).
#'   - `width`: Positive numeric peak width.
#'   - `area`, `height`: Numeric peak metrics (carried into tracks and the
#'     analyte-by-run matrix; area changes are never treated as proof of a
#'     different compound).
#'   - `uv_spectrum`: List-column of numeric vectors (same-length spectral
#'     profiles) or `measure_tbl`/data frames with `location` and `value`.
#'   - `ms_spectrum`: List-column of data frames with numeric `mz` and
#'     `intensity` columns.
#'   - `polarity`: Character polarity declaration (e.g., `"positive"`,
#'     `"negative"`, or `NA`). Opposite polarities are never matched.
#'   - `record_level`: One of `"observed_peak"` (default),
#'     `"deconvolved_component"`, `"ion_feature"`, `"putative_analyte"`, or
#'     `"confirmed_compound"`.
#'   - `method_id`, `detector_id`, `source_id`, `source_sha256`: Optional
#'     compatibility and provenance metadata.
#' @param reference_standards Optional data frame of reference standards kept
#'   strictly separate from automatic cross-run tracking. Required columns:
#'   `analyte_id`, `location`; optional columns: `analyte_name`, `uv_spectrum`,
#'   `ms_spectrum`, `polarity`, `method_id`, `rt_tolerance`.
#' @param rt_sigma Positive finite Gaussian scale for retention similarity
#'   `exp(-0.5 * (diff / rt_sigma)^2)`. Default `0.25`.
#' @param rt_max_diff Positive numeric hard gate on retention-time difference
#'   (default `Inf`, allowing spectral evidence to resolve elution-order swaps).
#' @param rt_weight Non-negative finite weight for retention similarity.
#'   Default `1.0`.
#' @param width_weight Non-negative finite weight for peak-width similarity
#'   (`1 - |w1 - w2| / max(w1, w2)`). Default `0.0`.
#' @param uv_weight Optional non-negative finite weight for UV/DAD spectral
#'   cosine similarity. Defaults to `2.0` when `uv_spectrum` is supplied, else
#'   `0.0`.
#' @param ms_weight Optional non-negative finite weight for polarity-matched MS
#'   spectral cosine similarity. Defaults to `2.0` when `ms_spectrum` is
#'   supplied, else `0.0`.
#' @param min_uv_cosine Optional hard minimum UV cosine similarity in `[0, 1]`
#'   required when both observations have UV spectra.
#' @param min_ms_cosine Optional hard minimum MS cosine similarity in `[0, 1]`
#'   required when both observations have MS spectra.
#' @param mz_tol Positive finite `m/z` matching tolerance for MS cosine
#'   similarity. Positive finite intensities are normalized by each spectrum's
#'   maximum, then candidate centroids within this tolerance are paired
#'   greedily one-to-one by descending normalized-intensity product, followed
#'   by increasing absolute `m/z` difference. Ties use centroid positions
#'   sorted by increasing `m/z` then decreasing intensity. The spectrum whose
#'   ordered (m/z, normalized intensity) pairs come first lexicographically
#'   supplies the first tie-break position. Default `0.05`.
#' @param min_similarity Minimum combined similarity in `(0, 1]` required to
#'   propose a correspondence edge. Default `0.65`.
#' @param ambiguity_margin Non-negative margin in `[0, 1]`. When a runner-up
#'   candidate in the same target run (or a same-run transitive bridge) falls
#'   within `ambiguity_margin` of the best score, the link is marked ambiguous
#'   rather than guessed. Default `0.05`.
#' @param cross_method_policy Compatibility policy when two observations have
#'   different non-missing `method_id` values: `"require_evidence"` (default:
#'   require shared spectral evidence or `predicted_location`), `"allow"`, or
#'   `"disallow"`.
#' @param assignment_revision Non-empty character identifier for this
#'   correspondence revision. Default `"corr-v1"`.
#'
#' @return A `measure_correspondence` S3 object with components:
#'   - `assignments`: One row per observation with `track_id` (`NA` if
#'     unresolved), `assignment_status`, `record_level`, `analyte_label`,
#'     `reference_analyte_id`, `n_alternatives`, `conflict_flag`, and
#'     `assignment_revision`.
#'   - `tracks`: One row per track summarizing `n_runs`, `mean_location`,
#'     `sd_location`, `analyte_label`, `is_unknown`, `record_level`,
#'     `reference_analyte_id`, and `assignment_revision`.
#'   - `edges`: Candidate inter-run correspondence edges with component
#'     similarities (`rt_sim`, `width_sim`, `uv_cosine`, `ms_cosine`),
#'     combined `similarity`, `edge_status`, and `evidence_note`.
#'   - `matrix`: Complete analyte-by-run table (`track_id` x `run_id`) with
#'     `detection_status` (`"detected"` or `"missing"`), `feature_id`,
#'     `location`, `area`, `assignment_status`, and `n_alternatives`.
#'   - `reference_matches`: Separate reference-standard matching evidence table.
#'   - `history`: Non-destructive audit log of revision actions (empty on
#'     initial creation; populated by [measure_correspondence_revise()]).
#'   - `method`: Named list of exact similarity weights, thresholds,
#'     compatibility rules, and revision metadata.
#'
#' @seealso [measure_correspondence_revise()],
#'   [measure_correspondence_quantify()], [measure_correspondence_peaks()],
#'   [measure_batch_integrals()]
#'
#' @examples
#' # Two runs with an elution-order swap resolved by UV spectra and one missing peak
#' s_a <- c(0.1, 0.9, 0.4, 0.1)
#' s_b <- c(0.1, 0.2, 0.9, 0.5)
#' s_c <- c(0.8, 0.3, 0.1, 0.1)
#' obs <- tibble::tibble(
#'   run_id = c("R1", "R1", "R1", "R2", "R2"),
#'   feature_id = c("F1", "F2", "F3", "F1", "F2"),
#'   location = c(4.0, 5.2, 7.0, 5.3, 4.1),
#'   area = c(100, 200, 150, 95, 210),
#'   uv_spectrum = list(s_a, s_b, s_c, s_a, s_b)
#' )
#' corr <- measure_correspondence(obs, rt_sigma = 2.0, min_uv_cosine = 0.95)
#' corr
#' tidy(corr, type = "matrix")
#'
#' @export
measure_correspondence <- function(
  observations,
  reference_standards = NULL,
  rt_sigma = 0.25,
  rt_max_diff = Inf,
  rt_weight = 1.0,
  width_weight = 0.0,
  uv_weight = NULL,
  ms_weight = NULL,
  min_uv_cosine = NULL,
  min_ms_cosine = NULL,
  mz_tol = 0.05,
  min_similarity = 0.65,
  ambiguity_margin = 0.05,
  cross_method_policy = c("require_evidence", "allow", "disallow"),
  assignment_revision = "corr-v1"
) {
  cross_method_policy <- rlang::arg_match(cross_method_policy)
  obs <- .validate_correspondence_observations(observations)
  params <- .validate_correspondence_params(
    obs = obs,
    rt_sigma = rt_sigma,
    rt_max_diff = rt_max_diff,
    rt_weight = rt_weight,
    width_weight = width_weight,
    uv_weight = uv_weight,
    ms_weight = ms_weight,
    min_uv_cosine = min_uv_cosine,
    min_ms_cosine = min_ms_cosine,
    mz_tol = mz_tol,
    min_similarity = min_similarity,
    ambiguity_margin = ambiguity_margin,
    cross_method_policy = cross_method_policy,
    assignment_revision = assignment_revision
  )

  n_obs <- nrow(obs)

  # 1. Score all inter-run observation pairs with explicit compatibility rules
  edges <- .build_correspondence_edges(obs, params)

  # 2. Identify mutual best-match edges, ambiguous competitions, and split/merge alternatives
  edge_eval <- .evaluate_correspondence_edges(obs, edges, params)
  edges <- edge_eval$edges
  ambiguous_nodes <- edge_eval$ambiguous_nodes
  conflict_flags <- edge_eval$conflict_flags
  n_alternatives <- edge_eval$n_alternatives

  # 3. Form connected components from unambiguous mutual edges with same-run,
  # polarity, and method-compatibility guards
  cluster_res <- .cluster_mutual_edges(
    obs = obs,
    edges = edges,
    ambiguous_nodes = ambiguous_nodes,
    conflict_flags = conflict_flags,
    params = params
  )
  edges <- cluster_res$edges
  track_id <- cluster_res$track_id
  assignment_status <- cluster_res$assignment_status
  conflict_flags <- cluster_res$conflict_flags

  # 4. Evaluate optional reference standards separately from automatic clustering
  ref_res <- .match_reference_standards(
    obs = obs,
    track_id = track_id,
    reference_standards = reference_standards,
    params = params
  )

  # Assemble assignments, tracks, and analyte-by-run matrix
  assignments <- .assemble_correspondence_assignments(
    obs = obs,
    track_id = track_id,
    assignment_status = assignment_status,
    conflict_flags = conflict_flags,
    n_alternatives = n_alternatives,
    ref_track_map = ref_res$track_map,
    assignment_revision = assignment_revision
  )
  tracks <- .summarize_correspondence_tracks(assignments, assignment_revision)
  matrix_tbl <- .build_correspondence_matrix(
    assignments = assignments,
    tracks = tracks,
    edges = edges,
    all_runs = unique(obs$run_id),
    assignment_revision = assignment_revision
  )

  method_info <- list(
    assignment_revision = assignment_revision,
    similarity_definition = "weighted_normalized_heuristic",
    is_calibrated_probability = FALSE,
    rt_sigma = params$rt_sigma,
    rt_max_diff = params$rt_max_diff,
    rt_weight = params$rt_weight,
    width_weight = params$width_weight,
    uv_weight = params$uv_weight,
    ms_weight = params$ms_weight,
    min_uv_cosine = params$min_uv_cosine,
    min_ms_cosine = params$min_ms_cosine,
    mz_tol = params$mz_tol,
    ms_matching_policy = paste(
      "positive finite intensities normalized by per-spectrum maximum,",
      "greedy one-to-one pairing by descending product, then m/z difference,",
      "then canonical centroid ordering"
    ),
    min_similarity = params$min_similarity,
    ambiguity_margin = params$ambiguity_margin,
    cross_method_policy = params$cross_method_policy,
    n_runs = length(unique(obs$run_id)),
    n_observations = n_obs
  )

  history_tbl <- tibble::tibble(
    revision = character(),
    parent_revision = character(),
    previous_assignment_revision = character(),
    action = character(),
    run_id = character(),
    feature_id = character(),
    previous_track_id = character(),
    new_track_id = character(),
    previous_analyte_label = character(),
    new_analyte_label = character(),
    previous_reference_analyte_id = character(),
    new_reference_analyte_id = character(),
    previous_status = character(),
    new_status = character(),
    previous_record_level = character(),
    new_record_level = character(),
    previous_conflict_flag = character(),
    new_conflict_flag = character(),
    reason = character()
  )

  structure(
    list(
      assignments = assignments,
      tracks = tracks,
      edges = edges,
      matrix = matrix_tbl,
      reference_matches = ref_res$matches,
      history = history_tbl,
      method = method_info
    ),
    class = c("measure_correspondence", "list")
  )
}

#' Revise a correspondence graph under a new assignment revision
#'
#' `measure_correspondence_revise()` applies curated assignments, chemical
#' confirmations, track splits, track merges, or unassignments without mutating
#' or erasing prior revisions. Every changed observation is logged in
#' `history` alongside `revision`, `parent_revision`, `action`, and `reason`.
#'
#' @param correspondence A `measure_correspondence` object from
#'   [measure_correspondence()].
#' @param action Revision operation:
#'   - `"assign"`: Assign specified `(run_id, feature_id)` observation(s) to
#'     `track_id` (enforcing at most one feature per `run_id` in the track).
#'   - `"confirm"`: Annotate `track_id` with `analyte_label` and update
#'     `record_level` (defaults to `"confirmed_compound"`).
#'   - `"split"`: Move specified `(run_id, feature_id)` observation(s) out of
#'     `track_id` into `target_track_id` (auto-generated when `NULL`).
#'   - `"merge"`: Merge `track_id` into `target_track_id` (errors if both tracks
#'     already contain a feature from the same `run_id`).
#'   - `"unassign"`: Set specified `(run_id, feature_id)` observation(s) to
#'     `track_id = NA_character_` and `assignment_status = "unresolved_manual"`.
#' @param revision Single non-empty string naming the new revision (must differ
#'   from the current `assignment_revision`).
#' @param run_ids Character vector of run IDs identifying target observations
#'   for `"assign"`, `"split"`, and `"unassign"`.
#' @param feature_ids Character vector of feature IDs paired with `run_ids`.
#' @param track_id Track ID operated on (required for `"assign"`, `"confirm"`,
#'   `"split"`, `"merge"`).
#' @param target_track_id Destination track ID for `"merge"` (required) or
#'   `"split"` (optional; auto-generated when `NULL`).
#' @param analyte_label Optional human-readable analyte label for `"confirm"`
#'   (or `"split"`).
#' @param record_level Optional `record_level` value (`"observed_peak"`,
#'   `"deconvolved_component"`, `"ion_feature"`, `"putative_analyte"`, or
#'   `"confirmed_compound"`). Defaults to `"confirmed_compound"` for `"confirm"`.
#' @param reason Optional single string explaining why the revision was made.
#'
#' @return Updated `measure_correspondence` object with incremented
#'   `assignment_revision`, rebuilt `tracks` and `matrix`, and appended
#'   `history`.
#'
#' @seealso [measure_correspondence()]
#'
#' @export
measure_correspondence_revise <- function(
  correspondence,
  action = c("assign", "confirm", "split", "merge", "unassign"),
  revision,
  run_ids = NULL,
  feature_ids = NULL,
  track_id = NULL,
  target_track_id = NULL,
  analyte_label = NULL,
  record_level = NULL,
  reason = NULL
) {
  if (!is_measure_correspondence(correspondence)) {
    cli::cli_abort(
      "{.arg correspondence} must be a {.cls measure_correspondence} object."
    )
  }
  action <- rlang::arg_match(action)
  rlang::check_string(revision, allow_empty = FALSE)
  if (!nzchar(trimws(revision))) {
    cli::cli_abort("{.arg revision} must be a single non-empty string.")
  }
  parent_rev <- correspondence$method$assignment_revision
  used_revs <- unique(stats::na.omit(c(
    parent_rev,
    correspondence$history$revision,
    correspondence$history$parent_revision,
    correspondence$assignments$assignment_revision
  )))
  if (revision %in% used_revs) {
    cli::cli_abort(
      "{.arg revision} ({.val {revision}}) has already been used in this correspondence history."
    )
  }
  rlang::check_string(reason, allow_empty = FALSE, allow_null = TRUE)

  valid_levels <- c(
    "observed_peak",
    "deconvolved_component",
    "ion_feature",
    "putative_analyte",
    "confirmed_compound"
  )
  if (!is.null(record_level)) {
    record_level <- rlang::arg_match(record_level, valid_levels)
  }

  asg <- correspondence$assignments
  prev_asg <- asg
  affected_idx <- integer()

  match_obs_pairs <- function(r_ids, f_ids) {
    if (
      is.null(r_ids) ||
        is.null(f_ids) ||
        !is.character(r_ids) ||
        !is.character(f_ids) ||
        length(r_ids) == 0L ||
        length(r_ids) != length(f_ids)
    ) {
      cli::cli_abort(
        "{.arg run_ids} and {.arg feature_ids} must be non-empty character vectors of equal length."
      )
    }
    idx <- vapply(
      seq_along(r_ids),
      function(k) {
        hit <- which(asg$run_id == r_ids[[k]] & asg$feature_id == f_ids[[k]])
        if (length(hit) == 1L) hit else NA_integer_
      },
      integer(1)
    )
    if (anyNA(idx)) {
      bad_pos <- which(is.na(idx))
      missing_desc <- sprintf("(%s, %s)", r_ids[bad_pos], f_ids[bad_pos])
      cli::cli_abort(
        "Observation{?s} not found in correspondence: {.val {missing_desc}}."
      )
    }
    unique(idx)
  }

  restore_obs_type <- function(indices) {
    if ("observation_type" %in% names(asg)) {
      asg$observation_type[indices]
    } else {
      rep("observed_peak", length(indices))
    }
  }

  if (action == "assign") {
    rlang::check_string(track_id, allow_empty = FALSE)
    affected_idx <- match_obs_pairs(run_ids, feature_ids)
    existing_runs <- asg$run_id[
      !is.na(asg$track_id) &
        asg$track_id == track_id &
        !(seq_len(nrow(asg)) %in% affected_idx)
    ]
    new_runs <- asg$run_id[affected_idx]
    if (anyDuplicated(c(existing_runs, new_runs))) {
      dup_r <- c(existing_runs, new_runs)[duplicated(c(
        existing_runs,
        new_runs
      ))][[1L]]
      cli::cli_abort(
        "Cannot assign multiple features from run {.val {dup_r}} to track {.val {track_id}}."
      )
    }
    asg$track_id[affected_idx] <- track_id
    asg$assignment_status[affected_idx] <- "curated_assigned"
    asg$conflict_flag[affected_idx] <- NA_character_
    # Read destination metadata from all pre-existing destination members so
    # assigning a track's own member(s) preserves its existing metadata.
    dest_all_idx <- which(
      !is.na(prev_asg$track_id) & prev_asg$track_id == track_id
    )
    if (length(dest_all_idx) > 0L) {
      dest_refs <- unique(
        prev_asg$reference_analyte_id[dest_all_idx][
          !is.na(prev_asg$reference_analyte_id[dest_all_idx])
        ]
      )
      dest_ref_id <- if (length(dest_refs) == 1L) {
        dest_refs[[1L]]
      } else {
        NA_character_
      }
      asg$reference_analyte_id[affected_idx] <- dest_ref_id
      if (!is.null(analyte_label)) {
        asg$analyte_label[affected_idx] <- analyte_label
      } else {
        asg$analyte_label[affected_idx] <- prev_asg$analyte_label[
          dest_all_idx
        ][[1L]]
      }
    } else {
      asg$reference_analyte_id[affected_idx] <- NA_character_
      asg$analyte_label[affected_idx] <- analyte_label %||% track_id
    }
    if (!is.null(record_level)) {
      asg$record_level[affected_idx] <- record_level
    } else if (
      all(is.na(asg$reference_analyte_id[affected_idx])) &&
        any(asg$record_level[affected_idx] == "putative_analyte")
    ) {
      put_idx <- affected_idx[
        asg$record_level[affected_idx] == "putative_analyte"
      ]
      asg$record_level[put_idx] <- restore_obs_type(put_idx)
    }
  } else if (action == "confirm") {
    rlang::check_string(track_id, allow_empty = FALSE)
    rlang::check_string(analyte_label, allow_empty = FALSE)
    affected_idx <- which(!is.na(asg$track_id) & asg$track_id == track_id)
    if (length(affected_idx) == 0L) {
      cli::cli_abort("Track {.val {track_id}} was not found in correspondence.")
    }
    new_lvl <- record_level %||% "confirmed_compound"
    asg$analyte_label[affected_idx] <- analyte_label
    asg$record_level[affected_idx] <- new_lvl
    asg$assignment_status[affected_idx] <- "curated_confirmed"
  } else if (action == "split") {
    rlang::check_string(track_id, allow_empty = FALSE)
    affected_idx <- match_obs_pairs(run_ids, feature_ids)
    not_in_track <- is.na(asg$track_id[affected_idx]) |
      asg$track_id[affected_idx] != track_id
    if (any(not_in_track)) {
      cli::cli_abort(
        "All observations to split must currently belong to track {.val {track_id}}."
      )
    }
    if (is.null(target_track_id)) {
      reserved_tracks <- unique(stats::na.omit(c(
        asg$track_id,
        correspondence$history$previous_track_id,
        correspondence$history$new_track_id
      )))
      next_num <- length(reserved_tracks) + 1L
      target_track_id <- sprintf("TRK-%03d", next_num)
      while (target_track_id %in% reserved_tracks) {
        next_num <- next_num + 1L
        target_track_id <- sprintf("TRK-%03d", next_num)
      }
    } else {
      rlang::check_string(target_track_id, allow_empty = FALSE)
      if (identical(target_track_id, track_id)) {
        cli::cli_abort(
          "{.arg target_track_id} must differ from source {.arg track_id} ({.val {track_id}})."
        )
      }
    }
    dest_existing_idx <- which(
      !is.na(asg$track_id) &
        asg$track_id == target_track_id &
        !(seq_len(nrow(asg)) %in% affected_idx)
    )
    split_runs <- c(asg$run_id[dest_existing_idx], asg$run_id[affected_idx])
    if (anyDuplicated(split_runs)) {
      dup_r <- split_runs[duplicated(split_runs)][[1L]]
      cli::cli_abort(
        "Cannot split into {.val {target_track_id}}: run {.val {dup_r}} already has a feature in the destination track."
      )
    }
    asg$track_id[affected_idx] <- target_track_id
    if (length(dest_existing_idx) > 0L) {
      dest_refs <- unique(
        prev_asg$reference_analyte_id[dest_existing_idx][
          !is.na(prev_asg$reference_analyte_id[dest_existing_idx])
        ]
      )
      asg$reference_analyte_id[affected_idx] <- if (length(dest_refs) == 1L) {
        dest_refs[[1L]]
      } else {
        NA_character_
      }
      asg$analyte_label[affected_idx] <- analyte_label %||%
        prev_asg$analyte_label[dest_existing_idx][[1L]]
    } else {
      asg$reference_analyte_id[affected_idx] <- NA_character_
      asg$analyte_label[affected_idx] <- analyte_label %||% target_track_id
    }
    asg$assignment_status[affected_idx] <- "curated_split"
    asg$conflict_flag[affected_idx] <- NA_character_
    if (!is.null(record_level)) {
      asg$record_level[affected_idx] <- record_level
    } else if (
      all(is.na(asg$reference_analyte_id[affected_idx])) &&
        any(asg$record_level[affected_idx] == "putative_analyte")
    ) {
      put_idx <- affected_idx[
        asg$record_level[affected_idx] == "putative_analyte"
      ]
      asg$record_level[put_idx] <- restore_obs_type(put_idx)
    }
  } else if (action == "merge") {
    rlang::check_string(track_id, allow_empty = FALSE)
    rlang::check_string(target_track_id, allow_empty = FALSE)
    if (identical(track_id, target_track_id)) {
      cli::cli_abort(
        "{.arg track_id} and {.arg target_track_id} must be distinct."
      )
    }
    affected_idx <- which(!is.na(asg$track_id) & asg$track_id == track_id)
    target_idx <- which(!is.na(asg$track_id) & asg$track_id == target_track_id)
    if (length(affected_idx) == 0L) {
      cli::cli_abort("Track {.val {track_id}} was not found in correspondence.")
    }
    if (length(target_idx) == 0L) {
      cli::cli_abort(
        "Target track {.val {target_track_id}} was not found in correspondence."
      )
    }
    overlap_runs <- intersect(asg$run_id[affected_idx], asg$run_id[target_idx])
    if (length(overlap_runs) > 0L) {
      cli::cli_abort(
        "Cannot merge {.val {track_id}} into {.val {target_track_id}}: both contain feature(s) in run{?s} {.val {overlap_runs}}."
      )
    }
    target_label <- asg$analyte_label[target_idx][[1L]]
    target_refs <- unique(
      prev_asg$reference_analyte_id[target_idx][
        !is.na(prev_asg$reference_analyte_id[target_idx])
      ]
    )
    asg$track_id[affected_idx] <- target_track_id
    asg$reference_analyte_id[affected_idx] <- if (length(target_refs) == 1L) {
      target_refs[[1L]]
    } else {
      NA_character_
    }
    asg$analyte_label[affected_idx] <- analyte_label %||% target_label
    asg$assignment_status[affected_idx] <- "curated_merged"
    asg$conflict_flag[affected_idx] <- NA_character_
    if (!is.null(record_level)) {
      asg$record_level[affected_idx] <- record_level
    } else if (
      all(is.na(asg$reference_analyte_id[affected_idx])) &&
        any(asg$record_level[affected_idx] == "putative_analyte")
    ) {
      put_idx <- affected_idx[
        asg$record_level[affected_idx] == "putative_analyte"
      ]
      asg$record_level[put_idx] <- restore_obs_type(put_idx)
    }
  } else {
    # unassign
    affected_idx <- match_obs_pairs(run_ids, feature_ids)
    asg$track_id[affected_idx] <- NA_character_
    asg$analyte_label[affected_idx] <- NA_character_
    asg$reference_analyte_id[affected_idx] <- NA_character_
    asg$assignment_status[affected_idx] <- "unresolved_manual"
    if (!is.null(record_level)) {
      asg$record_level[affected_idx] <- record_level
    } else if (any(asg$record_level[affected_idx] == "putative_analyte")) {
      put_idx <- affected_idx[
        asg$record_level[affected_idx] == "putative_analyte"
      ]
      asg$record_level[put_idx] <- restore_obs_type(put_idx)
    }
  }

  asg$assignment_revision[affected_idx] <- revision

  new_history <- tibble::tibble(
    revision = rep(revision, length(affected_idx)),
    parent_revision = rep(parent_rev, length(affected_idx)),
    previous_assignment_revision = prev_asg$assignment_revision[affected_idx],
    action = rep(action, length(affected_idx)),
    run_id = asg$run_id[affected_idx],
    feature_id = asg$feature_id[affected_idx],
    previous_track_id = prev_asg$track_id[affected_idx],
    new_track_id = asg$track_id[affected_idx],
    previous_analyte_label = prev_asg$analyte_label[affected_idx],
    new_analyte_label = asg$analyte_label[affected_idx],
    previous_reference_analyte_id = prev_asg$reference_analyte_id[affected_idx],
    new_reference_analyte_id = asg$reference_analyte_id[affected_idx],
    previous_status = prev_asg$assignment_status[affected_idx],
    new_status = asg$assignment_status[affected_idx],
    previous_record_level = prev_asg$record_level[affected_idx],
    new_record_level = asg$record_level[affected_idx],
    previous_conflict_flag = prev_asg$conflict_flag[affected_idx],
    new_conflict_flag = asg$conflict_flag[affected_idx],
    reason = rep(reason %||% NA_character_, length(affected_idx))
  )

  out <- correspondence
  out$assignments <- asg
  out$tracks <- .summarize_correspondence_tracks(asg, revision)

  # Reconcile reference_matches so removed tracks or cleared references are
  # marked superseded rather than remaining active selections.
  ref_m <- correspondence$reference_matches
  if (nrow(ref_m) > 0L) {
    active_tracks <- out$tracks$track_id
    for (r_i in seq_len(nrow(ref_m))) {
      if (!isTRUE(ref_m$selected[[r_i]])) {
        next
      }
      r_tid <- ref_m$track_id[[r_i]]
      if (!(r_tid %in% active_tracks)) {
        ref_m$selected[[r_i]] <- FALSE
        ref_m$superseded[[r_i]] <- TRUE
        ref_m$selection_reason[[r_i]] <- paste0("superseded_in_", revision)
      } else {
        cur_ref <- out$tracks$reference_analyte_id[
          out$tracks$track_id == r_tid
        ][[1L]]
        if (is.na(cur_ref) || !identical(cur_ref, ref_m$analyte_id[[r_i]])) {
          ref_m$selected[[r_i]] <- FALSE
          ref_m$superseded[[r_i]] <- TRUE
          ref_m$selection_reason[[r_i]] <- paste0("superseded_in_", revision)
        }
      }
    }
  }
  out$reference_matches <- ref_m

  out$matrix <- .build_correspondence_matrix(
    assignments = asg,
    tracks = out$tracks,
    edges = out$edges,
    all_runs = unique(asg$run_id),
    assignment_revision = revision
  )
  out$history <- dplyr::bind_rows(correspondence$history, new_history)
  out$method$assignment_revision <- revision
  out
}

#' Test whether an object is a correspondence result
#'
#' @param x Object to test.
#'
#' @return `TRUE` if `x` inherits from `measure_correspondence`; otherwise
#'   `FALSE`.
#'
#' @export
is_measure_correspondence <- function(x) {
  inherits(x, "measure_correspondence")
}

#' @rdname measure_correspondence
#' @param x A `measure_correspondence` object.
#' @param ... Additional arguments (unused).
#' @export
print.measure_correspondence <- function(x, ...) {
  m <- x$method
  n_unresolved <- sum(is.na(x$assignments$track_id))
  n_confirmed <- sum(x$tracks$record_level == "confirmed_compound")
  cat("<measure_correspondence>\n")
  cat(
    "  Revision: ",
    m$assignment_revision,
    " (runs = ",
    m$n_runs,
    ", observations = ",
    m$n_observations,
    ")\n",
    sep = ""
  )
  cat(
    "  Tracks: ",
    nrow(x$tracks),
    " (confirmed = ",
    n_confirmed,
    ", unresolved observations = ",
    n_unresolved,
    ")\n",
    sep = ""
  )
  cat(
    "  Evidence weights: rt=",
    format(m$rt_weight, digits = 4),
    ", width=",
    format(m$width_weight, digits = 4),
    ", uv=",
    format(m$uv_weight, digits = 4),
    ", ms=",
    format(m$ms_weight, digits = 4),
    " (min_sim=",
    format(m$min_similarity, digits = 4),
    ")\n",
    sep = ""
  )
  if (nrow(x$reference_matches) > 0L) {
    active_sel <- x$reference_matches$selected &
      !(x$reference_matches$superseded %in% TRUE)
    cat(
      "  Reference matches: ",
      sum(active_sel),
      " selected (",
      nrow(x$reference_matches),
      " candidates)\n",
      sep = ""
    )
  }
  if (nrow(x$history) > 0L) {
    cat(
      "  Revision history: ",
      nrow(x$history),
      " logged change(s)\n",
      sep = ""
    )
  }
  invisible(x)
}

#' @rdname measure_correspondence
#' @param object A `measure_correspondence` object.
#' @export
summary.measure_correspondence <- function(object, ...) {
  object$tracks
}

#' @rdname measure_correspondence
#' @param type Table to extract: `"assignments"` (default), `"tracks"`,
#'   `"edges"`, `"matrix"`, `"reference_matches"`, or `"history"`.
#' @importFrom generics tidy
#' @export
tidy.measure_correspondence <- function(
  x,
  type = c(
    "assignments",
    "tracks",
    "edges",
    "matrix",
    "reference_matches",
    "history"
  ),
  ...
) {
  type <- rlang::arg_match(type)
  x[[type]]
}

# ==============================================================================
# Internal validation, similarity, graph clustering & reference matching helpers
# ==============================================================================

.validate_correspondence_observations <- function(
  observations,
  call = rlang::caller_env()
) {
  rlang::check_data_frame(observations, call = call)
  req <- c("run_id", "feature_id", "location")
  missing_cols <- setdiff(req, names(observations))
  if (length(missing_cols) > 0L) {
    cli::cli_abort(
      "{.arg observations} is missing required column{?s}: {.field {missing_cols}}.",
      call = call
    )
  }
  if (nrow(observations) == 0L) {
    cli::cli_abort(
      "{.arg observations} must contain at least one row.",
      call = call
    )
  }

  run_id <- observations$run_id
  feature_id <- observations$feature_id
  location <- observations$location

  if (!is.character(run_id) || anyNA(run_id) || !all(nzchar(trimws(run_id)))) {
    cli::cli_abort(
      "{.field observations$run_id} must be non-missing, non-empty character strings.",
      call = call
    )
  }
  if (
    !is.character(feature_id) ||
      anyNA(feature_id) ||
      !all(nzchar(trimws(feature_id)))
  ) {
    cli::cli_abort(
      "{.field observations$feature_id} must be non-missing, non-empty character strings.",
      call = call
    )
  }
  pair_df <- data.frame(
    run_id = run_id,
    feature_id = feature_id,
    stringsAsFactors = FALSE
  )
  dup_pos <- anyDuplicated(pair_df)
  if (dup_pos > 0L) {
    dup_desc <- sprintf("(%s, %s)", run_id[[dup_pos]], feature_id[[dup_pos]])
    cli::cli_abort(
      "Duplicate (run_id, feature_id) pair found in {.arg observations}: {.val {dup_desc}}.",
      call = call
    )
  }
  if (!is.numeric(location) || !all(is.finite(location))) {
    cli::cli_abort(
      "{.field observations$location} must contain finite numeric values.",
      call = call
    )
  }

  n <- nrow(observations)
  valid_levels <- c(
    "observed_peak",
    "deconvolved_component",
    "ion_feature",
    "putative_analyte",
    "confirmed_compound"
  )
  record_level <- if ("record_level" %in% names(observations)) {
    lvl <- as.character(observations$record_level)
    bad_lvl <- setdiff(unique(lvl), valid_levels)
    if (length(bad_lvl) > 0L) {
      cli::cli_abort(
        "Unsupported {.field record_level} value{?s}: {.val {bad_lvl}}.",
        call = call
      )
    }
    lvl
  } else {
    rep("observed_peak", n)
  }

  pred_loc <- if ("predicted_location" %in% names(observations)) {
    as.numeric(observations$predicted_location)
  } else {
    rep(NA_real_, n)
  }

  width <- if ("width" %in% names(observations)) {
    w <- as.numeric(observations$width)
    if (any(!is.na(w) & (!is.finite(w) | w <= 0))) {
      cli::cli_abort(
        "Non-missing {.field observations$width} values must be positive finite numbers.",
        call = call
      )
    }
    w
  } else {
    rep(NA_real_, n)
  }

  area <- if ("area" %in% names(observations)) {
    as.numeric(observations$area)
  } else {
    rep(NA_real_, n)
  }

  height <- if ("height" %in% names(observations)) {
    as.numeric(observations$height)
  } else {
    rep(NA_real_, n)
  }

  polarity <- if ("polarity" %in% names(observations)) {
    pol <- tolower(trimws(as.character(observations$polarity)))
    pol[!nzchar(pol)] <- NA_character_
    pol
  } else {
    rep(NA_character_, n)
  }

  method_id <- if ("method_id" %in% names(observations)) {
    as.character(observations$method_id)
  } else {
    rep(NA_character_, n)
  }

  detector_id <- if ("detector_id" %in% names(observations)) {
    as.character(observations$detector_id)
  } else {
    rep(NA_character_, n)
  }

  source_id <- if ("source_id" %in% names(observations)) {
    as.character(observations$source_id)
  } else {
    rep(NA_character_, n)
  }

  source_sha256 <- if ("source_sha256" %in% names(observations)) {
    as.character(observations$source_sha256)
  } else {
    rep(NA_character_, n)
  }

  uv_spectrum <- if ("uv_spectrum" %in% names(observations)) {
    if (!is.list(observations$uv_spectrum)) {
      cli::cli_abort(
        "{.field observations$uv_spectrum} must be a list-column.",
        call = call
      )
    }
    observations$uv_spectrum
  } else {
    vector("list", n)
  }

  ms_spectrum <- if ("ms_spectrum" %in% names(observations)) {
    if (!is.list(observations$ms_spectrum)) {
      cli::cli_abort(
        "{.field observations$ms_spectrum} must be a list-column.",
        call = call
      )
    }
    observations$ms_spectrum
  } else {
    vector("list", n)
  }

  tibble::tibble(
    run_id = run_id,
    feature_id = feature_id,
    location = as.numeric(location),
    predicted_location = pred_loc,
    width = width,
    area = area,
    height = height,
    record_level = record_level,
    polarity = polarity,
    method_id = method_id,
    detector_id = detector_id,
    source_id = source_id,
    source_sha256 = source_sha256,
    uv_spectrum = uv_spectrum,
    ms_spectrum = ms_spectrum
  )
}

.validate_correspondence_params <- function(
  obs,
  rt_sigma,
  rt_max_diff,
  rt_weight,
  width_weight,
  uv_weight,
  ms_weight,
  min_uv_cosine,
  min_ms_cosine,
  mz_tol,
  min_similarity,
  ambiguity_margin,
  cross_method_policy,
  assignment_revision,
  call = rlang::caller_env()
) {
  rlang::check_number_decimal(rt_sigma, allow_infinite = FALSE, call = call)
  if (rt_sigma <= 0) {
    cli::cli_abort("{.arg rt_sigma} must be positive and finite.", call = call)
  }
  rlang::check_number_decimal(rt_max_diff, allow_infinite = TRUE, call = call)
  if (rt_max_diff <= 0) {
    cli::cli_abort("{.arg rt_max_diff} must be positive.", call = call)
  }
  rlang::check_number_decimal(
    rt_weight,
    min = 0,
    allow_infinite = FALSE,
    call = call
  )
  rlang::check_number_decimal(
    width_weight,
    min = 0,
    allow_infinite = FALSE,
    call = call
  )

  has_uv <- any(vapply(obs$uv_spectrum, function(s) !is.null(s), logical(1)))
  has_ms <- any(vapply(obs$ms_spectrum, function(s) !is.null(s), logical(1)))

  resolved_uv_weight <- uv_weight %||% if (has_uv) 2.0 else 0.0
  resolved_ms_weight <- ms_weight %||% if (has_ms) 2.0 else 0.0

  rlang::check_number_decimal(
    resolved_uv_weight,
    min = 0,
    allow_infinite = FALSE,
    call = call
  )
  rlang::check_number_decimal(
    resolved_ms_weight,
    min = 0,
    allow_infinite = FALSE,
    call = call
  )
  if (rt_weight + width_weight + resolved_uv_weight + resolved_ms_weight <= 0) {
    cli::cli_abort(
      "At least one similarity weight must be strictly positive.",
      call = call
    )
  }

  rlang::check_number_decimal(
    min_uv_cosine,
    min = 0,
    max = 1,
    allow_null = TRUE,
    allow_infinite = FALSE,
    call = call
  )
  rlang::check_number_decimal(
    min_ms_cosine,
    min = 0,
    max = 1,
    allow_null = TRUE,
    allow_infinite = FALSE,
    call = call
  )
  rlang::check_number_decimal(mz_tol, allow_infinite = FALSE, call = call)
  if (mz_tol <= 0) {
    cli::cli_abort("{.arg mz_tol} must be positive and finite.", call = call)
  }
  rlang::check_number_decimal(
    min_similarity,
    min = 0,
    max = 1,
    allow_infinite = FALSE,
    call = call
  )
  if (min_similarity <= 0) {
    cli::cli_abort(
      "{.arg min_similarity} must be in (0, 1].",
      call = call
    )
  }
  rlang::check_number_decimal(
    ambiguity_margin,
    min = 0,
    max = 1,
    allow_infinite = FALSE,
    call = call
  )
  rlang::check_string(assignment_revision, allow_empty = FALSE, call = call)
  if (!nzchar(trimws(assignment_revision))) {
    cli::cli_abort(
      "{.arg assignment_revision} must be a single non-empty string.",
      call = call
    )
  }

  list(
    rt_sigma = as.numeric(rt_sigma),
    rt_max_diff = as.numeric(rt_max_diff),
    rt_weight = as.numeric(rt_weight),
    width_weight = as.numeric(width_weight),
    uv_weight = as.numeric(resolved_uv_weight),
    ms_weight = as.numeric(resolved_ms_weight),
    min_uv_cosine = min_uv_cosine,
    min_ms_cosine = min_ms_cosine,
    mz_tol = as.numeric(mz_tol),
    min_similarity = as.numeric(min_similarity),
    ambiguity_margin = as.numeric(ambiguity_margin),
    cross_method_policy = cross_method_policy,
    assignment_revision = assignment_revision
  )
}

.uv_cosine_similarity <- function(s1, s2) {
  if (is.null(s1) || is.null(s2)) {
    return(NA_real_)
  }
  if (is.data.frame(s1) && is.data.frame(s2)) {
    if (
      !all(c("location", "value") %in% names(s1)) ||
        !all(c("location", "value") %in% names(s2))
    ) {
      return(NA_real_)
    }
    common_lo <- max(
      min(s1$location, na.rm = TRUE),
      min(s2$location, na.rm = TRUE)
    )
    common_hi <- min(
      max(s1$location, na.rm = TRUE),
      max(s2$location, na.rm = TRUE)
    )
    if (
      !is.finite(common_lo) || !is.finite(common_hi) || common_lo >= common_hi
    ) {
      return(NA_real_)
    }
    grid <- sort(unique(c(
      s1$location[s1$location >= common_lo & s1$location <= common_hi],
      s2$location[s2$location >= common_lo & s2$location <= common_hi]
    )))
    if (length(grid) < 2L) {
      return(NA_real_)
    }
    v1 <- stats::approx(s1$location, s1$value, xout = grid)$y
    v2 <- stats::approx(s2$location, s2$value, xout = grid)$y
  } else if (is.numeric(s1) && is.numeric(s2) && length(s1) == length(s2)) {
    v1 <- as.numeric(s1)
    v2 <- as.numeric(s2)
  } else {
    return(NA_real_)
  }

  ok <- is.finite(v1) & is.finite(v2)
  v1 <- v1[ok]
  v2 <- v2[ok]
  if (length(v1) == 0L) {
    return(NA_real_)
  }
  n1 <- sqrt(sum(v1 * v1))
  n2 <- sqrt(sum(v2 * v2))
  if (n1 <= 0 || n2 <= 0) {
    return(NA_real_)
  }
  max(-1, min(1, sum(v1 * v2) / (n1 * n2)))
}

.ms_cosine_similarity <- function(m1, m2, mz_tol = 0.05) {
  if (is.null(m1) || is.null(m2)) {
    return(NA_real_)
  }
  if (
    !is.data.frame(m1) ||
      !is.data.frame(m2) ||
      !all(c("mz", "intensity") %in% names(m1)) ||
      !all(c("mz", "intensity") %in% names(m2))
  ) {
    return(NA_real_)
  }
  ok1 <- is.finite(m1$mz) & is.finite(m1$intensity) & m1$intensity > 0
  ok2 <- is.finite(m2$mz) & is.finite(m2$intensity) & m2$intensity > 0
  mz1 <- as.numeric(m1$mz[ok1])
  int1 <- as.numeric(m1$intensity[ok1])
  mz2 <- as.numeric(m2$mz[ok2])
  int2 <- as.numeric(m2$intensity[ok2])
  if (length(mz1) == 0L || length(mz2) == 0L) {
    return(NA_real_)
  }

  # Normalize before products and norms so finite intensity scales cannot
  # overflow or underflow the cosine calculation.
  int1 <- int1 / max(int1)
  int2 <- int2 / max(int2)

  # Give tied matches the same priority after permuting either spectrum.
  ord1 <- order(mz1, -int1, method = "radix")
  ord2 <- order(mz2, -int2, method = "radix")
  mz1 <- mz1[ord1]
  int1 <- int1[ord1]
  mz2 <- mz2[ord2]
  int2 <- int2[ord2]

  # Use the same spectrum as the primary tie-breaker in either run order.
  key1 <- as.vector(rbind(mz1, int1))
  key2 <- as.vector(rbind(mz2, int2))
  common <- seq_len(min(length(key1), length(key2)))
  first <- match(TRUE, key1[common] != key2[common])
  swap <- if (is.na(first)) {
    length(key1) > length(key2)
  } else {
    key1[[first]] > key2[[first]]
  }

  # Greedy one-to-one pairing within mz_tol: descending normalized product,
  # then closest m/z, then canonical centroid indices.
  cand_i <- integer()
  cand_j <- integer()
  cand_prod <- double()
  cand_diff <- double()
  for (i in seq_along(mz1)) {
    diffs <- abs(mz2 - mz1[[i]])
    hits <- which(diffs <= mz_tol)
    if (length(hits) > 0L) {
      cand_i <- c(cand_i, rep(i, length(hits)))
      cand_j <- c(cand_j, hits)
      cand_prod <- c(cand_prod, int1[[i]] * int2[hits])
      cand_diff <- c(cand_diff, diffs[hits])
    }
  }

  matched <- logical(length(cand_i))
  if (length(cand_i) > 0L) {
    ord <- if (swap) {
      order(-cand_prod, cand_diff, cand_j, cand_i)
    } else {
      order(-cand_prod, cand_diff, cand_i, cand_j)
    }
    used1 <- rep(FALSE, length(mz1))
    used2 <- rep(FALSE, length(mz2))
    for (k in ord) {
      ii <- cand_i[[k]]
      jj <- cand_j[[k]]
      if (!used1[[ii]] && !used2[[jj]]) {
        used1[[ii]] <- TRUE
        used2[[jj]] <- TRUE
        matched[[k]] <- TRUE
      }
    }
  }

  # Each rescaled spectrum contains at least one unit intensity.
  norm <- sqrt(sum(int1 * int1) * sum(int2 * int2))
  min(1, sum(cand_prod[matched]) / norm)
}

.score_observation_pair <- function(obs1, obs2, params) {
  # Polarity compatibility guard
  pol1 <- obs1$polarity
  pol2 <- obs2$polarity
  if (!is.na(pol1) && !is.na(pol2) && pol1 != pol2) {
    return(list(
      compatible = FALSE,
      reason = "polarity_mismatch",
      rt_diff = abs(obs1$location - obs2$location),
      rt_sim = NA_real_,
      width_sim = NA_real_,
      uv_cosine = NA_real_,
      ms_cosine = NA_real_,
      similarity = NA_real_
    ))
  }

  # Method compatibility guard
  m1 <- obs1$method_id
  m2 <- obs2$method_id
  diff_method <- !is.na(m1) && !is.na(m2) && m1 != m2
  has_pred <- is.finite(obs1$predicted_location) &&
    is.finite(obs2$predicted_location)

  uv_cos <- .uv_cosine_similarity(obs1$uv_spectrum, obs2$uv_spectrum)
  ms_cos <- .ms_cosine_similarity(
    obs1$ms_spectrum,
    obs2$ms_spectrum,
    mz_tol = params$mz_tol
  )
  has_spec_bridge <- is.finite(uv_cos) || is.finite(ms_cos)

  if (diff_method) {
    if (params$cross_method_policy == "disallow") {
      return(list(
        compatible = FALSE,
        reason = "method_incompatible",
        rt_diff = abs(obs1$location - obs2$location),
        rt_sim = NA_real_,
        width_sim = NA_real_,
        uv_cosine = uv_cos,
        ms_cosine = ms_cos,
        similarity = NA_real_
      ))
    }
    if (
      params$cross_method_policy == "require_evidence" &&
        !has_pred &&
        !has_spec_bridge
    ) {
      return(list(
        compatible = FALSE,
        reason = "method_incompatible_no_bridge_evidence",
        rt_diff = abs(obs1$location - obs2$location),
        rt_sim = NA_real_,
        width_sim = NA_real_,
        uv_cosine = uv_cos,
        ms_cosine = ms_cos,
        similarity = NA_real_
      ))
    }
  }

  # Compute retention difference: when cross-method and predicted_location
  # (projected onto a common reference retention axis) is available on both
  # observations, compare the aligned coordinates directly rather than residuals.
  if (diff_method && has_pred) {
    rt_diff <- abs(obs1$predicted_location - obs2$predicted_location)
  } else {
    rt_diff <- abs(obs1$location - obs2$location)
  }

  if (rt_diff > params$rt_max_diff) {
    return(list(
      compatible = FALSE,
      reason = "exceeds_rt_max_diff",
      rt_diff = rt_diff,
      rt_sim = exp(-0.5 * (rt_diff / params$rt_sigma)^2),
      width_sim = NA_real_,
      uv_cosine = uv_cos,
      ms_cosine = ms_cos,
      similarity = NA_real_
    ))
  }

  if (
    !is.null(params$min_uv_cosine) &&
      is.finite(uv_cos) &&
      uv_cos < params$min_uv_cosine
  ) {
    return(list(
      compatible = FALSE,
      reason = "below_min_uv_cosine",
      rt_diff = rt_diff,
      rt_sim = exp(-0.5 * (rt_diff / params$rt_sigma)^2),
      width_sim = NA_real_,
      uv_cosine = uv_cos,
      ms_cosine = ms_cos,
      similarity = NA_real_
    ))
  }
  if (
    !is.null(params$min_ms_cosine) &&
      is.finite(ms_cos) &&
      ms_cos < params$min_ms_cosine
  ) {
    return(list(
      compatible = FALSE,
      reason = "below_min_ms_cosine",
      rt_diff = rt_diff,
      rt_sim = exp(-0.5 * (rt_diff / params$rt_sigma)^2),
      width_sim = NA_real_,
      uv_cosine = uv_cos,
      ms_cosine = ms_cos,
      similarity = NA_real_
    ))
  }

  rt_sim <- if (diff_method && !has_pred) {
    # Without a retention model across different methods, do not penalize RT shift
    NA_real_
  } else {
    exp(-0.5 * (rt_diff / params$rt_sigma)^2)
  }

  width_sim <- if (is.finite(obs1$width) && is.finite(obs2$width)) {
    1 - abs(obs1$width - obs2$width) / max(obs1$width, obs2$width)
  } else {
    NA_real_
  }

  # Weighted normalized average across available active modalities
  w_sum <- 0
  s_sum <- 0
  if (params$rt_weight > 0 && is.finite(rt_sim)) {
    w_sum <- w_sum + params$rt_weight
    s_sum <- s_sum + params$rt_weight * rt_sim
  }
  if (params$width_weight > 0 && is.finite(width_sim)) {
    w_sum <- w_sum + params$width_weight
    s_sum <- s_sum + params$width_weight * width_sim
  }
  if (params$uv_weight > 0 && is.finite(uv_cos)) {
    w_sum <- w_sum + params$uv_weight
    s_sum <- s_sum + params$uv_weight * max(0, uv_cos)
  }
  if (params$ms_weight > 0 && is.finite(ms_cos)) {
    w_sum <- w_sum + params$ms_weight
    s_sum <- s_sum + params$ms_weight * max(0, ms_cos)
  }

  sim <- if (w_sum > 0) s_sum / w_sum else NA_real_
  list(
    compatible = is.finite(sim),
    reason = if (is.finite(sim)) "ok" else "no_active_evidence",
    rt_diff = rt_diff,
    rt_sim = rt_sim,
    width_sim = width_sim,
    uv_cosine = uv_cos,
    ms_cosine = ms_cos,
    similarity = sim
  )
}

.build_correspondence_edges <- function(obs, params) {
  n <- nrow(obs)
  if (n < 2L) {
    return(.empty_correspondence_edges())
  }

  obs_list <- lapply(seq_len(n), function(i) {
    list(
      run_id = obs$run_id[[i]],
      feature_id = obs$feature_id[[i]],
      location = obs$location[[i]],
      predicted_location = obs$predicted_location[[i]],
      width = obs$width[[i]],
      polarity = obs$polarity[[i]],
      method_id = obs$method_id[[i]],
      uv_spectrum = obs$uv_spectrum[[i]],
      ms_spectrum = obs$ms_spectrum[[i]]
    )
  })

  rows <- list()
  idx_out <- 0L
  for (i in seq_len(n - 1L)) {
    for (j in seq.int(i + 1L, n)) {
      if (obs_list[[i]]$run_id == obs_list[[j]]$run_id) {
        next
      }
      sc <- .score_observation_pair(obs_list[[i]], obs_list[[j]], params)
      keep <- (sc$compatible &&
        is.finite(sc$similarity) &&
        sc$similarity >= params$min_similarity) ||
        sc$reason %in%
          c(
            "polarity_mismatch",
            "method_incompatible",
            "method_incompatible_no_bridge_evidence",
            "below_min_uv_cosine",
            "below_min_ms_cosine"
          )
      if (keep) {
        idx_out <- idx_out + 1L
        rows[[idx_out]] <- tibble::tibble(
          idx_a = i,
          idx_b = j,
          run_a = obs_list[[i]]$run_id,
          feature_a = obs_list[[i]]$feature_id,
          run_b = obs_list[[j]]$run_id,
          feature_b = obs_list[[j]]$feature_id,
          rt_diff = sc$rt_diff,
          rt_sim = sc$rt_sim,
          width_sim = sc$width_sim,
          uv_cosine = sc$uv_cosine,
          ms_cosine = sc$ms_cosine,
          similarity = sc$similarity,
          compatible = sc$compatible,
          edge_status = if (sc$compatible) "candidate" else "incompatible",
          evidence_note = sc$reason
        )
      }
    }
  }

  if (length(rows) == 0L) {
    return(.empty_correspondence_edges())
  }
  purrr::list_rbind(rows)
}

.empty_correspondence_edges <- function() {
  tibble::tibble(
    idx_a = integer(),
    idx_b = integer(),
    run_a = character(),
    feature_a = character(),
    run_b = character(),
    feature_b = character(),
    rt_diff = double(),
    rt_sim = double(),
    width_sim = double(),
    uv_cosine = double(),
    ms_cosine = double(),
    similarity = double(),
    compatible = logical(),
    edge_status = character(),
    evidence_note = character()
  )
}

.evaluate_correspondence_edges <- function(obs, edges, params) {
  n <- nrow(obs)
  ambiguous_nodes <- rep(FALSE, n)
  conflict_flags <- rep(NA_character_, n)
  n_alternatives <- integer(n)

  if (nrow(edges) == 0L) {
    return(list(
      edges = edges,
      ambiguous_nodes = ambiguous_nodes,
      conflict_flags = conflict_flags,
      n_alternatives = n_alternatives
    ))
  }

  cand_idx <- which(edges$compatible & edges$edge_status == "candidate")
  if (length(cand_idx) == 0L) {
    return(list(
      edges = edges,
      ambiguous_nodes = ambiguous_nodes,
      conflict_flags = conflict_flags,
      n_alternatives = n_alternatives
    ))
  }

  # For each (node u, target_run r), rank candidate edges from u into run r
  # Determine clear best vs ambiguous competition (within ambiguity_margin)
  best_for_node_run <- list()
  ambig_edge_flags <- rep(FALSE, nrow(edges))

  for (u in seq_len(n)) {
    incident <- cand_idx[
      edges$idx_a[cand_idx] == u | edges$idx_b[cand_idx] == u
    ]
    if (length(incident) == 0L) {
      next
    }
    other <- ifelse(
      edges$idx_a[incident] == u,
      edges$idx_b[incident],
      edges$idx_a[incident]
    )
    other_runs <- obs$run_id[other]
    uniq_runs <- unique(other_runs)

    for (r in uniq_runs) {
      in_r <- incident[other_runs == r]
      sims <- edges$similarity[in_r]
      ord <- order(-sims, edges$rt_diff[in_r], in_r)
      in_r <- in_r[ord]
      sims <- sims[ord]

      if (length(in_r) >= 2L) {
        n_alternatives[[u]] <- n_alternatives[[u]] + (length(in_r) - 1L)
        if ((sims[[1L]] - sims[[2L]]) <= params$ambiguity_margin) {
          ambiguous_nodes[[u]] <- TRUE
          conflict_flags[[u]] <- "ambiguous_candidate_competition"
          # Mark all near-tied edges as ambiguous competition
          tied <- in_r[(sims[[1L]] - sims) <= params$ambiguity_margin]
          ambig_edge_flags[tied] <- TRUE
          next
        } else {
          # Clear winner, but retain split/merge runner-up awareness
          other_edges <- in_r[-1L]
          edges$edge_status[other_edges] <- "split_merge_alternative"
          edges$evidence_note[other_edges] <- "secondary_candidate_in_run"
        }
      }

      key <- paste0(u, "->", r)
      best_for_node_run[[key]] <- in_r[[1L]]
    }
  }

  # Mark mutual clear-best edges vs non-mutual alternatives
  for (e_i in cand_idx) {
    if (ambig_edge_flags[[e_i]]) {
      edges$edge_status[[e_i]] <- "ambiguous_competition"
      edges$evidence_note[[e_i]] <- "within_ambiguity_margin"
      next
    }
    a <- edges$idx_a[[e_i]]
    b <- edges$idx_b[[e_i]]
    key_ab <- paste0(a, "->", obs$run_id[[b]])
    key_ba <- paste0(b, "->", obs$run_id[[a]])
    is_mutual <- identical(best_for_node_run[[key_ab]], e_i) &&
      identical(best_for_node_run[[key_ba]], e_i)
    if (is_mutual) {
      edges$edge_status[[e_i]] <- "selected_mutual"
      edges$evidence_note[[e_i]] <- "mutual_best_match"
    } else if (edges$edge_status[[e_i]] == "candidate") {
      edges$edge_status[[e_i]] <- "non_mutual_alternative"
      edges$evidence_note[[e_i]] <- "non_mutual_candidate"
    }
  }

  list(
    edges = edges,
    ambiguous_nodes = ambiguous_nodes,
    conflict_flags = conflict_flags,
    n_alternatives = n_alternatives
  )
}

.cluster_mutual_edges <- function(
  obs,
  edges,
  ambiguous_nodes,
  conflict_flags,
  params
) {
  n <- nrow(obs)
  sel_edges <- which(edges$edge_status == "selected_mutual")

  # Greedy union-find ordered by descending similarity (deterministic tie-break):
  # prevents transitive same-run collisions cleanly!
  parent <- seq_len(n)
  find_root <- function(x) {
    while (parent[[x]] != x) {
      x <- parent[[x]]
    }
    x
  }

  if (length(sel_edges) > 0L) {
    ord <- order(
      -edges$similarity[sel_edges],
      edges$rt_diff[sel_edges],
      edges$idx_a[sel_edges],
      edges$idx_b[sel_edges]
    )
    sel_edges <- sel_edges[ord]
    accepted_edges <- integer()

    for (e_i in sel_edges) {
      a <- edges$idx_a[[e_i]]
      b <- edges$idx_b[[e_i]]
      if (ambiguous_nodes[[a]] || ambiguous_nodes[[b]]) {
        edges$edge_status[[e_i]] <- "withheld_ambiguous_endpoint"
        next
      }
      ra <- find_root(a)
      rb <- find_root(b)
      if (ra == rb) {
        next
      }

      members_a <- which(vapply(seq_len(n), find_root, integer(1)) == ra)
      members_b <- which(vapply(seq_len(n), find_root, integer(1)) == rb)

      # 1. Component-wide polarity compatibility check
      pol_a <- unique(obs$polarity[members_a][!is.na(obs$polarity[members_a])])
      pol_b <- unique(obs$polarity[members_b][!is.na(obs$polarity[members_b])])
      if (length(unique(c(pol_a, pol_b))) > 1L) {
        edges$edge_status[[e_i]] <- "rejected_transitive_polarity_conflict"
        edges$evidence_note[[e_i]] <- "component_polarity_mismatch"
        if (is.na(conflict_flags[[a]])) {
          conflict_flags[[a]] <- "transitive_polarity_conflict"
        }
        if (is.na(conflict_flags[[b]])) {
          conflict_flags[[b]] <- "transitive_polarity_conflict"
        }
        next
      }

      # 2. Component-wide method compatibility check
      meth_a <- unique(obs$method_id[members_a][
        !is.na(obs$method_id[members_a])
      ])
      meth_b <- unique(obs$method_id[members_b][
        !is.na(obs$method_id[members_b])
      ])
      all_meth <- unique(c(meth_a, meth_b))
      if (length(all_meth) > 1L && params$cross_method_policy != "allow") {
        method_blocked <- FALSE
        block_note <- "component_method_incompatible"
        if (params$cross_method_policy == "disallow") {
          method_blocked <- TRUE
        } else if (params$cross_method_policy == "require_evidence") {
          # Require bridging evidence between every cross-method pair across A and B
          cross_a <- members_a[!is.na(obs$method_id[members_a])]
          cross_b <- members_b[!is.na(obs$method_id[members_b])]
          for (ia in cross_a) {
            for (ib in cross_b) {
              if (obs$method_id[[ia]] == obs$method_id[[ib]]) {
                next
              }
              has_pred_bridge <- is.finite(obs$predicted_location[[ia]]) &&
                is.finite(obs$predicted_location[[ib]])
              has_uv_bridge <- is.finite(.uv_cosine_similarity(
                obs$uv_spectrum[[ia]],
                obs$uv_spectrum[[ib]]
              ))
              has_ms_bridge <- is.finite(.ms_cosine_similarity(
                obs$ms_spectrum[[ia]],
                obs$ms_spectrum[[ib]],
                mz_tol = params$mz_tol
              ))
              if (!has_pred_bridge && !has_uv_bridge && !has_ms_bridge) {
                method_blocked <- TRUE
                block_note <- "component_method_incompatible_no_bridge"
                break
              }
            }
            if (method_blocked) {
              break
            }
          }
        }
        if (method_blocked) {
          edges$edge_status[[e_i]] <- "rejected_transitive_method_conflict"
          edges$evidence_note[[e_i]] <- block_note
          if (is.na(conflict_flags[[a]])) {
            conflict_flags[[a]] <- "transitive_method_conflict"
          }
          if (is.na(conflict_flags[[b]])) {
            conflict_flags[[b]] <- "transitive_method_conflict"
          }
          next
        }
      }

      # 3. Component-wide spectral hard-gate check (min_uv_cosine / min_ms_cosine)
      if (!is.null(params$min_uv_cosine) || !is.null(params$min_ms_cosine)) {
        spec_blocked <- FALSE
        spec_note <- NA_character_
        for (ia in members_a) {
          for (ib in members_b) {
            if (!is.null(params$min_uv_cosine)) {
              uv_cos <- .uv_cosine_similarity(
                obs$uv_spectrum[[ia]],
                obs$uv_spectrum[[ib]]
              )
              if (is.finite(uv_cos) && uv_cos < params$min_uv_cosine) {
                spec_blocked <- TRUE
                spec_note <- "component_below_min_uv_cosine"
                break
              }
            }
            if (!is.null(params$min_ms_cosine)) {
              ms_cos <- .ms_cosine_similarity(
                obs$ms_spectrum[[ia]],
                obs$ms_spectrum[[ib]],
                mz_tol = params$mz_tol
              )
              if (is.finite(ms_cos) && ms_cos < params$min_ms_cosine) {
                spec_blocked <- TRUE
                spec_note <- "component_below_min_ms_cosine"
                break
              }
            }
          }
          if (spec_blocked) {
            break
          }
        }
        if (spec_blocked) {
          edges$edge_status[[e_i]] <- "rejected_transitive_spectral_conflict"
          edges$evidence_note[[e_i]] <- spec_note
          if (is.na(conflict_flags[[a]])) {
            conflict_flags[[a]] <- "transitive_spectral_conflict"
          }
          if (is.na(conflict_flags[[b]])) {
            conflict_flags[[b]] <- "transitive_spectral_conflict"
          }
          next
        }
      }

      # 4. Same-run transitive bridge collision check (honoring ambiguity_margin)
      if (
        length(intersect(obs$run_id[members_a], obs$run_id[members_b])) > 0L
      ) {
        comp_nodes <- c(members_a, members_b)
        comp_acc <- accepted_edges[
          (edges$idx_a[accepted_edges] %in% comp_nodes) &
            (edges$idx_b[accepted_edges] %in% comp_nodes)
        ]
        min_acc_sim <- if (length(comp_acc) > 0L) {
          min(edges$similarity[comp_acc])
        } else {
          Inf
        }
        if (
          (min_acc_sim - edges$similarity[[e_i]]) <= params$ambiguity_margin
        ) {
          ambiguous_nodes[comp_nodes] <- TRUE
          conflict_flags[comp_nodes] <- "transitive_bridge_ambiguous"
          edges$edge_status[c(comp_acc, e_i)] <- "ambiguous_transitive_bridge"
          edges$evidence_note[c(
            comp_acc,
            e_i
          )] <- "transitive_bridge_within_ambiguity_margin"
          # Dissolve the tied components back to unresolved nodes
          parent[comp_nodes] <- comp_nodes
          accepted_edges <- setdiff(accepted_edges, comp_acc)
        } else {
          edges$edge_status[[e_i]] <- "rejected_transitive_collision"
          edges$evidence_note[[e_i]] <- "same_run_transitive_collision"
          if (is.na(conflict_flags[[a]])) {
            conflict_flags[[a]] <- "transitive_bridge_conflict"
          }
          if (is.na(conflict_flags[[b]])) {
            conflict_flags[[b]] <- "transitive_bridge_conflict"
          }
        }
        next
      }

      parent[[rb]] <- ra
      accepted_edges <- c(accepted_edges, e_i)
    }
  }

  roots <- vapply(seq_len(n), find_root, integer(1))
  track_id <- rep(NA_character_, n)
  assignment_status <- rep("matched", n)

  # Ambiguous observations without a resolved track stay explicitly unresolved
  for (i in seq_len(n)) {
    if (ambiguous_nodes[[i]]) {
      assignment_status[[i]] <- "unresolved_ambiguous"
    }
  }

  resolved_nodes <- which(!ambiguous_nodes)
  if (length(resolved_nodes) > 0L) {
    uniq_roots <- unique(roots[resolved_nodes])
    # Deterministic track ordering by mean location, first run_id, first feature_id
    mean_locs <- vapply(
      uniq_roots,
      function(r) mean(obs$location[roots == r & !ambiguous_nodes]),
      double(1)
    )
    first_runs <- vapply(
      uniq_roots,
      function(r) obs$run_id[which(roots == r & !ambiguous_nodes)[[1L]]],
      character(1)
    )
    first_feats <- vapply(
      uniq_roots,
      function(r) obs$feature_id[which(roots == r & !ambiguous_nodes)[[1L]]],
      character(1)
    )
    root_ord <- order(mean_locs, first_runs, first_feats)
    uniq_roots <- uniq_roots[root_ord]

    for (k in seq_along(uniq_roots)) {
      r <- uniq_roots[[k]]
      members <- which(roots == r & !ambiguous_nodes)
      tid <- sprintf("TRK-%03d", k)
      track_id[members] <- tid
      if (length(members) == 1L) {
        assignment_status[members] <- "singleton"
      } else {
        assignment_status[members] <- "matched"
      }
    }
  }

  # Drop internal integer index columns from edges before returning
  edges_public <- edges[setdiff(names(edges), c("idx_a", "idx_b"))]

  list(
    edges = edges_public,
    track_id = track_id,
    assignment_status = assignment_status,
    conflict_flags = conflict_flags
  )
}

.match_reference_standards <- function(
  obs,
  track_id,
  reference_standards,
  params,
  call = rlang::caller_env()
) {
  empty_matches <- tibble::tibble(
    track_id = character(),
    analyte_id = character(),
    analyte_name = character(),
    rt_diff = double(),
    rt_sim = double(),
    uv_cosine = double(),
    ms_cosine = double(),
    similarity = double(),
    selected = logical(),
    selection_reason = character(),
    superseded = logical(),
    assignment_revision = character()
  )
  if (is.null(reference_standards)) {
    return(list(matches = empty_matches, track_map = list()))
  }

  rlang::check_data_frame(reference_standards, call = call)
  req <- c("analyte_id", "location")
  missing_c <- setdiff(req, names(reference_standards))
  if (length(missing_c) > 0L) {
    cli::cli_abort(
      "{.arg reference_standards} is missing required column{?s}: {.field {missing_c}}.",
      call = call
    )
  }
  if (nrow(reference_standards) == 0L) {
    return(list(matches = empty_matches, track_map = list()))
  }

  uniq_tracks <- unique(track_id[!is.na(track_id)])
  if (length(uniq_tracks) == 0L) {
    return(list(matches = empty_matches, track_map = list()))
  }

  ref_name <- if ("analyte_name" %in% names(reference_standards)) {
    as.character(reference_standards$analyte_name)
  } else {
    as.character(reference_standards$analyte_id)
  }
  ref_pol <- if ("polarity" %in% names(reference_standards)) {
    tolower(trimws(as.character(reference_standards$polarity)))
  } else {
    rep(NA_character_, nrow(reference_standards))
  }
  ref_method <- if ("method_id" %in% names(reference_standards)) {
    as.character(reference_standards$method_id)
  } else {
    rep(NA_character_, nrow(reference_standards))
  }
  ref_tol <- if ("rt_tolerance" %in% names(reference_standards)) {
    as.numeric(reference_standards$rt_tolerance)
  } else {
    rep(params$rt_max_diff, nrow(reference_standards))
  }
  ref_uv <- if ("uv_spectrum" %in% names(reference_standards)) {
    reference_standards$uv_spectrum
  } else {
    vector("list", nrow(reference_standards))
  }
  ref_ms <- if ("ms_spectrum" %in% names(reference_standards)) {
    reference_standards$ms_spectrum
  } else {
    vector("list", nrow(reference_standards))
  }

  rows <- list()
  idx_out <- 0L
  track_map <- list()

  for (tid in uniq_tracks) {
    members <- which(!is.na(track_id) & track_id == tid)
    # Build method-specific sub-prototypes so cross-method retention coordinates
    # are never pooled, while carrying track-wide declared polarity into every
    # sub-prototype so missing polarity in one method cannot bypass isolation.
    track_pols <- unique(obs$polarity[members][!is.na(obs$polarity[members])])
    track_pol <- if (length(track_pols) == 1L) {
      track_pols[[1L]]
    } else {
      NA_character_
    }
    member_methods <- obs$method_id[members]
    method_values <- unique(member_methods)
    method_groups <- match(member_methods, method_values)
    sub_protos <- lapply(seq_along(method_values), function(group_i) {
      sub_m <- members[method_groups == group_i]
      method_value <- method_values[[group_i]]
      sub_uv <- NULL
      for (m_i in sub_m) {
        if (!is.null(obs$uv_spectrum[[m_i]])) {
          sub_uv <- obs$uv_spectrum[[m_i]]
          break
        }
      }
      sub_ms <- NULL
      for (m_i in sub_m) {
        if (!is.null(obs$ms_spectrum[[m_i]])) {
          sub_ms <- obs$ms_spectrum[[m_i]]
          break
        }
      }
      list(
        method_key = method_value,
        location = mean(obs$location[sub_m]),
        predicted_location = NA_real_,
        width = mean(obs$width[sub_m], na.rm = TRUE),
        polarity = track_pol,
        method_id = method_value,
        uv_spectrum = sub_uv,
        ms_spectrum = sub_ms
      )
    })
    declared_groups <- which(!is.na(method_values))

    cand_rows <- list()
    for (r_i in seq_len(nrow(reference_standards))) {
      ref_obj <- list(
        location = as.numeric(reference_standards$location[[r_i]]),
        predicted_location = NA_real_,
        width = NA_real_,
        polarity = ref_pol[[r_i]],
        method_id = ref_method[[r_i]],
        uv_spectrum = ref_uv[[r_i]],
        ms_spectrum = ref_ms[[r_i]]
      )
      p_ref <- params
      if (is.finite(ref_tol[[r_i]])) {
        p_ref$rt_max_diff <- min(params$rt_max_diff, ref_tol[[r_i]])
      }

      # Score each method prototype once so both policy checks and reported
      # reference evidence use the same result.
      proto_scores <- lapply(
        sub_protos,
        function(proto) .score_observation_pair(proto, ref_obj, p_ref)
      )
      proto_passes <- vapply(
        proto_scores,
        function(sc) {
          sc$compatible &&
            is.finite(sc$similarity) &&
            sc$similarity >= params$min_similarity
        },
        logical(1)
      )

      ref_group <- if (!is.na(ref_method[[r_i]])) {
        match(ref_method[[r_i]], method_values, nomatch = 0L)
      } else {
        0L
      }
      target_idx <- seq_along(sub_protos)
      is_method_fallback <- !is.na(ref_method[[r_i]]) && ref_group == 0L
      if (is_method_fallback && length(declared_groups) > 0L) {
        if (params$cross_method_policy == "disallow") {
          next
        }
        if (params$cross_method_policy == "require_evidence") {
          # Every declared method must independently bridge to a fallback
          # standard.  Restrict the winning evidence to those declared
          # prototypes so a better unspecified-method score cannot conceal
          # the bridge supporting the cross-method match.
          if (!all(proto_passes[declared_groups])) {
            next
          }
          target_idx <- declared_groups
        }
      } else if (ref_group > 0L) {
        # Preserve method-specific standard matching when the track contains
        # the standard's declared method.
        target_idx <- ref_group
      }

      best_sc <- NULL
      for (proto_i in target_idx) {
        if (proto_passes[[proto_i]]) {
          sc <- proto_scores[[proto_i]]
          if (
            is.null(best_sc) ||
              sc$similarity > best_sc$similarity ||
              (sc$similarity == best_sc$similarity &&
                sc$rt_diff < best_sc$rt_diff)
          ) {
            best_sc <- sc
          }
        }
      }

      if (!is.null(best_sc)) {
        cand_rows[[length(cand_rows) + 1L]] <- list(
          r_i = r_i,
          sc = best_sc
        )
      }
    }

    if (length(cand_rows) == 0L) {
      next
    }

    sims <- vapply(cand_rows, function(c_x) c_x$sc$similarity, double(1))
    rt_diffs <- vapply(cand_rows, function(c_x) c_x$sc$rt_diff, double(1))
    ord <- order(-sims, rt_diffs)
    cand_rows <- cand_rows[ord]
    sims <- sims[ord]

    # Evaluate ambiguity between distinct analyte_ids rather than between
    # agreeing method-specific standard rows for the same analyte_id.
    cand_aids <- vapply(
      cand_rows,
      function(c_x) as.character(reference_standards$analyte_id[[c_x$r_i]]),
      character(1)
    )
    uniq_aids <- unique(cand_aids)
    best_by_aid <- vapply(
      uniq_aids,
      function(aid) max(sims[cand_aids == aid]),
      double(1)
    )
    aid_ord <- order(-best_by_aid)
    uniq_aids <- uniq_aids[aid_ord]
    best_by_aid <- best_by_aid[aid_ord]

    is_ambig <- length(uniq_aids) >= 2L &&
      (best_by_aid[[1L]] - best_by_aid[[2L]]) <= params$ambiguity_margin
    winning_aid <- if (!is_ambig) uniq_aids[[1L]] else NA_character_
    winner_selected <- FALSE

    for (k in seq_along(cand_rows)) {
      c_x <- cand_rows[[k]]
      r_i <- c_x$r_i
      sc <- c_x$sc
      aid_k <- cand_aids[[k]]
      sel <- !is_ambig && identical(aid_k, winning_aid) && !winner_selected
      if (sel) {
        winner_selected <- TRUE
        track_map[[tid]] <- list(
          analyte_id = aid_k,
          analyte_name = ref_name[[r_i]]
        )
      }
      sel_reason <- if (is_ambig) {
        "ambiguous_reference_match"
      } else if (sel) {
        "unique_best_reference"
      } else if (identical(aid_k, winning_aid)) {
        "agreeing_reference_standard"
      } else {
        "secondary_reference_candidate"
      }
      idx_out <- idx_out + 1L
      rows[[idx_out]] <- tibble::tibble(
        track_id = tid,
        analyte_id = aid_k,
        analyte_name = ref_name[[r_i]],
        rt_diff = sc$rt_diff,
        rt_sim = sc$rt_sim,
        uv_cosine = sc$uv_cosine,
        ms_cosine = sc$ms_cosine,
        similarity = sc$similarity,
        selected = sel,
        selection_reason = sel_reason,
        superseded = FALSE,
        assignment_revision = params$assignment_revision
      )
    }
  }

  matches <- if (length(rows) > 0L) purrr::list_rbind(rows) else empty_matches
  list(matches = matches, track_map = track_map)
}

.assemble_correspondence_assignments <- function(
  obs,
  track_id,
  assignment_status,
  conflict_flags,
  n_alternatives,
  ref_track_map,
  assignment_revision
) {
  n <- nrow(obs)
  ref_id <- rep(NA_character_, n)
  analyte_label <- rep(NA_character_, n)
  record_level <- obs$record_level

  for (i in seq_len(n)) {
    tid <- track_id[[i]]
    if (!is.na(tid)) {
      if (!is.null(ref_track_map[[tid]])) {
        ref_id[[i]] <- ref_track_map[[tid]]$analyte_id
        analyte_label[[i]] <- ref_track_map[[tid]]$analyte_name
        if (
          record_level[[i]] %in%
            c("observed_peak", "deconvolved_component", "ion_feature")
        ) {
          record_level[[i]] <- "putative_analyte"
        }
      } else {
        analyte_label[[i]] <- tid
      }
    }
  }

  tibble::tibble(
    run_id = obs$run_id,
    feature_id = obs$feature_id,
    observation_type = obs$record_level,
    track_id = track_id,
    analyte_label = analyte_label,
    reference_analyte_id = ref_id,
    record_level = record_level,
    assignment_status = assignment_status,
    location = obs$location,
    predicted_location = obs$predicted_location,
    width = obs$width,
    area = obs$area,
    height = obs$height,
    polarity = obs$polarity,
    method_id = obs$method_id,
    detector_id = obs$detector_id,
    n_alternatives = n_alternatives,
    conflict_flag = conflict_flags,
    assignment_revision = rep(assignment_revision, n),
    source_id = obs$source_id,
    source_sha256 = obs$source_sha256
  )
}

.summarize_correspondence_tracks <- function(assignments, assignment_revision) {
  tids <- unique(assignments$track_id[!is.na(assignments$track_id)])
  if (length(tids) == 0L) {
    return(tibble::tibble(
      track_id = character(),
      analyte_label = character(),
      reference_analyte_id = character(),
      is_unknown = logical(),
      record_level = character(),
      n_runs = integer(),
      mean_location = double(),
      sd_location = double(),
      min_location = double(),
      max_location = double(),
      has_conflict = logical(),
      assignment_revision = character()
    ))
  }

  level_rank <- c(
    observed_peak = 1L,
    deconvolved_component = 2L,
    ion_feature = 3L,
    putative_analyte = 4L,
    confirmed_compound = 5L
  )

  rows <- lapply(tids, function(tid) {
    sub <- assignments[
      !is.na(assignments$track_id) & assignments$track_id == tid,
      ,
      drop = FALSE
    ]
    lvls <- sub$record_level
    top_lvl <- lvls[[which.max(level_rank[lvls])]]
    ref_ids <- unique(sub$reference_analyte_id[
      !is.na(sub$reference_analyte_id)
    ])
    ref_id <- if (length(ref_ids) == 1L) ref_ids[[1L]] else NA_character_
    lbl <- sub$analyte_label[[1L]]
    is_unk <- is.na(ref_id) && top_lvl != "confirmed_compound"

    tibble::tibble(
      track_id = tid,
      analyte_label = lbl,
      reference_analyte_id = ref_id,
      is_unknown = is_unk,
      record_level = top_lvl,
      n_runs = length(unique(sub$run_id)),
      mean_location = mean(sub$location),
      sd_location = if (nrow(sub) > 1L) stats::sd(sub$location) else NA_real_,
      min_location = min(sub$location),
      max_location = max(sub$location),
      has_conflict = !all(is.na(sub$conflict_flag)),
      assignment_revision = assignment_revision
    )
  })
  out <- purrr::list_rbind(rows)
  out[order(out$mean_location, out$track_id), , drop = FALSE]
}

.build_correspondence_matrix <- function(
  assignments,
  tracks,
  edges,
  all_runs,
  assignment_revision
) {
  if (nrow(tracks) == 0L || length(all_runs) == 0L) {
    return(tibble::tibble(
      track_id = character(),
      analyte_label = character(),
      reference_analyte_id = character(),
      record_level = character(),
      run_id = character(),
      detection_status = character(),
      feature_id = character(),
      location = double(),
      area = double(),
      assignment_status = character(),
      n_alternatives = integer(),
      assignment_revision = character()
    ))
  }

  # Pre-identify unresolved observations and ambiguous candidate edges so the
  # matrix distinguishes unresolved correspondence from genuine absence.
  unresolved_asg <- assignments[is.na(assignments$track_id), , drop = FALSE]
  ambig_edge_statuses <- c(
    "ambiguous_competition",
    "ambiguous_transitive_bridge",
    "withheld_ambiguous_endpoint"
  )
  ambig_edges <- if (!is.null(edges) && nrow(edges) > 0L) {
    edges[edges$edge_status %in% ambig_edge_statuses, , drop = FALSE]
  } else {
    NULL
  }

  grid_list <- vector("list", nrow(tracks) * length(all_runs))
  k <- 0L
  for (t_i in seq_len(nrow(tracks))) {
    tid <- tracks$track_id[[t_i]]
    lbl <- tracks$analyte_label[[t_i]]
    ref_id <- tracks$reference_analyte_id[[t_i]]
    lvl <- tracks$record_level[[t_i]]
    sub_t <- assignments[
      !is.na(assignments$track_id) & assignments$track_id == tid,
      ,
      drop = FALSE
    ]

    for (r_id in all_runs) {
      k <- k + 1L
      hit <- sub_t[sub_t$run_id == r_id, , drop = FALSE]
      if (nrow(hit) >= 1L) {
        grid_list[[k]] <- tibble::tibble(
          track_id = tid,
          analyte_label = lbl,
          reference_analyte_id = ref_id,
          record_level = lvl,
          run_id = r_id,
          detection_status = "detected",
          feature_id = hit$feature_id[[1L]],
          location = hit$location[[1L]],
          area = hit$area[[1L]],
          assignment_status = hit$assignment_status[[1L]],
          n_alternatives = hit$n_alternatives[[1L]],
          assignment_revision = hit$assignment_revision[[1L]]
        )
      } else {
        # Check whether any unresolved observation in r_id has an ambiguous edge
        # to a member of this track.
        ambig_feats <- character()
        if (
          nrow(unresolved_asg) > 0L &&
            !is.null(ambig_edges) &&
            nrow(ambig_edges) > 0L
        ) {
          unres_r <- unresolved_asg[
            unresolved_asg$run_id == r_id,
            ,
            drop = FALSE
          ]
          if (nrow(unres_r) > 0L) {
            for (u_i in seq_len(nrow(unres_r))) {
              uf <- unres_r$feature_id[[u_i]]
              linked <- FALSE
              for (m_i in seq_len(nrow(sub_t))) {
                mr <- sub_t$run_id[[m_i]]
                mf <- sub_t$feature_id[[m_i]]
                has_edge <- any(
                  (ambig_edges$run_a == r_id &
                    ambig_edges$feature_a == uf &
                    ambig_edges$run_b == mr &
                    ambig_edges$feature_b == mf) |
                    (ambig_edges$run_b == r_id &
                      ambig_edges$feature_b == uf &
                      ambig_edges$run_a == mr &
                      ambig_edges$feature_a == mf)
                )
                if (has_edge) {
                  linked <- TRUE
                  break
                }
              }
              if (linked) {
                ambig_feats <- c(ambig_feats, uf)
              }
            }
          }
        }

        is_unresolved_cell <- length(ambig_feats) > 0L
        grid_list[[k]] <- tibble::tibble(
          track_id = tid,
          analyte_label = lbl,
          reference_analyte_id = ref_id,
          record_level = lvl,
          run_id = r_id,
          detection_status = if (is_unresolved_cell) {
            "unresolved_ambiguous"
          } else {
            "missing"
          },
          feature_id = NA_character_,
          location = NA_real_,
          area = NA_real_,
          assignment_status = if (is_unresolved_cell) {
            "unresolved_ambiguous"
          } else {
            "missing"
          },
          n_alternatives = length(ambig_feats),
          assignment_revision = assignment_revision
        )
      }
    }
  }
  purrr::list_rbind(grid_list)
}
