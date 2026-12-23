# ==============================================================================
# Traceable Chromatography Separation Objectives & Hierarchical Scoring (#93)
#
# Computes pairwise resolution, critical resolution, target-specific separation,
# peak completeness, resource costs, hard acceptance, and hierarchical
# detection-first -> separation -> runtime tiered scores with explicit width
# conventions, units, and strict handling of missing, saturated, or unresolved
# peaks.
# ==============================================================================

#' Evaluate traceable chromatography separation objectives
#'
#' `measure_separation_objectives()` evaluates chromatographic separation
#' performance from an observed peak table (or directly from a
#' [measure_gradient_program()] paired with peaks) while preserving raw
#' analytical metrics, hard acceptance, hierarchical tiered scores, and
#' instrument/solvent resource costs as distinct results.
#'
#' Width conventions are declared explicitly and converted to USP baseline
#' width (`w_b = 4 * sigma`):
#' - `"baseline"`: `w_b = width` (or `right_base - left_base` when `width` is
#'   omitted and peak bases are present), giving
#'   `Rs = 2 * (t2 - t1) / (w_b1 + w_b2)`.
#' - `"fwhm"`: `w_b = (2 / sqrt(2 * log(2))) * fwhm`, giving
#'   `Rs = (sqrt(2 * log(2)) / 1) * (t2 - t1) / (fwhm1 + fwhm2)`
#'   (i.e. `~1.17741 * (t2 - t1) / (fwhm1 + fwhm2)`).
#' - `"sigma"`: `w_b = 4 * sigma`, giving
#'   `Rs = (t2 - t1) / (2 * (sigma1 + sigma2))`.
#'
#' Critical resolution with fewer than 2 valid peaks or with unresolved,
#' saturated, or censored neighbor widths is `NA_real_` (never coerced to `0`),
#' and unresolved/censored neighbors never inflate resolution by silently
#' bridging over an intervening peak.
#'
#' @param peaks A data frame of detected peaks with required `location` column
#'   (retention time) and width information matching `width_convention`:
#'   - `width` column (in `time_unit`), OR
#'   - `left_base` and `right_base` columns when `width_convention = "baseline"`.
#'   Optional columns: `peak_id`, `analyte`, `area`, `height`, `status` (or
#'   `assignment_status` / `outcome`), `saturated` (logical), `source_id`,
#'   `source_sha256`.
#' @param width_convention Explicit peak-width convention: `"baseline"`
#'   (default), `"fwhm"`, or `"sigma"`.
#' @param n_expected Optional positive integer declaring the expected number of
#'   analytes/peaks (e.g., `nC` in peak completeness deficit `nC - n`). If
#'   `expected_analytes` is supplied, `n_expected` defaults to
#'   `length(expected_analytes)`.
#' @param expected_analytes Optional character vector of declared expected
#'   analyte names (matched against `peaks$analyte`).
#' @param target_analyte Optional single non-empty string naming a target
#'   analyte for target-specific separation from both left and right
#'   neighboring peaks (including edge targets at the first or last elution
#'   position).
#' @param require_complete If `TRUE`, require `expected_analytes` and at most
#'   one peak per declared analyte. Unassigned, extra and duplicate rows
#'   are errors. A missing or unusable peak (including `censored` or
#'   `censored_peak`) withholds all neighboring and target resolutions
#'   and prevents acceptance, regardless of `max_count_deficit`.
#'   By default, evaluate neighboring peaks in the observed table.
#' @param method_program Optional [measure_gradient_program()] object supplying
#'   explicit `gradient_runtime`, `overhead_time`, `total_instrument_time`, and
#'   `total_solvent_volume` resource costs. Finite peak locations must be
#'   within the analytical run, measured from program start.
#' @param method_space Optional [measure_method_space()] for the reported
#'   `method_program`. Any violation prevents acceptance. Peak measurements,
#'   the tier score and the analytical `max_runtime` rule remain independent
#'   of these limits. Use the space to bound total instrument time or volume.
#' @param intended_program Optional [measure_gradient_program()] planned for
#'   this run. Supply the reported `method_program` in the same time and
#'   volume units for comparison. Only the reported program drives acceptance.
#'   Both are declarations supplied by the caller.
#' @param unassigned Optional data frame of peaks detected in the same run
#'   that have no analyte assignment, with the columns described for `peaks`.
#'   Requires `require_complete = TRUE`. Each expected analyte is compared
#'   with the unassigned peaks next to it, and the closest pair is reported
#'   as `unassigned_resolution`. Pairs of two unassigned peaks are ignored.
#'   Supply a data frame with no rows to record that none were detected.
#'   `NULL` records that they were not examined. Apply any reporting
#'   threshold before the call. A peak hidden beneath an analyte can't be
#'   listed here, so a pass doesn't rule out full overlap.
#' @param require_unassigned If `TRUE`, acceptance also requires
#'   `unassigned_resolution` to reach `min_resolution`. An unassigned
#'   neighbor without a usable width prevents acceptance. By default a close
#'   or unmeasurable neighbor adds a warning. Neither setting changes
#'   `critical_resolution` or the tier score, which cover the expected
#'   analytes.
#' @param min_resolution Configurable critical-resolution acceptance threshold
#'   (method choice, not universal truth). Default `1.5`.
#' @param max_count_deficit Configurable peak count deficit tolerance
#'   (`count_deficit < max_count_deficit` satisfies Tier 1 completeness).
#'   Default `0.5`.
#' @param max_runtime Optional positive upper runtime bound (in `time_unit`)
#'   checked in hard `acceptance_pass` against `gradient_runtime` (or
#'   `last_peak_rt` if no `method_program` is supplied).
#' @param runtime_reference Optional positive runtime scale used to normalize
#'   Tier 3 runtime utility `max(0, min(1, 1 - runtime / runtime_reference))`.
#'   Defaults to `max_runtime`, or `method_program$resources$analytical_runtime`,
#'   or `last_peak_rt`.
#' @param time_unit Single non-empty string declaring retention-time and width
#'   units. Default `"min"`.
#' @param objective_revision Single non-empty string identifying the objective
#'   specification revision. Default `"obj-v1"`.
#'
#' @return A `measure_separation_objectives` S3 object with components:
#'   - `summary`: One-row tibble containing distinct detection, resolution,
#'     target-separation, resource-cost, hard `acceptance_pass`, and
#'     hierarchical `tier_1_detection`, `tier_2_separation`, `tier_3_runtime`,
#'     `tier_score` (`[0, 3]`) fields, plus `status` and `warnings`.
#'     `n_unassigned` is `NA` when `unassigned` was not supplied.
#'   - `pairs`: Neighboring-peak pairwise resolution table with widths,
#'     converted baseline widths, `width_convention`, `resolution`, `resolved`,
#'     and `pair_status`.
#'   - `unassigned_pairs`: The same table for each expected analyte and an
#'     unassigned peak next to it, or `NULL` if `unassigned` was not supplied.
#'   - `peaks`: Ordered, audited peak table with `baseline_width`,
#'     `valid_for_resolution`, and `exclusion_reason`.
#'   - `resources`: Distinct resource-cost tibble (`gradient_runtime`,
#'     `overhead_time`, `total_instrument_time`, `total_solvent_volume`,
#'     `last_peak_rt`, `time_unit`, `flow_unit`, `volume_unit`).
#'   - `feasibility`: [measure_method_feasibility()] result if a space was
#'     supplied, otherwise `NULL`. The summary reports `method_feasible` as
#'     `NA` when no space was supplied.
#'   - `comparison`: Intended and reported costs, with differences calculated
#'     as reported minus intended, or `NULL` if no plan was supplied.
#'   - `method`: Named list of thresholds, `width_convention`, units,
#'     provenance, revisions, `program`, `intended_program` and `space`.
#'
#' @seealso [measure_gradient_program()], [measure_method_space()],
#'   [measure_correspondence()], [measure_quantify_batch()]
#'
#' @examples
#' peaks <- tibble::tibble(
#'   peak_id = 1:3,
#'   analyte = c("A", "B", "C"),
#'   location = c(3.0, 4.5, 6.2),
#'   width = c(0.4, 0.5, 0.5)
#' )
#' obj <- measure_separation_objectives(
#'   peaks,
#'   width_convention = "baseline",
#'   expected_analytes = c("A", "B", "C"),
#'   target_analyte = "B",
#'   min_resolution = 1.5,
#'   max_runtime = 10
#' )
#' obj
#' tidy(obj, type = "pairs")
#'
#' # A small unnamed peak elutes just before A
#' checked <- measure_separation_objectives(
#'   peaks,
#'   expected_analytes = c("A", "B", "C"),
#'   require_complete = TRUE,
#'   unassigned = data.frame(peak_id = "unknown-1", location = 2.6, width = 0.4)
#' )
#' summary(checked)[c("critical_resolution", "unassigned_resolution", "warnings")]
#'
#' @export
measure_separation_objectives <- function(
  peaks,
  width_convention = c("baseline", "fwhm", "sigma"),
  n_expected = NULL,
  expected_analytes = NULL,
  target_analyte = NULL,
  method_program = NULL,
  min_resolution = 1.5,
  max_count_deficit = 0.5,
  max_runtime = NULL,
  runtime_reference = NULL,
  time_unit = "min",
  objective_revision = "obj-v1",
  require_complete = FALSE,
  method_space = NULL,
  intended_program = NULL,
  unassigned = NULL,
  require_unassigned = FALSE
) {
  width_convention <- rlang::arg_match(width_convention)
  rlang::check_data_frame(peaks)
  rlang::check_bool(require_complete)
  rlang::check_data_frame(unassigned, allow_null = TRUE)
  rlang::check_bool(require_unassigned)
  rlang::check_number_decimal(min_resolution, allow_infinite = FALSE)
  if (min_resolution <= 0) {
    cli::cli_abort("{.arg min_resolution} must be positive and finite.")
  }
  rlang::check_number_decimal(
    max_count_deficit,
    min = 0,
    allow_infinite = FALSE
  )
  rlang::check_number_decimal(
    max_runtime,
    allow_null = TRUE,
    allow_infinite = FALSE
  )
  if (!is.null(max_runtime) && max_runtime <= 0) {
    cli::cli_abort("{.arg max_runtime} must be positive and finite or NULL.")
  }
  rlang::check_number_decimal(
    runtime_reference,
    allow_null = TRUE,
    allow_infinite = FALSE
  )
  if (!is.null(runtime_reference) && runtime_reference <= 0) {
    cli::cli_abort(
      "{.arg runtime_reference} must be positive and finite or NULL."
    )
  }
  rlang::check_string(time_unit, allow_empty = FALSE)
  rlang::check_string(objective_revision, allow_empty = FALSE)
  rlang::check_string(target_analyte, allow_empty = FALSE, allow_null = TRUE)

  if (require_complete && is.null(expected_analytes)) {
    cli::cli_abort(
      "{.arg expected_analytes} must be supplied when {.arg require_complete} is TRUE."
    )
  }

  if (!is.null(unassigned) && !require_complete) {
    cli::cli_abort(
      "{.arg unassigned} can only be supplied when {.arg require_complete} is TRUE."
    )
  }
  if (require_unassigned && is.null(unassigned)) {
    cli::cli_abort(c(
      "{.arg unassigned} must be supplied when {.arg require_unassigned} is TRUE.",
      i = "Use a data frame with no rows if no unassigned peaks were detected."
    ))
  }

  if (
    is.null(method_program) &&
      (!is.null(method_space) || !is.null(intended_program))
  ) {
    cli::cli_abort(
      "Supply {.arg method_program} to check method limits or compare with a plan."
    )
  }
  if (!is.null(method_program)) {
    if (!is_measure_gradient_program(method_program)) {
      cli::cli_abort(
        "{.arg method_program} must be a {.cls measure_gradient_program} object or NULL."
      )
    }
    if (!identical(method_program$metadata$time_unit, time_unit)) {
      cli::cli_abort(
        "Time unit mismatch: {.arg time_unit} ({.val {time_unit}}) differs from {.field method_program$metadata$time_unit} ({.val {method_program$metadata$time_unit}})."
      )
    }
  }
  feasibility <- if (!is.null(method_space)) {
    measure_method_feasibility(method_program, method_space)
  }
  comparison <- if (!is.null(intended_program)) {
    .compare_method_costs(intended_program, method_program)
  }

  if (!is.null(expected_analytes)) {
    if (
      !is.character(expected_analytes) ||
        length(expected_analytes) == 0L ||
        anyNA(expected_analytes) ||
        !all(nzchar(trimws(expected_analytes))) ||
        anyDuplicated(expected_analytes)
    ) {
      cli::cli_abort(
        "{.arg expected_analytes} must be unique, non-empty character strings."
      )
    }
    if (
      !is.null(n_expected) &&
        as.integer(n_expected) != length(expected_analytes)
    ) {
      cli::cli_abort(
        "{.arg n_expected} ({n_expected}) conflicts with length of {.arg expected_analytes} ({length(expected_analytes)})."
      )
    }
    n_expected <- length(expected_analytes)
  } else if (!is.null(n_expected)) {
    rlang::check_number_whole(n_expected, min = 1)
    n_expected <- as.integer(n_expected)
  }

  # Normalize and audit peak table
  audited <- .audit_objective_peaks(peaks, width_convention)
  others <- if (!is.null(unassigned)) {
    .audit_unassigned_peaks(unassigned, audited$peak_id, width_convention)
  }
  if (!is.null(method_program)) {
    observed <- c(audited$location, others$location)
    observed <- observed[is.finite(observed)]
    if (
      any(observed < 0 | observed > method_program$resources$analytical_runtime)
    ) {
      cli::cli_abort(
        "Measured apex times must fall within the analytical runtime of {.arg method_program}."
      )
    }
  }

  # Order rows by elution location (NA last)
  ord_loc <- order(audited$location, na.last = TRUE)
  audited <- audited[ord_loc, , drop = FALSE]

  # A missing analyte has no known position in the elution order.
  # Without a complete panel, even the apparent neighbors may be wrong.
  withhold_pairs <- FALSE
  if (require_complete) {
    if (anyNA(audited$analyte) || !all(nzchar(trimws(audited$analyte)))) {
      cli::cli_abort(
        "Each peak must name an analyte when {.arg require_complete} is TRUE."
      )
    }
    extra <- setdiff(audited$analyte, expected_analytes)
    if (length(extra)) {
      cli::cli_abort(
        "Found undeclared analytes {.val {extra}} in {.arg peaks}."
      )
    }
    duplicates <- unique(audited$analyte[duplicated(audited$analyte)])
    if (length(duplicates)) {
      cli::cli_abort(
        "Found duplicate analytes {.val {duplicates}} in {.arg peaks}."
      )
    }
    audited <- .exclude_censored_peaks(audited)
    withhold_pairs <- nrow(audited) != length(expected_analytes) ||
      !all(audited$valid_for_resolution)
  }

  # Detection and completeness accounting
  n_rows_total <- nrow(audited)
  valid_detected_mask <- is.finite(audited$location) &
    !audited$is_missing_status
  n_detected_total <- sum(valid_detected_mask)
  n_unresolved_peaks <- sum(audited$is_unresolved_status)
  n_saturated_peaks <- sum(audited$saturated %in% TRUE)

  missing_analytes <- character()
  if (!is.null(expected_analytes)) {
    if (!"analyte" %in% names(peaks)) {
      cli::cli_abort(
        "{.arg peaks} must contain an {.field analyte} column when {.arg expected_analytes} is supplied."
      )
    }
    detected_analytes <- unique(audited$analyte[
      valid_detected_mask &
        !audited$is_unresolved_status &
        !is.na(audited$analyte)
    ])
    missing_analytes <- setdiff(expected_analytes, detected_analytes)
    n_detected <- sum(expected_analytes %in% detected_analytes)
  } else {
    n_detected <- n_detected_total
  }

  resolved_n_expected <- n_expected %||% n_detected
  count_deficit <- if (resolved_n_expected > 0L) {
    max(0, resolved_n_expected - n_detected)
  } else {
    0
  }
  detected_fraction <- if (resolved_n_expected > 0L) {
    min(1, n_detected / resolved_n_expected)
  } else {
    NA_real_
  }

  # Pairwise neighboring-peak resolution over all elution-ordered non-missing peaks
  # IMPORTANT: keep unresolved/saturated/censored peaks in place so they NEVER get
  # silently skipped to create an artificially high resolution between non-adjacent peaks!
  eluting <- audited[valid_detected_mask, , drop = FALSE]
  pair_eluting <- if (withhold_pairs) {
    eluting[FALSE, , drop = FALSE]
  } else {
    eluting
  }
  pairs_tbl <- .compute_neighbor_resolutions(
    pair_eluting,
    width_convention,
    min_resolution
  )

  n_pairs <- nrow(pairs_tbl)
  valid_pair_mask <- pairs_tbl$pair_status == "ok" &
    is.finite(pairs_tbl$resolution)
  n_valid_pairs <- sum(valid_pair_mask)
  n_censored_pairs <- n_pairs - n_valid_pairs
  n_resolved_pairs <- sum(pairs_tbl$resolved %in% TRUE)
  resolved_fraction <- if (n_pairs > 0L) {
    n_resolved_pairs / n_pairs
  } else {
    NA_real_
  }

  # Critical resolution: undefined (NA) if < 1 pair OR if any pair is censored/unresolved!
  warn_vec <- character()
  if (withhold_pairs) {
    critical_resolution <- NA_real_
    critical_pair <- NA_character_
    warn_vec <- c(warn_vec, "resolution_withheld_require_complete")
  } else if (n_pairs == 0L) {
    critical_resolution <- NA_real_
    critical_pair <- NA_character_
    warn_vec <- c(warn_vec, "fewer_than_two_peaks_for_critical_resolution")
  } else if (n_censored_pairs > 0L) {
    critical_resolution <- NA_real_
    bad_idx <- which(!valid_pair_mask)[[1L]]
    critical_pair <- paste0(
      pairs_tbl$peak_1[[bad_idx]],
      "|",
      pairs_tbl$peak_2[[bad_idx]]
    )
    warn_vec <- c(warn_vec, "censored_or_unresolved_neighbor_pair")
  } else {
    min_i <- which.min(pairs_tbl$resolution)
    critical_resolution <- pairs_tbl$resolution[[min_i]]
    critical_pair <- paste0(
      pairs_tbl$peak_1[[min_i]],
      "|",
      pairs_tbl$peak_2[[min_i]]
    )
  }

  # Compare the panel with unassigned peaks as a separate line of evidence.
  neighbors <- if (!is.null(others)) {
    .compute_unassigned_separation(
      pair_eluting,
      others,
      width_convention,
      min_resolution
    )
  }
  if (!is.null(neighbors) && !withhold_pairs) {
    warn_vec <- c(warn_vec, neighbors$warning)
  }

  # Target-specific separation (both left & right neighbors, including edge targets)
  target_res <- .compute_target_separation(
    eluting = eluting,
    pairs_tbl = pairs_tbl,
    target_analyte = target_analyte
  )
  if (!is.null(target_res$warning)) {
    warn_vec <- c(warn_vec, target_res$warning)
  }

  # Distinct resource-cost accounting
  last_peak_rt <- if (nrow(eluting) > 0L) {
    max(eluting$location)
  } else {
    NA_real_
  }
  costs <- method_program$resources
  gradient_runtime <- costs$analytical_runtime %||% NA_real_
  overhead_time <- costs$overhead_time %||% NA_real_
  total_instrument_time <- costs$total_instrument_time %||% NA_real_
  total_solvent_volume <- costs$total_solvent_volume %||% NA_real_
  flow_unit <- method_program$metadata$flow_unit %||% NA_character_
  volume_unit <- if (is.null(method_program)) {
    NA_character_
  } else {
    .gradient_volume_unit(method_program)
  }

  effective_runtime <- if (is.finite(gradient_runtime)) {
    gradient_runtime
  } else {
    last_peak_rt
  }
  resolved_rt_ref <- runtime_reference %||%
    max_runtime %||%
    if (is.finite(effective_runtime) && effective_runtime > 0) {
      effective_runtime
    } else {
      NA_real_
    }

  # Active separation metric for acceptance & Tier 2 (target_analyte if declared, else critical_resolution)
  active_rs <- if (!is.null(target_analyte)) {
    target_res$target_critical_resolution
  } else {
    critical_resolution
  }

  # Hierarchical BoTier-style scoring (detection-first -> separation -> runtime)
  # Tier 1 [0, 1]: completeness (penalized if unresolved/saturated peaks present)
  detection_satisfied <- !withhold_pairs &&
    (resolved_n_expected > 0L) &&
    (count_deficit < max_count_deficit) &&
    (n_unresolved_peaks == 0L) &&
    (n_saturated_peaks == 0L) &&
    (is.null(target_analyte) || isTRUE(target_res$target_detected))

  tier_1 <- if (resolved_n_expected == 0L) {
    0
  } else if (detection_satisfied) {
    1.0
  } else {
    # Bounded strictly below 1 so incomplete/unresolved runs never enter Tier 2
    base_frac <- if (is.finite(detected_fraction)) detected_fraction else 0
    if (n_unresolved_peaks > 0L || n_saturated_peaks > 0L) {
      min(0.95, base_frac * 0.9)
    } else {
      min(0.99, base_frac)
    }
  }

  # Tier 2 [0, 1]: activated ONLY when Tier 1 completeness is satisfied
  sep_satisfied <- detection_satisfied &&
    is.finite(active_rs) &&
    active_rs >= min_resolution

  tier_2 <- if (!detection_satisfied) {
    0.0
  } else if (!is.finite(active_rs)) {
    0.0
  } else {
    max(0.0, min(1.0, active_rs / min_resolution))
  }

  # Tier 3 [0, 1]: runtime efficiency activated ONLY when Tier 1 AND Tier 2 satisfied
  runtime_satisfied <- is.null(max_runtime) ||
    (is.finite(effective_runtime) && effective_runtime <= max_runtime)

  tier_3 <- if (!sep_satisfied) {
    0.0
  } else if (
    !is.finite(effective_runtime) ||
      !is.finite(resolved_rt_ref) ||
      resolved_rt_ref <= 0
  ) {
    0.0
  } else {
    max(0.0, min(1.0, 1 - effective_runtime / resolved_rt_ref))
  }

  tier_score <- tier_1 + tier_2 + tier_3
  unassigned_satisfied <- !require_unassigned || isTRUE(neighbors$separated)
  acceptance_pass <- isTRUE(detection_satisfied) &&
    isTRUE(sep_satisfied) &&
    unassigned_satisfied &&
    isTRUE(runtime_satisfied) &&
    (is.null(feasibility) || isTRUE(feasibility$feasible))

  status <- if (acceptance_pass) {
    "pass"
  } else if (!detection_satisfied) {
    if (n_unresolved_peaks > 0L) {
      "fail_unresolved_peaks"
    } else if (n_saturated_peaks > 0L) {
      "fail_saturated_peaks"
    } else if (
      !is.null(target_analyte) && !isTRUE(target_res$target_detected)
    ) {
      "fail_target_not_detected"
    } else {
      "fail_incomplete_detection"
    }
  } else if (!is.finite(active_rs)) {
    "fail_undefined_resolution"
  } else if (!sep_satisfied) {
    "fail_insufficient_resolution"
  } else if (!unassigned_satisfied) {
    if (is.na(neighbors$separated)) {
      "fail_undefined_resolution"
    } else {
      "fail_unassigned_neighbor"
    }
  } else if (!runtime_satisfied) {
    "fail_runtime_exceeded"
  } else {
    "fail_method_infeasible"
  }

  summary_tbl <- tibble::tibble(
    n_expected = as.integer(resolved_n_expected),
    n_detected = as.integer(n_detected),
    count_deficit = as.numeric(count_deficit),
    detected_fraction = as.numeric(detected_fraction),
    n_unresolved = as.integer(n_unresolved_peaks),
    n_saturated = as.integer(n_saturated_peaks),
    n_pairs = as.integer(n_pairs),
    n_resolved_pairs = as.integer(n_resolved_pairs),
    resolved_fraction = as.numeric(resolved_fraction),
    critical_resolution = as.numeric(critical_resolution),
    critical_pair = critical_pair,
    n_unassigned = if (is.null(others)) NA_integer_ else nrow(others),
    unassigned_resolution = neighbors$resolution %||% NA_real_,
    unassigned_pair = neighbors$pair %||% NA_character_,
    target_analyte = target_analyte %||% NA_character_,
    target_left_resolution = target_res$left_resolution,
    target_right_resolution = target_res$right_resolution,
    target_critical_resolution = target_res$target_critical_resolution,
    last_peak_rt = last_peak_rt,
    gradient_runtime = gradient_runtime,
    total_instrument_time = total_instrument_time,
    total_solvent_volume = total_solvent_volume,
    method_feasible = feasibility$feasible %||% NA,
    acceptance_pass = acceptance_pass,
    tier_1_detection = tier_1,
    tier_2_separation = tier_2,
    tier_3_runtime = tier_3,
    tier_score = tier_score,
    status = status,
    warnings = if (length(warn_vec) > 0L) {
      paste(unique(warn_vec), collapse = ";")
    } else {
      NA_character_
    }
  )

  resources_tbl <- tibble::tibble(
    last_peak_rt = last_peak_rt,
    gradient_runtime = gradient_runtime,
    overhead_time = overhead_time,
    total_instrument_time = total_instrument_time,
    total_solvent_volume = total_solvent_volume,
    time_unit = time_unit,
    flow_unit = flow_unit,
    volume_unit = volume_unit
  )

  method_info <- list(
    objective_revision = objective_revision,
    width_convention = width_convention,
    time_unit = time_unit,
    min_resolution = as.numeric(min_resolution),
    max_count_deficit = as.numeric(max_count_deficit),
    max_runtime = max_runtime,
    runtime_reference = resolved_rt_ref,
    expected_analytes = expected_analytes,
    missing_analytes = missing_analytes,
    require_complete = require_complete,
    require_unassigned = require_unassigned,
    target_analyte = target_analyte,
    method_revision = method_program$metadata$method_revision,
    program = method_program,
    intended_program = intended_program,
    space = method_space,
    source_sha256 = unique(audited$source_sha256[!is.na(audited$source_sha256)])
  )

  structure(
    list(
      summary = summary_tbl,
      pairs = pairs_tbl,
      unassigned_pairs = neighbors$pairs,
      peaks = audited,
      resources = resources_tbl,
      feasibility = feasibility,
      comparison = comparison,
      method = method_info
    ),
    class = c("measure_separation_objectives", "list")
  )
}

.compare_method_costs <- function(
  intended,
  reported,
  call = rlang::caller_env()
) {
  if (!is_measure_gradient_program(intended)) {
    cli::cli_abort(
      "{.arg intended_program} must be a {.cls measure_gradient_program} object.",
      call = call
    )
  }
  time <- reported$metadata$time_unit
  volume <- .gradient_volume_unit(reported)
  if (
    !identical(time, intended$metadata$time_unit) ||
      !identical(volume, .gradient_volume_unit(intended))
  ) {
    cli::cli_abort(
      "Use the same time and volume units for {.arg intended_program} and {.arg method_program}.",
      call = call
    )
  }
  fields <- c(
    "analytical_runtime",
    "overhead_time",
    "total_instrument_time",
    "total_solvent_volume"
  )
  tibble::tibble(
    resource = fields,
    unit = c(time, time, time, volume),
    intended = unlist(intended$resources[fields], use.names = FALSE),
    reported = unlist(reported$resources[fields], use.names = FALSE),
    difference = reported - intended
  )
}

#' Test whether an object is a separation objectives result
#'
#' @param x Object to test.
#'
#' @return `TRUE` if `x` inherits from `measure_separation_objectives`;
#'   otherwise `FALSE`.
#'
#' @export
is_measure_separation_objectives <- function(x) {
  inherits(x, "measure_separation_objectives")
}

#' @rdname measure_separation_objectives
#' @param x A `measure_separation_objectives` object.
#' @param ... Additional arguments (unused).
#' @export
print.measure_separation_objectives <- function(x, ...) {
  s <- x$summary
  m <- x$method
  cat("<measure_separation_objectives>\n")
  cat(
    "  Status: ",
    s$status,
    " (acceptance_pass = ",
    s$acceptance_pass,
    ", revision = ",
    m$objective_revision,
    ")\n",
    sep = ""
  )
  cat(
    "  Detection: ",
    s$n_detected,
    "/",
    s$n_expected,
    " (deficit = ",
    format(s$count_deficit, digits = 4),
    ", unresolved = ",
    s$n_unresolved,
    ")\n",
    sep = ""
  )
  cat(
    "  Critical Rs (",
    m$width_convention,
    "): ",
    if (is.finite(s$critical_resolution)) {
      format(s$critical_resolution, digits = 5)
    } else {
      "NA"
    },
    " [threshold = ",
    m$min_resolution,
    "]",
    if (!is.na(s$critical_pair)) {
      paste0(" (pair: ", s$critical_pair, ")")
    } else {
      ""
    },
    "\n",
    sep = ""
  )
  if (!is.na(s$n_unassigned)) {
    cat(
      "  Unassigned peaks: ",
      s$n_unassigned,
      if (!is.na(s$unassigned_pair)) {
        paste0(
          " (closest Rs = ",
          format(s$unassigned_resolution, digits = 5),
          ", pair: ",
          s$unassigned_pair,
          if (m$require_unassigned) ", required" else ", reported only",
          ")"
        )
      },
      "\n",
      sep = ""
    )
  }
  cat(
    "  Tier score: ",
    format(s$tier_score, digits = 5),
    " (T1=",
    format(s$tier_1_detection, digits = 4),
    ", T2=",
    format(s$tier_2_separation, digits = 4),
    ", T3=",
    format(s$tier_3_runtime, digits = 4),
    ")\n",
    sep = ""
  )
  if (is.finite(s$gradient_runtime) || is.finite(s$total_solvent_volume)) {
    cat(
      "  Resources: analytical = ",
      format(s$gradient_runtime, digits = 5),
      " ",
      m$time_unit,
      ", total = ",
      format(s$total_instrument_time, digits = 5),
      " ",
      m$time_unit,
      ", solvent = ",
      format(s$total_solvent_volume, digits = 5),
      " ",
      x$resources$volume_unit,
      "\n",
      sep = ""
    )
  }
  invisible(x)
}

#' @rdname measure_separation_objectives
#' @param object A `measure_separation_objectives` object.
#' @export
summary.measure_separation_objectives <- function(object, ...) {
  object$summary
}

#' @rdname measure_separation_objectives
#' @param type Table to return: `"summary"` (default), `"pairs"`,
#'   `"unassigned_pairs"`, `"peaks"`, `"resources"` or `"comparison"`.
#' @importFrom generics tidy
#' @export
tidy.measure_separation_objectives <- function(
  x,
  type = c(
    "summary",
    "pairs",
    "unassigned_pairs",
    "peaks",
    "resources",
    "comparison"
  ),
  ...
) {
  type <- rlang::arg_match(type)
  x[[type]]
}

# ==============================================================================
# Internal auditing & resolution helpers
# ==============================================================================

.audit_objective_peaks <- function(
  peaks,
  width_convention,
  arg = "peaks",
  call = rlang::caller_env()
) {
  if (!"location" %in% names(peaks)) {
    cli::cli_abort(
      "{.arg {arg}} must contain a numeric {.field location} column.",
      call = call
    )
  }
  if (!is.numeric(peaks$location)) {
    cli::cli_abort("{.field {arg}$location} must be numeric.", call = call)
  }

  n <- nrow(peaks)
  peak_id <- if ("peak_id" %in% names(peaks)) {
    as.character(peaks$peak_id)
  } else if ("analyte" %in% names(peaks)) {
    as.character(peaks$analyte)
  } else {
    paste0("P", seq_len(n))
  }

  analyte <- if ("analyte" %in% names(peaks)) {
    as.character(peaks$analyte)
  } else {
    rep(NA_character_, n)
  }

  # Extract declared width strictly according to width_convention so
  # convention-specific columns (fwhm/sigma) take precedence over generic width.
  has_bases <- all(c("left_base", "right_base") %in% names(peaks))
  if (width_convention == "fwhm") {
    if ("fwhm" %in% names(peaks)) {
      raw_width <- as.numeric(peaks$fwhm)
    } else if ("width" %in% names(peaks)) {
      raw_width <- as.numeric(peaks$width)
    } else {
      cli::cli_abort(
        "{.arg {arg}} must provide a {.field fwhm} (or {.field width}) column for {.code width_convention = \"fwhm\"}.",
        call = call
      )
    }
  } else if (width_convention == "sigma") {
    if ("sigma" %in% names(peaks)) {
      raw_width <- as.numeric(peaks$sigma)
    } else if ("width" %in% names(peaks)) {
      raw_width <- as.numeric(peaks$width)
    } else {
      cli::cli_abort(
        "{.arg {arg}} must provide a {.field sigma} (or {.field width}) column for {.code width_convention = \"sigma\"}.",
        call = call
      )
    }
  } else {
    # baseline convention
    if ("width" %in% names(peaks)) {
      raw_width <- as.numeric(peaks$width)
      if (has_bases && anyNA(raw_width)) {
        base_w <- abs(
          as.numeric(peaks$right_base) - as.numeric(peaks$left_base)
        )
        raw_width[is.na(raw_width)] <- base_w[is.na(raw_width)]
      }
    } else if (has_bases) {
      raw_width <- abs(
        as.numeric(peaks$right_base) - as.numeric(peaks$left_base)
      )
    } else {
      cli::cli_abort(
        "{.arg {arg}} must provide a {.field width} column or {.field left_base}/{.field right_base} columns for {.code width_convention = \"baseline\"}.",
        call = call
      )
    }
  }

  # Convert declared width to exact USP baseline width w_b = 4 * sigma
  # FWHM = 2 * sqrt(2 * log(2)) * sigma => w_b = (2 / sqrt(2 * log(2))) * FWHM
  fwhm_to_wb <- 2 / sqrt(2 * log(2))
  baseline_width <- switch(
    width_convention,
    baseline = raw_width,
    fwhm = raw_width * fwhm_to_wb,
    sigma = raw_width * 4
  )

  # Status / unresolved / missing / saturated detection
  raw_status <- if ("status" %in% names(peaks)) {
    tolower(trimws(as.character(peaks$status)))
  } else if ("assignment_status" %in% names(peaks)) {
    tolower(trimws(as.character(peaks$assignment_status)))
  } else if ("outcome" %in% names(peaks)) {
    tolower(trimws(as.character(peaks$outcome)))
  } else {
    rep("ok", n)
  }

  is_missing_status <- raw_status %in%
    c("missing", "missing_peak", "not_detected")
  is_unresolved_status <- raw_status %in%
    c(
      "unresolved",
      "unresolved_ambiguous",
      "unresolved_manual",
      "ambiguous",
      "interfered",
      "interfered_peak",
      "coeluting"
    )

  is_saturated_status <- raw_status %in% c("saturated", "saturated_peak")
  saturated_col <- if ("saturated" %in% names(peaks)) {
    as.logical(peaks$saturated) %in% TRUE
  } else {
    rep(FALSE, n)
  }
  saturated <- saturated_col | is_saturated_status

  source_sha256 <- if ("source_sha256" %in% names(peaks)) {
    as.character(peaks$source_sha256)
  } else {
    rep(NA_character_, n)
  }

  valid_for_res <- is.finite(peaks$location) &
    !is_missing_status &
    !is_unresolved_status &
    !(saturated %in% TRUE) &
    is.finite(baseline_width) &
    baseline_width > 0

  exclusion_reason <- rep(NA_character_, n)
  exclusion_reason[!is.finite(peaks$location) | is_missing_status] <- "missing"
  exclusion_reason[
    is.na(exclusion_reason) & is_unresolved_status
  ] <- "unresolved"
  exclusion_reason[
    is.na(exclusion_reason) & (saturated %in% TRUE)
  ] <- "saturated"
  exclusion_reason[
    is.na(exclusion_reason) & (!is.finite(baseline_width) | baseline_width <= 0)
  ] <- "invalid_width"

  tibble::tibble(
    peak_id = peak_id,
    analyte = analyte,
    location = as.numeric(peaks$location),
    width = raw_width,
    baseline_width = baseline_width,
    status = raw_status,
    saturated = saturated,
    is_missing_status = is_missing_status,
    is_unresolved_status = is_unresolved_status,
    valid_for_resolution = valid_for_res,
    exclusion_reason = exclusion_reason,
    source_sha256 = source_sha256
  )
}

.audit_unassigned_peaks <- function(
  unassigned,
  assigned_ids,
  width_convention,
  call = rlang::caller_env()
) {
  if (nrow(unassigned) == 0L) {
    unassigned <- data.frame(location = double(), width = double())
  }
  others <- .audit_objective_peaks(
    unassigned,
    width_convention,
    arg = "unassigned",
    call = call
  )
  if (any(!is.na(others$analyte) & nzchar(trimws(others$analyte)))) {
    cli::cli_abort(
      "{.arg unassigned} must not name an analyte. Move assigned peaks to {.arg peaks}.",
      call = call
    )
  }
  if (!all(is.finite(others$location)) || any(others$is_missing_status)) {
    cli::cli_abort(
      "Every peak in {.arg unassigned} must have a finite {.field location}.",
      call = call
    )
  }
  if (!"peak_id" %in% names(unassigned)) {
    others$peak_id <- paste0("unassigned-", seq_len(nrow(others)))
  }
  shared <- intersect(others$peak_id, assigned_ids)
  if (length(shared) || anyDuplicated(others$peak_id)) {
    cli::cli_abort(
      "Each {.field peak_id} must be unique across {.arg peaks} and {.arg unassigned}.",
      call = call
    )
  }
  others$analyte <- rep(NA_character_, nrow(others))
  .exclude_censored_peaks(others)
}

# A censored width is only a bound, so it can't support a resolution.
.exclude_censored_peaks <- function(audited) {
  censored <- audited$status %in% c("censored", "censored_peak")
  audited$valid_for_resolution[censored] <- FALSE
  audited$exclusion_reason[censored] <- "censored"
  audited
}

# Compare each assigned peak with the unassigned peaks next to it. A withheld
# panel arrives with no assigned rows and therefore yields no pairs.
.compute_unassigned_separation <- function(
  assigned,
  others,
  width_convention,
  min_resolution
) {
  is_assigned <- c(rep(TRUE, nrow(assigned)), rep(FALSE, nrow(others)))
  combined <- rbind(assigned, others)
  idx <- order(combined$location)
  pairs <- .compute_neighbor_resolutions(
    combined[idx, , drop = FALSE],
    width_convention,
    min_resolution
  )
  mixed <- diff(is_assigned[idx]) != 0
  pairs <- pairs[mixed, , drop = FALSE]

  result <- list(
    pairs = pairs,
    resolution = NA_real_,
    pair = NA_character_,
    separated = if (nrow(assigned) > 0L) TRUE else NA,
    warning = NULL
  )
  if (nrow(pairs) == 0L) {
    return(result)
  }

  # A measured shortfall is decisive even when another neighbor is unknown.
  unknown <- !is.finite(pairs$resolution)
  short <- any(pairs$resolution < min_resolution, na.rm = TRUE)
  worst <- if (short || !any(unknown)) {
    which.min(pairs$resolution)
  } else {
    which(unknown)[[1L]]
  }
  result$resolution <- pairs$resolution[[worst]]
  result$pair <- paste0(pairs$peak_1[[worst]], "|", pairs$peak_2[[worst]])
  result$separated <- if (short) {
    FALSE
  } else if (any(unknown)) {
    NA
  } else {
    TRUE
  }
  result$warning <- c(
    if (short) "unassigned_neighbor_below_min_resolution",
    if (any(unknown)) "unassigned_neighbor_resolution_unknown"
  )
  result
}

.compute_neighbor_resolutions <- function(
  eluting,
  width_convention,
  min_resolution
) {
  n <- nrow(eluting)
  if (n < 2L) {
    return(tibble::tibble(
      peak_1 = character(),
      peak_2 = character(),
      analyte_1 = character(),
      analyte_2 = character(),
      rt_1 = double(),
      rt_2 = double(),
      width_1 = double(),
      width_2 = double(),
      baseline_width_1 = double(),
      baseline_width_2 = double(),
      width_convention = character(),
      resolution = double(),
      resolved = logical(),
      pair_status = character()
    ))
  }

  rows <- vector("list", n - 1L)
  for (i in seq_len(n - 1L)) {
    ok1 <- isTRUE(eluting$valid_for_resolution[[i]])
    ok2 <- isTRUE(eluting$valid_for_resolution[[i + 1L]])

    if (ok1 && ok2) {
      dt <- eluting$location[[i + 1L]] - eluting$location[[i]]
      wb_sum <- eluting$baseline_width[[i]] + eluting$baseline_width[[i + 1L]]
      rs <- 2 * dt / wb_sum
      p_stat <- "ok"
      is_res <- is.finite(rs) && rs >= min_resolution
    } else {
      rs <- NA_real_
      is_res <- NA
      reasons <- stats::na.omit(c(
        eluting$exclusion_reason[[i]],
        eluting$exclusion_reason[[i + 1L]]
      ))
      p_stat <- if ("unresolved" %in% reasons) {
        "unresolved_peak"
      } else if ("saturated" %in% reasons) {
        "saturated_peak"
      } else {
        "censored_or_invalid_width"
      }
    }

    rows[[i]] <- tibble::tibble(
      peak_1 = eluting$peak_id[[i]],
      peak_2 = eluting$peak_id[[i + 1L]],
      analyte_1 = eluting$analyte[[i]],
      analyte_2 = eluting$analyte[[i + 1L]],
      rt_1 = eluting$location[[i]],
      rt_2 = eluting$location[[i + 1L]],
      width_1 = eluting$width[[i]],
      width_2 = eluting$width[[i + 1L]],
      baseline_width_1 = eluting$baseline_width[[i]],
      baseline_width_2 = eluting$baseline_width[[i + 1L]],
      width_convention = width_convention,
      resolution = rs,
      resolved = is_res,
      pair_status = p_stat
    )
  }
  purrr::list_rbind(rows)
}

.compute_target_separation <- function(eluting, pairs_tbl, target_analyte) {
  if (is.null(target_analyte)) {
    return(list(
      target_detected = TRUE,
      left_resolution = NA_real_,
      right_resolution = NA_real_,
      target_critical_resolution = NA_real_,
      warning = NULL
    ))
  }

  hits <- which(!is.na(eluting$analyte) & eluting$analyte == target_analyte)
  if (length(hits) == 0L) {
    return(list(
      target_detected = FALSE,
      left_resolution = NA_real_,
      right_resolution = NA_real_,
      target_critical_resolution = NA_real_,
      warning = "target_analyte_not_detected"
    ))
  }
  if (length(hits) > 1L) {
    return(list(
      target_detected = FALSE,
      left_resolution = NA_real_,
      right_resolution = NA_real_,
      target_critical_resolution = NA_real_,
      warning = "duplicate_target_analyte_peaks"
    ))
  }

  idx <- hits[[1L]]
  n <- nrow(eluting)
  if (!isTRUE(eluting$valid_for_resolution[[idx]])) {
    return(list(
      target_detected = FALSE,
      left_resolution = NA_real_,
      right_resolution = NA_real_,
      target_critical_resolution = NA_real_,
      warning = "target_analyte_invalid_or_unresolved"
    ))
  }

  if (nrow(pairs_tbl) == 0L) {
    return(list(
      target_detected = TRUE,
      left_resolution = NA_real_,
      right_resolution = NA_real_,
      target_critical_resolution = NA_real_,
      warning = if (n == 1L) "target_analyte_has_no_neighbors" else NULL
    ))
  }

  left_rs <- if (idx > 1L) pairs_tbl$resolution[[idx - 1L]] else NA_real_
  right_rs <- if (idx < n) pairs_tbl$resolution[[idx]] else NA_real_

  # Neighbor indices that exist for this target
  has_left <- idx > 1L
  has_right <- idx < n
  left_missing_res <- has_left && !is.finite(left_rs)
  right_missing_res <- has_right && !is.finite(right_rs)

  if (left_missing_res || right_missing_res) {
    return(list(
      target_detected = TRUE,
      left_resolution = left_rs,
      right_resolution = right_rs,
      target_critical_resolution = NA_real_,
      warning = "target_neighbor_censored_or_unresolved"
    ))
  }

  avail <- c(if (has_left) left_rs, if (has_right) right_rs)
  list(
    target_detected = TRUE,
    left_resolution = left_rs,
    right_resolution = right_rs,
    target_critical_resolution = min(avail),
    warning = NULL
  )
}
