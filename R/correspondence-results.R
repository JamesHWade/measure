#' Calculate concentrations for a tracked compound
#'
#' Apply a calibration to one track from [measure_correspondence()]. Each run
#' uses the peak assigned to the track, wherever it eluted. A run whose
#' assignment is unresolved gets no concentration.
#'
#' @param correspondence A [measure_correspondence()] result, optionally
#'   revised with [measure_correspondence_revise()].
#' @param track_id One track identifier in `summary(correspondence)`.
#' @param calibration A [measure_calibration_fit()] result. Its response must
#'   be `area` or `height`, measured the same way as in the correspondence.
#' @param ... Reserved; must be empty.
#' @param dilution_factor One positive number for every run, or a vector named
#'   by run ID. The reported concentration is multiplied by it.
#' @param lloq,uloq Quantitation limits for the measured solution. They default
#'   to the lowest positive and the highest calibration standard.
#'
#' @details
#' The calibration should come from the compound in this track. measure cannot
#' check that. For an unknown compound, the result is the concentration of the
#' calibration compound that would give the same signal.
#'
#' @return A tibble with one row per run. `outcome` is one of:
#'
#'   * `"ok"`: within the quantitation limits.
#'   * `"below_lloq"` or `"above_uloq"`: `estimated_conc` is given and
#'     `reported_conc` is missing.
#'   * `"missing_peak"`: no peak was assigned and none is in question.
#'   * `"unresolved"`: a match is ambiguous, in conflict or was removed by
#'     hand. No response or concentration is given.
#'   * `"not_quantified"`: the peak has no response, or the curve gives no
#'     concentration for it.
#'
#'   The other columns give the peak, its response, the source, the evidence
#'   level, and the revisions of the correspondence and calibration. Revising
#'   the correspondence does not change a result you already have.
#'
#' @seealso [measure_correspondence_peaks()] prepares the peaks of one run for
#'   [measure_separation_objectives()]. [measure_quantify_batch()] finds and
#'   quantifies peaks in a fixed time window.
#' @examples
#' uv <- list(A = c(0.1, 0.9, 0.4), B = c(0.8, 0.2, 0.1))
#' peaks <- tibble::tibble(
#'   run_id = c("r1", "r1", "r2", "r2"), feature_id = c("p1", "p2", "p1", "p2"),
#'   location = c(4, 5, 4, 5), area = c(100, 200, 210, 90),
#'   uv_spectrum = uv[c("A", "B", "B", "A")]
#' )
#' tracked <- measure_correspondence(peaks, rt_sigma = 2, min_uv_cosine = 0.9)
#' standards <- data.frame(conc = c(1, 5, 10, 20), area = c(21, 99, 202, 399))
#' curve <- measure_calibration_fit(standards, area ~ conc)
#' measure_correspondence_quantify(
#'   tracked, tracked$assignments$track_id[[1]], curve
#' )[c("run_id", "feature_id", "location", "reported_conc", "outcome")]
#' @export
measure_correspondence_quantify <- function(
  correspondence,
  track_id,
  calibration,
  ...,
  dilution_factor = 1,
  lloq = NULL,
  uloq = NULL
) {
  rlang::check_dots_empty()
  .correspondence_check(correspondence)
  rlang::check_string(track_id, allow_empty = FALSE)
  if (!is_measure_calibration(calibration)) {
    cli::cli_abort(
      "{.arg calibration} must be a {.cls measure_calibration} object."
    )
  }
  response <- calibration$response_col
  if (!response %in% c("area", "height")) {
    cli::cli_abort(c(
      "The calibration response must be {.field area} or {.field height}.",
      x = "It is {.field {response}}."
    ))
  }
  runs <- unique(correspondence$assignments$run_id)
  dilution_factor <- .correspondence_dilution(dilution_factor, runs)

  standards <- calibration$data[[calibration$conc_col]]
  lloq <- lloq %||% min(standards[standards > 0])
  uloq <- uloq %||% max(standards)
  rlang::check_number_decimal(lloq, min = 0, allow_infinite = FALSE)
  rlang::check_number_decimal(uloq, min = 0, allow_infinite = FALSE)
  if (lloq >= uloq) {
    cli::cli_abort("{.arg lloq} must be less than {.arg uloq}.")
  }

  track <- .correspondence_track(correspondence, track_id, runs)
  cells <- track$cells
  hit <- track$hit
  observed <- track$status == "observed"
  signal <- ifelse(observed, hit[[response]], NA_real_)
  estimate <- rep(NA_real_, length(runs))
  usable <- is.finite(signal)
  if (any(usable)) {
    estimate[usable] <- measure_calibration_predict(
      calibration,
      stats::setNames(tibble::tibble(signal[usable]), response)
    )$.pred_conc
    estimate[!is.finite(estimate)] <- NA_real_
  }

  outcome <- rep("ok", length(runs))
  outcome[which(estimate < lloq)] <- "below_lloq"
  outcome[which(estimate > uloq)] <- "above_uloq"
  outcome[is.na(estimate)] <- "not_quantified"
  outcome[track$status == "missing"] <- "missing_peak"
  outcome[track$status == "unresolved"] <- "unresolved"

  tibble::tibble(
    run_id = runs,
    track_id = track_id,
    analyte_label = cells$analyte_label,
    reference_analyte_id = cells$reference_analyte_id,
    record_level = cells$record_level,
    feature_id = ifelse(observed, hit$feature_id, NA_character_),
    location = ifelse(observed, hit$location, NA_real_),
    response_type = response,
    response = signal,
    estimated_conc = estimate,
    dilution_factor = dilution_factor,
    reported_conc = ifelse(
      outcome == "ok",
      estimate * dilution_factor,
      NA_real_
    ),
    conc_unit = calibration$conc_unit %||% NA_character_,
    outcome = outcome,
    assignment_status = cells$assignment_status,
    conflict_flag = hit$conflict_flag,
    lloq = lloq,
    uloq = uloq,
    calibration_revision = calibration$revision %||% NA_character_,
    correspondence_revision = correspondence$method$assignment_revision,
    source_id = hit$source_id,
    source_sha256 = hit$source_sha256
  )
}

#' Prepare the tracked peaks of one run for separation objectives
#'
#' Sort the peaks of one run into the compounds you expect and everything else.
#' The two tables go straight to [measure_separation_objectives()]. A compound
#' whose assignment is unresolved is left out of the expected peaks, so the
#' objective treats it as missing instead of trusting a guess.
#'
#' @inheritParams measure_correspondence_quantify
#' @param run_id One run identifier in the correspondence.
#' @param analytes A character vector of track IDs, named by compound:
#'   `c(caffeine = "TRACK_001")`.
#'
#' @return A list with three tibbles:
#'
#'   * `peaks`: the resolved peaks of the named compounds, with `peak_id`,
#'     `analyte`, `location`, `width`, `area` and `height`.
#'   * `unassigned`: every other peak in the run, without a compound name.
#'     `reason` is `"other_track"`, `"unresolved"` or `"conflict"`.
#'   * `status`: `"observed"`, `"missing"` or `"unresolved"` for each compound,
#'     with the correspondence revision.
#'
#' @seealso [measure_correspondence_quantify()]
#' @examples
#' uv <- list(A = c(0.1, 0.9, 0.4), B = c(0.8, 0.2, 0.1))
#' peaks <- tibble::tibble(
#'   run_id = c("r1", "r1", "r2", "r2"), feature_id = c("p1", "p2", "p1", "p2"),
#'   location = c(4, 5, 4, 5), width = 0.4,
#'   uv_spectrum = uv[c("A", "B", "B", "A")]
#' )
#' tracked <- measure_correspondence(peaks, rt_sigma = 2, min_uv_cosine = 0.9)
#' tracks <- stats::setNames(tracked$assignments$track_id[1:2], c("A", "B"))
#' run <- measure_correspondence_peaks(tracked, "r2", tracks)
#' run$peaks[c("analyte", "peak_id", "location")]
#' measure_separation_objectives(
#'   run$peaks,
#'   expected_analytes = names(tracks),
#'   require_complete = TRUE,
#'   unassigned = run$unassigned
#' )
#' @export
measure_correspondence_peaks <- function(correspondence, run_id, analytes) {
  .correspondence_check(correspondence)
  assignments <- correspondence$assignments
  rlang::check_string(run_id, allow_empty = FALSE)
  if (!run_id %in% assignments$run_id) {
    cli::cli_abort("Run {.val {run_id}} was not found in correspondence.")
  }
  valid <- is.character(analytes) &&
    length(analytes) > 0L &&
    rlang::is_named(analytes) &&
    !anyNA(analytes) &&
    !anyDuplicated(analytes) &&
    !anyDuplicated(names(analytes))
  if (!valid) {
    cli::cli_abort(
      "{.arg analytes} must be unique track IDs with unique compound names."
    )
  }

  runs <- unique(assignments$run_id)
  cell <- match(run_id, runs)
  tracks <- lapply(unname(analytes), function(id) {
    .correspondence_track(correspondence, id, runs)
  })
  status <- vapply(tracks, function(x) x$status[[cell]], character(1))
  features <- vapply(tracks, function(x) x$hit$feature_id[[cell]], character(1))
  features[status != "observed"] <- NA_character_

  own <- assignments[assignments$run_id == run_id, ]
  own <- own[order(own$location), ]
  analyte <- names(analytes)[match(own$feature_id, features)]
  table <- tibble::tibble(
    peak_id = own$feature_id,
    location = own$location,
    width = own$width,
    area = own$area,
    height = own$height,
    track_id = own$track_id,
    source_id = own$source_id,
    source_sha256 = own$source_sha256
  )
  reason <- ifelse(is.na(own$track_id), "unresolved", "other_track")
  reason[!is.na(own$track_id) & own$track_id %in% analytes] <- "conflict"
  expected <- !is.na(analyte)
  list(
    peaks = tibble::add_column(
      table[expected, ],
      analyte = analyte[expected],
      .after = "peak_id"
    ),
    unassigned = tibble::add_column(
      table[!expected, ],
      reason = reason[!expected],
      .after = "peak_id"
    ),
    status = tibble::tibble(
      analyte = names(analytes),
      track_id = unname(analytes),
      status = status,
      correspondence_revision = correspondence$method$assignment_revision
    )
  )
}

.correspondence_check <- function(correspondence) {
  if (!is_measure_correspondence(correspondence)) {
    cli::cli_abort(
      "Supply a {.cls measure_correspondence} object.",
      call = rlang::caller_env()
    )
  }
  if (nrow(correspondence$tracks) == 0L) {
    cli::cli_abort(
      "The correspondence has no resolved tracks.",
      call = rlang::caller_env()
    )
  }
  invisible(correspondence)
}

.correspondence_dilution <- function(x, runs) {
  rlang::local_error_call(rlang::caller_env())
  if (!is.numeric(x) || !all(is.finite(x)) || any(x <= 0)) {
    cli::cli_abort("{.arg dilution_factor} must be positive and finite.")
  }
  if (is.null(names(x)) && length(x) == 1L) {
    return(rep(as.numeric(x), length(runs)))
  }
  if (anyDuplicated(names(x)) || !setequal(names(x), runs)) {
    cli::cli_abort(
      "Name {.arg dilution_factor} with every run ID exactly once."
    )
  }
  as.numeric(x[runs])
}
