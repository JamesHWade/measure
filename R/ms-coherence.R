#' Compare targeted MS1 ion traces with a chosen peak
#'
#' Select an anchor ion and test whether other ions peak at a similar time
#' and follow a similar intensity profile. Keep the original apex scan and
#' the evidence for every target, including those excluded from the reduced
#' spectrum. Coelution alone does not establish molecular identity.
#'
#' @inheritParams measure_ms_targets
#' @param targets A target table as in [measure_ms_targets()]. Each `ion_id`
#'   must be unique across the panel so the anchor is unambiguous.
#' @param anchor One exact `ion_id` from `targets`.
#' @param max_apex_delta Maximum absolute apex-time difference in the stream's
#'   time unit, finite and nonnegative.
#' @param min_cosine Minimum cosine similarity of the two traces, from 0 to 1.
#' @param min_prominence Minimum height above the higher endpoint of the trace,
#'   finite and nonnegative, in the same units as `min_height`.
#'
#' @details
#' Each ion must pass [measure_ms_targets()] with a single peak and a
#' measurable width in the selected window. Targets sharing positive raw
#' points with a different candidate remain ambiguous. Within one candidate,
#' overlapping ions that reuse positive points are excluded as `shared_points`.
#' Unknown saturation is retained for review. No inference is made about
#' ions outside the declared panel.
#'
#' For eligible traces, subtract each trace's higher endpoint and clip
#' negative values to zero. The cosine is the dot product divided by the
#' product of the Euclidean norms, giving each selected scan equal weight.
#' There is no interpolation or time alignment in this comparison. A trace
#' must pass both inclusive thresholds and contribute positive raw signal at
#' the anchor scan. No ion is retained if the anchor fails.
#'
#' @return A list containing
#' * `summary`, the peak-shape summary from [measure_ms_targets()] with
#'   absolute `apex_delta`, `cosine`, `decision` and logical `included`.
#'   The time difference is reported whenever both apex times are available.
#'   The cosine requires two eligible traces.
#'   The decision keeps non-detection and ambiguity statuses, then checks
#'   peak shape, shared points, prominence, anchor availability, apex timing,
#'   cosine and signal at the anchor scan, in that order. Only `anchor` and
#'   `included` pass.
#' * `spectrum`, a table in input order with the retained `ion_id`, declared
#'   target `mz` and raw summed `intensity` **at the anchor scan**. Coordinates
#'   describe target windows. Use the original scan for measured centroids.
#' * `apex_scan`, the original scan row for the anchor's observed apex, or
#'   zero rows if it has no apex.
#' * `traces` and `processing`, the XICs and processing declarations, including
#'   thresholds and the underlying target analysis.
#'
#' @examplesIf requireNamespace("xml2", quietly = TRUE)
#' path <- system.file("extdata", "centroid-ms1.mzML", package = "measure")
#' run <- measure_read_mzml(path, "sample", "injection", "ms", "ms1", "file")
#' targets <- data.frame(
#'   candidate_id = c("unknown", "background"),
#'   ion_id = c("signal", "control"), mz = c(100, 120)
#' )
#' review <- measure_ms_coherence(
#'   run, "ms1", "positive", targets, c(0, 5),
#'   anchor = "signal", tolerance = 0.01, tolerance_unit = "mz",
#'   max_apex_delta = 1, min_cosine = 0.95
#' )
#' review$summary[c("ion_id", "decision", "included")]
#' review$spectrum
#' @export
measure_ms_coherence <- function(
  x,
  stream_id,
  polarity,
  targets,
  time_range,
  ...,
  anchor,
  tolerance,
  tolerance_unit,
  max_apex_delta,
  min_cosine,
  min_prominence = 0,
  min_height = 0
) {
  rlang::check_dots_empty()
  .ms_trace_validate_text_selector(anchor, "anchor")
  max_apex_delta <- .ms_targets_validate_numeric(
    max_apex_delta,
    "max_apex_delta",
    length = 1L,
    nonnegative = TRUE
  )
  min_cosine <- .ms_targets_validate_numeric(
    min_cosine,
    "min_cosine",
    length = 1L,
    nonnegative = TRUE
  )
  if (min_cosine > 1) {
    .ms_targets_abort("`min_cosine` must be between 0 and 1.")
  }
  min_prominence <- .ms_targets_validate_numeric(
    min_prominence,
    "min_prominence",
    length = 1L,
    nonnegative = TRUE
  )
  targets <- .ms_targets_validate_targets(targets)
  if (anyDuplicated(targets$ion_id) || !anchor %in% targets$ion_id) {
    .ms_targets_abort(
      "`ion_id` must be unique and include the requested `anchor`."
    )
  }
  reserved <- c("apex_delta", "cosine", "decision", "included")
  if (any(reserved %in% names(targets))) {
    .ms_targets_abort("Target labels cannot replace coherence summary columns.")
  }

  review <- measure_ms_targets(
    x,
    stream_id,
    polarity,
    targets,
    time_range,
    tolerance = tolerance,
    tolerance_unit = tolerance_unit,
    min_height = min_height,
    peak_shape = TRUE
  )
  summary <- review$summary
  ref <- match(anchor, summary$ion_id)
  apex_id <- summary$apex_scan_id[[ref]]
  apex_scan <- x$scans[which(x$scans$scan_id == apex_id), , drop = FALSE]
  links <- summary$point_links
  shared <- .ms_shared_points(x, links)
  decision <- summary$status
  for (i in which(decision == "detected")) {
    if (summary$shape_status[[i]] != "single_peak") {
      decision[[i]] <- summary$shape_status[[i]]
    } else if (shared[[i]]) {
      decision[[i]] <- "shared_points"
    } else if (summary$prominence[[i]] < min_prominence) {
      decision[[i]] <- "low_prominence"
    }
  }

  cosine <- intensity <- rep(NA_real_, nrow(summary))
  delta <- abs(summary$apex_time - summary$apex_time[[ref]])
  eligible <- which(decision == "detected")
  if (ref %in% eligible) {
    scan <- match(apex_id, links[[ref]]$scan_id)
    profile <- function(i) {
      signal <- pmax(links[[i]]$value - summary$baseline[[i]], 0)
      signal / summary$prominence[[i]]
    }
    reference <- profile(ref)
    for (i in eligible) {
      signal <- profile(i)
      intensity[[i]] <- links[[i]]$value[[scan]]
      cosine[[i]] <- min(
        1,
        sum(reference * signal) /
          sqrt(sum(reference^2) * sum(signal^2))
      )
      decision[[i]] <- if (i == ref) {
        "anchor"
      } else if (delta[[i]] > max_apex_delta) {
        "apex_mismatch"
      } else if (cosine[[i]] < min_cosine) {
        "shape_mismatch"
      } else if (intensity[[i]] == 0) {
        "no_anchor_signal"
      } else {
        "included"
      }
    }
  } else {
    decision[eligible] <- "anchor_unavailable"
  }

  summary$apex_delta <- delta
  summary$cosine <- cosine
  summary$decision <- decision
  summary$included <- decision %in% c("anchor", "included")
  spectrum <- tibble::tibble(
    ion_id = summary$ion_id,
    mz = summary$mz,
    intensity = intensity
  )
  list(
    summary = summary,
    spectrum = spectrum[summary$included, ],
    apex_scan = apex_scan,
    traces = review$traces,
    processing = list(
      version = 1L,
      operation = "ms1_peak_coherence",
      anchor = anchor,
      max_apex_delta = max_apex_delta,
      min_cosine = min_cosine,
      min_prominence = min_prominence,
      thresholds = "inclusive",
      cosine = "equal_scan_weight_above_higher_endpoint_clipped_at_zero",
      spectrum = "declared_mz_raw_xic_at_anchor_apex",
      identity_claim = "none",
      target_analysis = review$processing
    )
  )
}

.ms_shared_points <- function(x, links) {
  # Each key occurs once per target. Reuse even within a single candidate
  # would count a measured centroid twice in the reduced spectrum.
  keys <- lapply(links, function(trace) {
    .ms_targets_point_keys(x, trace, seq_len(nrow(trace)))
  })
  points <- unlist(keys, use.names = FALSE)
  repeated <- points[duplicated(points)]
  vapply(keys, \(key) any(key %in% repeated), logical(1))
}
