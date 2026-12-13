#' Evaluate chromatographic separation of targeted MS1 signals
#'
#' Measure one peak per required candidate in its own retention window.
#' Assess the least separated neighboring pair in observed elution order,
#' retaining the extracted ion chromatograms (XICs) and contributing scans.
#' A pass applies only to these signals under the declared rule. It does
#' not establish compound identity or separation from unmeasured impurities.
#'
#' @inheritParams measure_ms_targets
#' @inheritParams measure_separation_objectives
#' @inheritParams measure_ms_coherence
#' @param targets A data frame as in [measure_ms_targets()] with at least
#'   two rows, one unique `candidate_id` per row, and numeric `time_min` and
#'   `time_max` columns. These closed windows use the MS stream's time unit.
#'   Each row declares one required ion. Use [measure_ms_coherence()] to
#'   investigate companion ions before choosing the panel.
#' @param min_resolution Required positive threshold for the minimum
#'   neighboring resolution. Equality passes. Specify a method-specific value.
#' @param method_program Optional [measure_gradient_program()] on the same
#'   time axis as the selected stream, with time zero at program start.
#'   Every measured apex must fall within the analytical runtime. Flush,
#'   equilibration and detector delay do not extend this interval.
#' @param max_runtime,runtime_reference Optional runtime limit and utility
#'   scale in the stream's time unit. Both require a declared `method_program`.
#'   A run's last detected peak alone cannot establish its duration.
#' @param objective_revision Identifier for the rules used to assess this panel.
#'
#' @details
#' The baseline in each window is the higher endpoint. A unique interior
#' maximum must meet both the raw height and baseline-relative prominence
#' thresholds. The width at half prominence (FWHM) uses linear interpolation
#' on the observed time grid. For two eligible signals the resolution is
#' `sqrt(2 * log(2)) * abs(t2 - t1) / (fwhm1 + fwhm2)`. This uses the
#' Gaussian conversion to equivalent baseline widths in
#' [measure_separation_objectives()]. It does not fit a Gaussian.
#'
#' Two distinct traces with the same apex time have zero resolution.
#' Shared positive centroids make the assignment ambiguous. If any required
#' signal is absent, ambiguous, saturated or lacks a usable width, the panel
#' fails and no neighboring pairs are inferred. Unknown saturation is
#' flagged for review and does not exclude a peak.
#'
#' The [worked MM8 comparison](https://github.com/JamesHWade/measure/tree/main/tools/chromatography)
#' includes a measured example and an independent Pyteomics calculation.
#'
#' @return A [measure_separation_objectives()] result with the full target
#'   analysis in `evidence`. Its `summary` and `traces` follow input order.
#'   The elution-ordered `peaks` table links to them by `target_row` and
#'   records the original `apex_scan_id`, ion, extraction and shape statuses.
#'   `summary$saturation_unknown` flags any unassessed saturation in the
#'   selected traces. `method` records the prominence cutoff and any supplied
#'   gradient program. Resource costs remain unknown without that program.
#' @references [IUPAC Gold Book, peak resolution](https://goldbook.iupac.org/terms/view/P04465)
#' @examplesIf requireNamespace("xml2", quietly = TRUE)
#' path <- system.file("extdata", "centroid-ms1.mzML", package = "measure")
#' run <- measure_read_mzml(path, "sample", "injection", "ms", "ms1", "file")
#' targets <- data.frame(
#'   candidate_id = c("signal", "control"), ion_id = c("A", "B"),
#'   mz = c(100, 105), time_min = 0, time_max = 5
#' )
#' result <- measure_ms_separation(
#'   run, "ms1", "positive", targets,
#'   tolerance = 0.01, tolerance_unit = "mz", min_resolution = 1.5
#' )
#' result$peaks[c("analyte", "apex_scan_id", "width", "extraction_status")]
#' result$summary[c("acceptance_pass", "critical_resolution")]
#' @export
measure_ms_separation <- function(
  x,
  stream_id,
  polarity,
  targets,
  ...,
  tolerance,
  tolerance_unit,
  min_resolution,
  min_height = 0,
  min_prominence = 0,
  method_program = NULL,
  max_runtime = NULL,
  runtime_reference = NULL,
  objective_revision = "ms-separation-v1"
) {
  rlang::check_dots_empty()
  targets <- .ms_targets_validate_targets(targets)
  if (nrow(targets) < 2L || anyDuplicated(targets$candidate_id)) {
    cli::cli_abort(
      "{.arg targets} must have at least two rows and one unique {.field candidate_id} per row."
    )
  }
  for (field in c("time_min", "time_max")) {
    .ms_targets_validate_numeric(
      targets[[field]],
      paste0("targets$", field),
      length = nrow(targets)
    )
  }
  if (any(targets$time_min >= targets$time_max)) {
    cli::cli_abort(
      "Each {.field time_min} must be less than {.field time_max}."
    )
  }
  if (
    is.null(method_program) &&
      (!is.null(max_runtime) || !is.null(runtime_reference))
  ) {
    cli::cli_abort(
      "Runtime constraints and utility require a {.arg method_program}."
    )
  }
  min_prominence <- .ms_targets_validate_numeric(
    min_prominence,
    "min_prominence",
    length = 1L,
    nonnegative = TRUE
  )
  evidence <- .ms_targets_by_window(
    x,
    stream_id,
    polarity,
    targets,
    time_ranges = Map(c, targets$time_min, targets$time_max),
    tolerance = tolerance,
    tolerance_unit = tolerance_unit,
    min_height = min_height
  )
  signals <- evidence$summary
  source <- evidence$processing$targets$trace_processing[[1L]]

  # Keep the observed shape even when it cannot support a decision.
  status <- rep("unresolved", nrow(signals))
  status[
    signals$status %in% c("missing", "no_evidence", "below_threshold")
  ] <- "missing"
  status[signals$status == "saturated"] <- "saturated"
  single <- signals$status == "detected" & signals$shape_status == "single_peak"
  status[single & signals$prominence < min_prominence] <- "not_detected"
  status[single & signals$prominence >= min_prominence] <- "ok"

  peaks <- tibble::tibble(
    peak_id = signals$candidate_id,
    analyte = signals$candidate_id,
    location = signals$apex_time,
    fwhm = signals$fwhm,
    status = status,
    source_sha256 = source$source_sha256
  )
  result <- measure_separation_objectives(
    peaks,
    width_convention = "fwhm",
    expected_analytes = targets$candidate_id,
    require_complete = TRUE,
    method_program = method_program,
    min_resolution = min_resolution,
    max_runtime = max_runtime,
    runtime_reference = runtime_reference,
    time_unit = source$time_unit,
    objective_revision = objective_revision
  )
  if (!is.null(method_program)) {
    observed <- signals$apex_time[is.finite(signals$apex_time)]
    if (any(observed < 0 | observed > result$resources$gradient_runtime)) {
      cli::cli_abort(
        "Measured apex times must fall within the analytical runtime of {.arg method_program}."
      )
    }
  }
  idx <- match(result$peaks$peak_id, signals$candidate_id)
  result$peaks$target_row <- idx
  result$peaks$ion_id <- signals$ion_id[idx]
  result$peaks$apex_scan_id <- signals$apex_scan_id[idx]
  result$peaks$extraction_status <- signals$status[idx]
  result$peaks$shape_status <- signals$shape_status[idx]
  result$peaks$saturation_unknown <- signals$saturation_unknown[idx]
  result$summary$saturation_unknown <- any(signals$saturation_unknown)
  result$method$min_prominence <- min_prominence
  result$method$program <- method_program
  result$evidence <- evidence
  result
}
