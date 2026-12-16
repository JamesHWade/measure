#' Which peaks will be hardest to separate on a new LC gradient?
#'
#' Predict the time and width of each peak, then calculate resolution
#' for each pair of neighbors in elution order. The lowest resolution
#' determines whether all the pairs meet your threshold.
#'
#' @param fits A list with one [measure_retention_width_fit()] per target.
#'   Targets are matched by the analyte ID in the underlying retention fit.
#'   List names and order are ignored.
#' @param method One [measure_retention_method()] compatible with each fit.
#' @param expected_analytes A character vector of at least two distinct,
#'   nonempty analyte IDs. Supply the full set of targets to compare.
#' @param min_resolution Smallest acceptable resolution for a pair.
#'   Choose a positive finite value appropriate for your method.
#'
#' @details
#' [measure_separation_objectives()] converts predicted FWHM in minutes to
#' Gaussian baseline width and calculates resolution between adjacent targets.
#' For Gaussian peaks, the baseline width is
#' \eqn{2\,\mathrm{FWHM}/\sqrt{2\ln(2)}}. Tied times give zero resolution.
#' An expected peak outside the acquisition window has an unknown position.
#' The result then has no pairs and both
#' `critical_resolution` and `meets_threshold` are `NA`.
#'
#' Check `summary$complete` first. Even when every peak elutes, the
#' gradient may take you beyond the training data. Look in `peaks` for
#' `extrapolated` (retention) and `width_extrapolated` (nominal width).
#' For quadratic fits, also inspect `outside_hull` and `increasing_k`.
#'
#' This comparison leaves out unmodeled peaks and peak asymmetry.
#' The standard errors in `peaks` describe individual time and width
#' estimates under the assumed models and timing. They don't tell you
#' how uncertain the resolution is. Check the prediction against measured
#' peaks before using it to accept a method.
#'
#' @return A list containing the input `method` and three tables marked
#'   with `evidence = "predicted"`.
#'   * `summary` records method identifiers, expected and eluted counts,
#'     completeness and the number of eluted targets flagged by either
#'     model as extrapolated. `meets_threshold` is `TRUE` if the unrounded
#'     `critical_resolution` is at least `min_resolution`.
#'   * `peaks` contains all width and retention predictions in the order
#'     supplied in `expected_analytes`.
#'   * `pairs` contains adjacent targets in elution order, breaking ties
#'     by analyte ID.
#'
#' @seealso
#' `vignette("lc-separation")` shows how to check a prediction against
#' measured peaks with [measure_separation_objectives()].
#'
#' @examples
#' example_method <- function(id, fraction, end = 15) {
#'   program <- measure_gradient_program(
#'     data.frame(time = c(0, end), A = 1 - fraction, B = fraction),
#'     flow_rate = 0.5, temperature = 30, detector_delay = 0.125,
#'     column_id = "C18", instrument_id = "LC-1", method_id = id
#'   )
#'   measure_retention_method(program, "B", "water-ACN", 0.5, 0.25)
#' }
#' example_fit <- function(analyte, ln_k0) {
#'   fractions <- c(0.2, 0.3, 0.4, 0.5)
#'   methods <- Map(
#'     example_method, LETTERS[seq_along(fractions)], fractions
#'   )
#'   adjusted <- 0.5 * exp(ln_k0 - 8 * fractions)
#'   observations <- data.frame(
#'     run_id = paste0(analyte, seq_along(fractions)),
#'     method_id = LETTERS[seq_along(fractions)], method_revision = "method-v1",
#'     analyte_id = analyte, source_id = "constructed",
#'     assignment_revision = "review-1", feature_id = paste0("p", seq_along(fractions)),
#'     status = "observed", location = 0.625 + adjusted, time_unit = "min",
#'     fwhm_min = sqrt(8 * log(2)) * (0.5 + adjusted) / 100
#'   )
#'   measure_retention_width_fit(measure_retention_fit(observations, methods))
#' }
#' fits <- list(example_fit("target", 4), example_fit("impurity", 4.2))
#' held_out <- example_method("held-out", 0.35)
#' measure_predict_separation(fits, held_out, c("target", "impurity"))$summary
#' @export
measure_predict_separation <- function(
  fits,
  method,
  expected_analytes,
  min_resolution = 1.5
) {
  if (!inherits(method, "measure_retention_method")) {
    cli::cli_abort(
      "Supply one {.fn measure_retention_method} in {.arg method}."
    )
  }
  expected <- unname(expected_analytes)
  if (
    !is.character(expected) ||
      !is.null(dim(expected)) ||
      length(expected) < 2L ||
      anyNA(expected) ||
      !all(nzchar(trimws(expected))) ||
      anyDuplicated(expected)
  ) {
    cli::cli_abort(
      "{.arg expected_analytes} must contain at least two distinct, non-empty character IDs."
    )
  }
  if (
    !is.list(fits) ||
      length(fits) != length(expected) ||
      !all(vapply(fits, inherits, logical(1), "measure_retention_width_fit"))
  ) {
    cli::cli_abort(
      "Supply exactly one {.cls measure_retention_width_fit} per expected analyte."
    )
  }
  ids <- vapply(fits, function(x) x$retention$analyte_id, character(1))
  if (!setequal(ids, expected)) {
    cli::cli_abort(
      "The width fits must contain exactly one fit for each {.arg expected_analytes} ID."
    )
  }
  predictions <- lapply(
    fits[match(expected, ids)],
    stats::predict,
    newdata = method
  ) |>
    purrr::list_rbind()
  predictions$evidence <- "predicted"

  # The objective sorts by time. Preorder by ID for reproducible ties.
  eluted <- predictions$status == "eluted"
  peaks <- tibble::tibble(
    peak_id = predictions$analyte_id,
    analyte = predictions$analyte_id,
    location = predictions$retention_time,
    fwhm = predictions$fwhm_min,
    status = ifelse(eluted, "ok", "censored")
  )
  objective <- measure_separation_objectives(
    peaks[order(peaks$analyte, method = "radix"), ],
    width_convention = "fwhm",
    expected_analytes = expected,
    require_complete = TRUE,
    min_resolution = min_resolution,
    method_program = method$program
  )

  extrapolated <- predictions$extrapolated | predictions$width_extrapolated
  critical <- objective$summary$critical_resolution
  summary <- tibble::tibble(
    method_id = predictions$method_id[[1]],
    method_revision = predictions$method_revision[[1]],
    n_expected = length(expected),
    n_eluted = sum(eluted),
    complete = all(eluted),
    critical_resolution = critical,
    min_resolution = min_resolution,
    meets_threshold = critical >= min_resolution,
    n_extrapolated = sum(eluted & extrapolated),
    evidence = "predicted"
  )
  pairs <- objective$pairs
  pairs$evidence <- rep("predicted", nrow(pairs))
  list(summary = summary, peaks = predictions, pairs = pairs, method = method)
}
