#' Match ion peaks to the peaks of another detector
#'
#' Compare the ion apex times from [measure_ms_targets()] with the peaks of a
#' UV, diode-array or other detector on the same injection. The time offsets
#' recorded for the two streams are removed first. Every comparison is
#' returned, including the ones that fail.
#'
#' @param x The [measure_acquisition()] that supplied `ions`. Its
#'   [measure_ms_metadata()] must record a `detector_offset` for both streams.
#' @param ions The result of [measure_ms_targets()].
#' @param peaks A data frame of detector peaks with a unique `peak_id` and a
#'   `location` for each. `location` is the apex time as recorded by the
#'   detector, in the time unit of the MS stream. The `.peaks` tables from
#'   [step_measure_peaks_detect()] have these columns.
#' @param detector_stream_id The stream that recorded `peaks`. It must belong
#'   to the same injection as the MS stream.
#' @param ... Reserved; must be empty.
#' @param max_delta Largest accepted distance between two apex times after the
#'   offsets are removed, in the time unit of the MS stream.
#' @param max_width_ratio Optional. Largest accepted ratio of the wider peak to
#'   the narrower one, at least 1. It needs `peak_shape = TRUE` in
#'   [measure_ms_targets()] and a `fwhm` column in `peaks`.
#'
#' @details
#' A stream's `detector_offset` is its recorded time minus the reference time.
#' If the mass spectrometer sees each peak 0.1 minutes after the UV detector,
#' record 0 for the UV stream and 0.1 for the MS stream. An offset you have not
#' recorded is an error, because assuming zero can pair an ion with a
#' neighboring peak. Record 0 when two streams share a clock and a flow cell.
#'
#' One ion can match several peaks, and several ions can match one peak. All of
#' them are kept. A match shows that two signals occurred together within the
#' limits you chose. It does not show that they came from the same compound.
#'
#' @return A list with four components:
#'
#'   * `links`: one row for each ion and peak, with the signed `delta` (ion
#'     minus peak, offsets removed), `width_ratio`, and a `decision` of
#'     `"matched"`, `"time_mismatch"`, `"width_mismatch"`,
#'     `"width_unavailable"` or `"no_ion_apex"`.
#'   * `ions`: one row for each ion. `ion_status` comes from
#'     [measure_ms_targets()]. `match_status` is `"one_peak"`,
#'     `"several_peaks"`, `"no_peak"`, or `"not_compared"` for an ion without
#'     an apex time. `peak_ids` lists the matches.
#'   * `peaks`: one row for each detector peak. `match_status` is
#'     `"one_candidate"`, `"several_candidates"` or `"no_ion"`.
#'     `candidate_ids` and `ion_ids` list the matches.
#'   * `processing`: the streams, offsets, unit and limits used.
#'
#' @seealso [measure_ms_coherence()] compares the shapes of ion traces.
#'   [measure_correspondence()] links features between runs.
#' @examples
#' time <- seq(1.8, 2.4, by = 0.02)
#' signal <- 100 * exp(-0.5 * ((time - 2.1) / 0.04)^2)
#' run <- measure_acquisition(
#'   measure_record(
#'     samples = tibble::tibble(sample_id = "mix"),
#'     injections = tibble::tibble(injection_id = "inj-1", sample_id = "mix"),
#'     channels = tibble::tibble(channel_id = c("uv", "ms"))
#'   ),
#'   streams = tibble::tibble(
#'     stream_id = c("uv", "ms"), injection_id = "inj-1",
#'     channel_id = c("uv", "ms"), kind = c("nd", "ms"),
#'     time_unit = c(NA, "min"), mz_unit = c(NA, "m/z")
#'   ),
#'   scans = tibble::tibble(
#'     scan_id = paste0("scan=", seq_along(time)), stream_id = "ms",
#'     scan_index = seq_along(time), scan_status = "acquired",
#'     retention_time = time, polarity = "positive", ms_level = 1L,
#'     spectrum_type = "centroid",
#'     .measures = lapply(signal, function(s) new_measure_tbl(200, s))
#'   )
#' )
#' run <- measure_set_ms_metadata(run, measure_ms_metadata(tibble::tibble(
#'   stream_id = c("uv", "ms"),
#'   detector_offset = c(0, 0.1), detector_offset_unit = "min"
#' )))
#' ions <- measure_ms_targets(
#'   run, "ms", "positive",
#'   data.frame(candidate_id = "A", ion_id = "[M+H]+", mz = 200),
#'   time_range = c(1.8, 2.4), tolerance = 0.01, tolerance_unit = "mz"
#' )
#' uv_peaks <- data.frame(peak_id = 1:2, location = c(2.0, 2.1))
#' measure_ms_match_peaks(run, ions, uv_peaks, "uv", max_delta = 0.03)$links
#' @export
measure_ms_match_peaks <- function(
  x,
  ions,
  peaks,
  detector_stream_id,
  ...,
  max_delta,
  max_width_ratio = NULL
) {
  rlang::check_dots_empty()
  validate_measure_acquisition(x)
  .ms_trace_validate_text_selector(detector_stream_id, "detector_stream_id")
  max_delta <- .ms_targets_validate_numeric(
    max_delta,
    "max_delta",
    length = 1L,
    nonnegative = TRUE
  )
  use_width <- !is.null(max_width_ratio)
  if (use_width) {
    max_width_ratio <- .ms_targets_validate_numeric(
      max_width_ratio,
      "max_width_ratio",
      length = 1L
    )
    if (max_width_ratio < 1) {
      .ms_targets_abort("`max_width_ratio` must be at least 1.")
    }
  }
  .ms_match_check_ions(x, ions, use_width)
  peaks <- .ms_match_check_peaks(peaks, use_width)

  ms_stream_id <- ions$processing$stream_id
  time_unit <- ions$processing$time_unit
  offsets <- .ms_match_offsets(x, ms_stream_id, detector_stream_id, time_unit)

  summary <- ions$summary
  grid <- expand.grid(
    peak = seq_len(nrow(peaks)),
    ion = seq_len(nrow(summary))
  )
  ion_time <- summary$apex_time - offsets[["ms"]]
  peak_time <- peaks$location - offsets[["detector"]]
  delta <- ion_time[grid$ion] - peak_time[grid$peak]
  # Removing an offset can leave a rounding error at the limit itself.
  slack <- 8 *
    .Machine$double.eps *
    pmax(abs(summary$apex_time[grid$ion]), abs(peaks$location[grid$peak]))

  decision <- rep("matched", nrow(grid))
  width_ratio <- rep(NA_real_, nrow(grid))
  if (use_width) {
    ion_width <- summary$fwhm[grid$ion]
    peak_width <- peaks$fwhm[grid$peak]
    width_ratio <- pmax(ion_width, peak_width) / pmin(ion_width, peak_width)
    decision[which(width_ratio > max_width_ratio)] <- "width_mismatch"
    decision[is.na(width_ratio)] <- "width_unavailable"
  }
  # Time decides first, so a width is never needed to rule out a distant peak.
  decision[which(abs(delta) > max_delta + slack)] <- "time_mismatch"
  decision[is.na(delta)] <- "no_ion_apex"
  links <- tibble::tibble(
    candidate_id = summary$candidate_id[grid$ion],
    ion_id = summary$ion_id[grid$ion],
    peak_id = peaks$peak_id[grid$peak],
    ion_time = ion_time[grid$ion],
    peak_time = peak_time[grid$peak],
    delta = delta,
    width_ratio = width_ratio,
    decision = decision
  )

  matched <- decision == "matched"
  by_ion <- lapply(seq_len(nrow(summary)), function(i) {
    links$peak_id[matched & grid$ion == i]
  })
  by_peak <- lapply(seq_len(nrow(peaks)), function(i) {
    which(matched & grid$peak == i)
  })
  candidate_ids <- lapply(by_peak, function(i) unique(links$candidate_id[i]))
  count_status <- function(n, none, one, several) {
    ifelse(n == 0L, none, ifelse(n == 1L, one, several))
  }
  ion_match <- count_status(
    lengths(by_ion),
    "no_peak",
    "one_peak",
    "several_peaks"
  )
  ion_match[is.na(summary$apex_time)] <- "not_compared"

  list(
    links = links,
    ions = tibble::tibble(
      candidate_id = summary$candidate_id,
      ion_id = summary$ion_id,
      ion_status = summary$status,
      match_status = ion_match,
      peak_ids = by_ion
    ),
    peaks = tibble::tibble(
      peak_id = peaks$peak_id,
      location = peaks$location,
      match_status = count_status(
        lengths(candidate_ids),
        "no_ion",
        "one_candidate",
        "several_candidates"
      ),
      candidate_ids = candidate_ids,
      ion_ids = lapply(by_peak, function(i) links$ion_id[i])
    ),
    processing = list(
      version = 1L,
      operation = "ms_detector_peak_match",
      stream_id = ms_stream_id,
      detector_stream_id = detector_stream_id,
      time_unit = time_unit,
      detector_offset = offsets,
      offset_semantics = "recorded_time_minus_reference_time",
      max_delta = max_delta,
      max_width_ratio = max_width_ratio,
      thresholds = "inclusive",
      identity_claim = "none",
      target_analysis = ions$processing
    )
  )
}

.ms_match_check_ions <- function(x, ions, use_width) {
  processing <- if (is.list(ions) && !is.data.frame(ions)) ions$processing
  if (
    !is.list(processing) ||
      !identical(processing$operation, "targeted_ms_evidence") ||
      !is.data.frame(ions$summary)
  ) {
    .ms_targets_abort("`ions` must be a result from `measure_ms_targets()`.")
  }
  stream_id <- processing$stream_id
  scans <- x$scans$scan_id[x$scans$stream_id == stream_id]
  used <- unlist(lapply(ions$summary$point_links, `[[`, "scan_id"))
  if (!stream_id %in% x$streams$stream_id || !all(used %in% scans)) {
    .ms_targets_abort("`ions` must come from the acquisition in `x`.")
  }
  if (is.na(processing$time_unit)) {
    .ms_targets_abort("The MS stream must declare a time unit.")
  }
  if (use_width && !"fwhm" %in% names(ions$summary)) {
    .ms_targets_abort(
      "`max_width_ratio` needs `measure_ms_targets(peak_shape = TRUE)`."
    )
  }
  invisible(ions)
}

.ms_match_check_peaks <- function(peaks, use_width) {
  required <- c("peak_id", "location", if (use_width) "fwhm")
  if (!is.data.frame(peaks) || !all(required %in% names(peaks))) {
    .ms_targets_abort(
      paste0(
        "`peaks` must be a data frame with the column(s): ",
        paste(required, collapse = ", "),
        "."
      )
    )
  }
  if (anyNA(peaks$peak_id) || anyDuplicated(peaks$peak_id)) {
    .ms_targets_abort("`peaks$peak_id` must be unique and not missing.")
  }
  .ms_targets_validate_numeric(peaks$location, "peaks$location")
  if (use_width) {
    width <- peaks$fwhm
    if (!is.numeric(width) || !all(is.na(width) | width > 0)) {
      .ms_targets_abort("`peaks$fwhm` must be positive or missing.")
    }
  }
  tibble::as_tibble(peaks)
}

.ms_match_offsets <- function(x, ms_stream_id, detector_stream_id, time_unit) {
  streams <- x$streams
  ids <- c(ms = ms_stream_id, detector = detector_stream_id)
  if (!detector_stream_id %in% streams$stream_id) {
    .ms_targets_abort("`detector_stream_id` must select one stream in `x`.")
  }
  if (ms_stream_id == detector_stream_id) {
    .ms_targets_abort("`detector_stream_id` must differ from the MS stream.")
  }
  if (
    anyDuplicated(streams$injection_id[match(ids, streams$stream_id)]) == 0L
  ) {
    .ms_targets_abort("Both streams must belong to the same injection.")
  }

  offset <- rep(NA_real_, 2L)
  context <- measure_get_ms_metadata(x)$stream_context
  if (!is.null(context)) {
    row <- match(ids, context$stream_id)
    offset <- context$detector_offset[row]
    units <- context$detector_offset_unit[row]
  }
  if (anyNA(offset)) {
    .ms_targets_abort(
      paste0(
        "No detector offset is recorded for stream(s): ",
        paste(ids[is.na(offset)], collapse = ", "),
        ". Record it with `measure_ms_metadata()`, using 0 for no offset."
      )
    )
  }
  if (!all(units == time_unit)) {
    .ms_targets_abort(
      paste0(
        "Detector offsets must use the MS stream's time unit, ",
        time_unit,
        "."
      )
    )
  }
  stats::setNames(offset, names(ids))
}
