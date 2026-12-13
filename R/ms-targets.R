.ms_targets_abort <- function(message) {
  cli::cli_abort("{message}", call = NULL)
}

.ms_targets_validate_text <- function(x, field) {
  valid <-
    typeof(x) == "character" &&
    is.null(attributes(x)) &&
    all(validUTF8(x)) &&
    !anyNA(x) &&
    all(nzchar(trimws(x)))

  if (!valid) {
    .ms_targets_abort(
      paste0(
        "`",
        field,
        "` must be a plain UTF-8 character vector with",
        " nonblank values."
      )
    )
  }

  invisible(x)
}

.ms_targets_validate_numeric <- function(
  x,
  field,
  length = NULL,
  positive = FALSE,
  nonnegative = FALSE
) {
  valid <-
    typeof(x) %in%
    c("integer", "double") &&
    is.null(attributes(x)) &&
    (is.null(length) || base::length(x) == length) &&
    all(is.finite(x))

  if (valid && positive) {
    valid <- all(x > 0)
  }
  if (valid && nonnegative) {
    valid <- all(x >= 0)
  }

  if (!valid) {
    qualifier <- if (positive) {
      "finite positive"
    } else if (nonnegative) {
      "finite nonnegative"
    } else {
      "finite"
    }
    size <- if (is.null(length)) "" else paste0(" length ", length)
    .ms_targets_abort(
      paste0("`", field, "` must be a plain ", qualifier, " numeric", size, ".")
    )
  }

  as.double(x)
}

.ms_targets_validate_time_range <- function(time_range, field = "time_range") {
  time_range <- .ms_targets_validate_numeric(
    time_range,
    field,
    length = 2L
  )
  if (time_range[[1L]] > time_range[[2L]]) {
    .ms_targets_abort(paste0("`", field, "` must have lower <= upper."))
  }
  time_range
}

.ms_targets_validate_time_ranges <- function(time_ranges, n_targets) {
  if (
    !is.list(time_ranges) ||
      is.data.frame(time_ranges) ||
      length(time_ranges) != n_targets
  ) {
    .ms_targets_abort(
      paste0(
        "`time_ranges` must be a list of one closed interval per target (",
        n_targets,
        " total)."
      )
    )
  }

  lapply(seq_len(n_targets), function(i) {
    .ms_targets_validate_time_range(
      time_ranges[[i]],
      field = paste0("time_ranges[[", i, "]]")
    )
  })
}

.ms_targets_validate_targets <- function(targets) {
  if (!is.data.frame(targets)) {
    .ms_targets_abort("`targets` must be a data frame.")
  }
  if (
    is.null(names(targets)) ||
      anyNA(names(targets)) ||
      anyDuplicated(names(targets))
  ) {
    .ms_targets_abort("`targets` must have unique, nonmissing column names.")
  }
  required <- c("candidate_id", "ion_id", "mz")
  missing <- setdiff(required, names(targets))
  if (length(missing) > 0L) {
    .ms_targets_abort(
      paste0(
        "`targets` is missing required column(s): ",
        paste(missing, collapse = ", "),
        "."
      )
    )
  }
  if (nrow(targets) == 0L) {
    .ms_targets_abort("`targets` must contain at least one target row.")
  }

  target_tbl <- tibble::as_tibble(targets)
  .ms_targets_validate_text(target_tbl$candidate_id, "targets$candidate_id")
  .ms_targets_validate_text(target_tbl$ion_id, "targets$ion_id")
  mz <- .ms_targets_validate_numeric(
    target_tbl$mz,
    "targets$mz",
    length = nrow(target_tbl),
    positive = TRUE
  )
  target_tbl$mz <- mz

  if (vctrs::vec_duplicate_any(target_tbl[c("candidate_id", "ion_id")])) {
    .ms_targets_abort(
      "Each candidate_id/ion_id pair in `targets` must be unique."
    )
  }

  target_tbl
}

.ms_targets_validate_tolerance <- function(tolerance, tolerance_unit) {
  tolerance <- .ms_targets_validate_numeric(
    tolerance,
    "tolerance",
    length = 1L,
    positive = TRUE
  )[[1L]]
  .ms_targets_validate_text(tolerance_unit, "tolerance_unit")
  if (length(tolerance_unit) != 1L || !tolerance_unit %in% c("mz", "ppm")) {
    .ms_targets_abort("`tolerance_unit` must be exactly `mz` or `ppm`.")
  }
  list(value = tolerance, unit = tolerance_unit)
}

.ms_targets_validate_mz_stream <- function(x, stream_id) {
  .ms_trace_validate_text_selector(stream_id, "stream_id")
  stream_index <- match(stream_id, x$streams$stream_id)
  if (
    is.na(stream_index) ||
      x$streams$kind[[stream_index]] != "ms"
  ) {
    .ms_targets_abort(
      "`stream_id` must identify exactly one declared MS stream."
    )
  }
  mz_unit <- x$streams$mz_unit[[stream_index]]
  if (is.na(mz_unit) || !identical(mz_unit, "m/z")) {
    .ms_targets_abort(
      "The selected MS stream must declare canonical `m/z` coordinates."
    )
  }
  invisible(stream_index)
}

.ms_targets_xic_window <- function(mz, tolerance, tolerance_unit) {
  half_width <- if (identical(tolerance_unit, "ppm")) {
    mz * tolerance * 1e-6
  } else {
    tolerance
  }
  lower <- mz - half_width
  upper <- mz + half_width
  if (
    !is.finite(lower) ||
      !is.finite(upper) ||
      lower <= 0 ||
      lower == mz ||
      upper == mz
  ) {
    .ms_targets_abort(
      "The target tolerance must produce a finite positive m/z interval."
    )
  }
  c(lower, upper)
}

.ms_targets_add_trace_context <- function(trace, candidate_id, ion_id) {
  processing <- attr(trace, "processing", exact = TRUE)
  out <- tibble::add_column(
    trace,
    candidate_id = rep(candidate_id, nrow(trace)),
    ion_id = rep(ion_id, nrow(trace)),
    .before = 1L
  )
  attr(out, "processing") <- processing
  out
}

.ms_targets_point_keys <- function(x, trace, selected) {
  keys <- character()
  if (length(selected) == 0L) {
    return(keys)
  }

  for (i in selected) {
    if (
      trace$status[[i]] != "calculated" ||
        !is.finite(trace$value[[i]]) ||
        trace$value[[i]] <= 0
    ) {
      next
    }
    point_indices <- trace$.point_indices[[i]]
    if (length(point_indices) == 0L) {
      next
    }
    scan_row <- match(trace$scan_id[[i]], x$scans$scan_id)
    spectrum <- x$scans$.measures[[scan_row]]
    values <- as.double(spectrum$value[point_indices])
    positive <- is.finite(values) & values > 0
    if (any(positive)) {
      keys <- c(
        keys,
        paste(scan_row, point_indices[positive], sep = "\r")
      )
    }
  }

  unique(keys)
}

.ms_targets_area <- function(time, value) {
  if (length(time) < 2L || !all(diff(time) > 0)) {
    return(NA_real_)
  }
  area <- sum(
    diff(time) * (value[-length(value)] + value[-1L]) / 2,
    na.rm = FALSE
  )
  if (!is.finite(area)) {
    NA_real_
  } else {
    as.double(area)
  }
}

.ms_targets_classify <- function(trace, time_range, min_height, x) {
  selected <- which(
    trace$retention_time >= time_range[[1L]] &
      trace$retention_time <= time_range[[2L]]
  )
  n_points <- length(selected)
  selected_time <- trace$retention_time[selected]
  sampled_time_start <- if (n_points > 0L) min(selected_time) else NA_real_
  sampled_time_end <- if (n_points > 0L) max(selected_time) else NA_real_
  saturation_unknown <- if (n_points > 0L) {
    any(trace$saturation_unknown[selected])
  } else {
    FALSE
  }
  point_links <- trace[selected, , drop = FALSE]

  empty <- list(
    selected = selected,
    n_points = n_points,
    sampled_time_start = sampled_time_start,
    sampled_time_end = sampled_time_end,
    apex_time = NA_real_,
    height = NA_real_,
    area = NA_real_,
    status = "incomplete",
    evidence = if (n_points == 0L) "no_selected_scans" else "incomplete",
    saturation_unknown = saturation_unknown,
    point_links = point_links,
    positive_point_keys = .ms_targets_point_keys(x, trace, selected)
  )

  selected_status <- trace$status[selected]
  if (any(selected_status == "saturated")) {
    empty$status <- "saturated"
    empty$evidence <- "saturated_scan"
    return(empty)
  }
  if (any(selected_status %in% c("missing_scan", "missing_intensity"))) {
    empty$status <- "missing"
    empty$evidence <- "missing_scan_or_intensity"
    return(empty)
  }
  if (n_points < 3L) {
    return(empty)
  }
  if (!all(diff(selected_time) > 0)) {
    return(empty)
  }

  values <- trace$value[selected]
  if (!all(is.finite(values))) {
    empty$status <- "missing"
    empty$evidence <- "nonfinite_trace_value"
    return(empty)
  }

  height <- max(values)
  area <- .ms_targets_area(selected_time, values)
  empty$height <- as.double(height)
  empty$area <- area

  if (!is.finite(area)) {
    empty$status <- "incomplete"
    empty$evidence <- "nonfinite_trapezoid_area"
    return(empty)
  }

  if (height == 0) {
    empty$status <- "no_evidence"
    empty$evidence <- "no_positive_point_evidence"
    return(empty)
  }
  if (height < min_height) {
    empty$status <- "below_threshold"
    empty$evidence <- "positive_xic_below_threshold"
    return(empty)
  }

  apex <- which(values == height)
  if (length(apex) != 1L) {
    empty$status <- "tie"
    empty$evidence <- "positive_xic_tied_apex"
    return(empty)
  }
  if (apex[[1L]] %in% c(1L, n_points)) {
    empty$status <- "boundary_maximum"
    empty$evidence <- "positive_xic_boundary_apex"
    return(empty)
  }

  empty$apex_time <- selected_time[[apex[[1L]]]]
  empty$status <- "detected"
  empty$evidence <- "positive_xic"
  empty
}

.ms_targets_empty_shape <- function() {
  list(
    apex_scan_id = NA_character_,
    baseline = NA_real_,
    prominence = NA_real_,
    n_local_maxima = NA_integer_,
    half_height_left = NA_real_,
    half_height_right = NA_real_,
    fwhm = NA_real_,
    shape_status = "unavailable"
  )
}

.ms_targets_peak_shape <- function(classification) {
  result <- .ms_targets_empty_shape()
  if (!classification$status %in% c("detected", "ambiguous")) {
    return(result)
  }

  # Classification guarantees a complete trace with a unique interior apex.
  trace <- classification$point_links
  time <- trace$retention_time
  value <- trace$value
  apex <- which.max(value)
  result$apex_scan_id <- trace$scan_id[[apex]]
  result$baseline <- max(value[c(1L, length(value))])
  result$prominence <- classification$height - result$baseline

  # Collapse plateaus before counting transitions from rising to falling.
  slopes <- sign(diff(rle(value)$values))
  result$n_local_maxima <- sum(diff(slopes) == -2)
  if (result$n_local_maxima > 1L) {
    result$shape_status <- "multiple_peaks"
    return(result)
  }

  level <- result$baseline + result$prominence / 2
  if (level <= result$baseline || level >= classification$height) {
    return(result)
  }

  # Both endpoints are below the level. Interpolate from the closest samples
  # at or below it toward the apex so exact hits retain the sampled time.
  below <- which(value <= level)
  outer <- c(max(below[below < apex]), min(below[below > apex]))
  inner <- outer + c(1L, -1L)
  fraction <- (level - value[outer]) / (value[inner] - value[outer])
  crossing <- time[outer] + fraction * (time[inner] - time[outer])
  width <- diff(crossing)
  if (
    !is.finite(width) || crossing[1] >= time[apex] || crossing[2] <= time[apex]
  ) {
    return(result)
  }

  result$half_height_left <- crossing[[1L]]
  result$half_height_right <- crossing[[2L]]
  result$fwhm <- width
  result$shape_status <- "single_peak"
  result
}

#' Review candidate ion signals in a retention window
#'
#' Extract one ion chromatogram per target. Report a unique interior apex
#' when the sampled trace is complete and reaches the height threshold.
#' Candidates that share measured points remain visible for review.
#'
#' @param x A validated [measure_acquisition()].
#' @param stream_id One exact MS stream identifier.
#' @param polarity One of `"positive"` or `"negative"`.
#' @param targets A data frame containing unique `candidate_id`/`ion_id` pairs
#'   and positive finite `mz` values. Additional columns such as `formula` or
#'   `adduct` are retained as labels and are not interpreted.
#' @param time_range A finite closed two-value retention-time interval in the
#'   stream's declared time unit. No conversion or interpolation is performed.
#' @param ... Reserved; additional positional arguments are rejected.
#' @param tolerance A positive finite half-width. It is an absolute m/z half-
#'   width when `tolerance_unit = "mz"`, or a ppm half-width when
#'   `tolerance_unit = "ppm"`.
#' @param tolerance_unit Either `"mz"` or `"ppm"`.
#' @param min_height A finite nonnegative raw-trace height threshold.
#' @param peak_shape A single logical flag. When `TRUE`, add bounded raw XIC
#'   peak-shape diagnostics to `summary`.
#'
#' @details
#' The operation is deliberately bounded. It requires the selected MS stream to
#' declare canonical `m/z` coordinates, selects MS level 1 only, uses the
#' standard positive m/z coordinates supplied by `targets`, and calls
#' [measure_ms_trace()] for each XIC. The returned trace rows retain scan IDs,
#' source scan IDs, statuses, selected point counts, original `.point_indices`,
#' and `saturation_unknown`. A target is complete only with at least three
#' selected scans whose retention times are strictly increasing. Its area is a
#' trapezoid sum on those irregular raw sampled times; no baseline correction,
#' interpolation, smoothing, mass prediction, or identity matching is done.
#'
#' A complete trace with no positive signal has status `no_evidence` even
#' when `min_height` is positive. A positive signal below that threshold has
#' status `below_threshold`. Both retain the observed height and area.
#'
#' Boundary maxima, tied maxima, missing or saturated scans, incomplete time
#' grids, and signals below `min_height` do not receive an apex claim. Different
#' candidates sharing one or more actual positive raw points are flagged as
#' competing candidates. That flag is evidence of shared measured points only;
#' it does not choose or identify a candidate. Unknown saturation assessment is
#' retained in both traces and summary and is not silently converted to `FALSE`.
#'
#' @return A named list with `summary`, `traces`, and `processing` components.
#'   `summary` is one row per target and retains optional target labels. It
#'   reports the target window (`mz_lower`, `mz_upper`), actual sampled bounds
#'   (`sampled_time_start`, `sampled_time_end`), `apex_time`, raw `height`, raw
#'   trapezoid `area`, `status`, `evidence`, competing candidate IDs,
#'   `saturation_unknown`, and `point_links`. `traces` is a named list of
#'   target-contextualized XIC tibbles; each has the original
#'   [measure_ms_trace()] columns and processing attribute. When `peak_shape` is
#'   `TRUE`, `summary` also reports `apex_scan_id`, the endpoint baseline,
#'   prominence, the number of interior local maxima, interpolated half-height
#'   crossings, `fwhm`, and `shape_status`. `processing` records the global
#'   selectors and one XIC processing record per target.
#'
#' @section Peak-shape diagnostics:
#' When requested, diagnostics use only finite raw XIC rows selected by
#' `time_range`. The baseline is the larger of the first and last selected
#' intensities, and prominence is the raw apex height minus that baseline.
#' An interior plateau counts as one local maximum if both neighbors are lower.
#' For a single peak, `half_height_left` and `half_height_right` are the nearest
#' times the trace crosses the baseline plus half the prominence, using linear
#' interpolation. Their difference is the full width at half maximum (`fwhm`)
#' in the stream's time unit. This leaves raw area and height unchanged.
#'
#' The `shape_status` is `single_peak` for a measured width or `multiple_peaks`
#' when extra local maxima preclude a width. It is `unavailable` without a
#' unique detected interior apex or if the crossings cannot be represented.
#' Competing candidates can share the same shape and remain ambiguous.
#'
#' @examples
#' context <- measure_record(
#'   samples = tibble::tibble(sample_id = "sample-1"),
#'   injections = tibble::tibble(
#'     injection_id = "injection-1", sample_id = "sample-1"
#'   ),
#'   channels = tibble::tibble(channel_id = "ms")
#' )
#' acquisition <- measure_acquisition(
#'   context,
#'   streams = tibble::tibble(
#'     stream_id = "ms-1", injection_id = "injection-1",
#'     channel_id = "ms", kind = "ms", time_unit = "s", mz_unit = "m/z"
#'   ),
#'   scans = tibble::tibble(
#'     scan_id = paste0("scan-", 1:3), stream_id = "ms-1",
#'     scan_index = 1:3, scan_status = "acquired", retention_time = 1:3,
#'     polarity = "positive", ms_level = 1L, spectrum_type = "centroid",
#'     .measures = list(
#'       new_measure_tbl(c(100, 101), c(1, 0)),
#'       new_measure_tbl(c(100, 101), c(4, 0)),
#'       new_measure_tbl(c(100, 101), c(1, 0))
#'     )
#'   )
#' )
#' targets <- tibble::tibble(
#'   candidate_id = "compound-a", ion_id = "[M+H]+", mz = 100
#' )
#' result <- measure_ms_targets(
#'   acquisition, "ms-1", "positive", targets, c(1, 3),
#'   tolerance = 0.01, tolerance_unit = "mz"
#' )
#' result$summary[c("candidate_id", "status", "apex_time", "area")]
#'
#' @export
measure_ms_targets <- function(
  x,
  stream_id,
  polarity,
  targets,
  time_range,
  ...,
  tolerance,
  tolerance_unit,
  min_height = 0,
  peak_shape = FALSE
) {
  rlang::check_dots_empty()
  .ms_targets_by_window(
    x = x,
    stream_id = stream_id,
    polarity = polarity,
    targets = targets,
    time_ranges = NULL,
    tolerance = tolerance,
    tolerance_unit = tolerance_unit,
    min_height = min_height,
    peak_shape = peak_shape,
    time_range = time_range
  )
}

.ms_targets_by_window <- function(
  x,
  stream_id,
  polarity,
  targets,
  time_ranges,
  tolerance,
  tolerance_unit,
  min_height,
  peak_shape = TRUE,
  time_range = NULL
) {
  validate_measure_acquisition(x)
  .ms_targets_validate_mz_stream(x, stream_id)
  if (is.null(time_ranges)) {
    time_range <- .ms_targets_validate_time_range(time_range)
  }
  tolerance_info <- .ms_targets_validate_tolerance(tolerance, tolerance_unit)
  min_height <- .ms_targets_validate_numeric(
    min_height,
    "min_height",
    length = 1L,
    nonnegative = TRUE
  )[[1L]]
  if (!identical(peak_shape, TRUE) && !identical(peak_shape, FALSE)) {
    .ms_targets_abort(
      "`peak_shape` must be a single non-missing logical value."
    )
  }
  target_tbl <- .ms_targets_validate_targets(targets)
  if (!is.null(time_ranges)) {
    time_ranges <- .ms_targets_validate_time_ranges(
      time_ranges,
      nrow(target_tbl)
    )
  }

  summary_reserved <- c(
    "mz_lower",
    "mz_upper",
    "sampled_time_start",
    "sampled_time_end",
    "n_points",
    "apex_time",
    "height",
    "area",
    "status",
    "evidence",
    "competing_candidate_ids",
    "saturation_unknown",
    "identity_claim",
    "point_links",
    "trace_processing"
  )
  if (peak_shape) {
    summary_reserved <- c(summary_reserved, names(.ms_targets_empty_shape()))
  }
  label_columns <- setdiff(names(target_tbl), c("candidate_id", "ion_id", "mz"))
  conflicting_labels <- intersect(label_columns, summary_reserved)
  if (length(conflicting_labels) > 0L) {
    .ms_targets_abort(
      paste0(
        "Optional target labels conflict with summary columns: ",
        paste(conflicting_labels, collapse = ", "),
        "."
      )
    )
  }

  n_targets <- nrow(target_tbl)
  target_ids <- paste(
    target_tbl$candidate_id,
    target_tbl$ion_id,
    sep = "::"
  )
  trace_names <- make.unique(target_ids, sep = "#")
  traces <- vector("list", n_targets)
  classifications <- vector("list", n_targets)
  windows <- vector("list", n_targets)
  trace_processing <- vector("list", n_targets)

  for (i in seq_len(n_targets)) {
    window <- .ms_targets_xic_window(
      target_tbl$mz[[i]],
      tolerance_info$value,
      tolerance_info$unit
    )
    windows[[i]] <- window
    raw_trace <- measure_ms_trace(
      x,
      stream_id = stream_id,
      polarity = polarity,
      ms_level = 1L,
      mz_range = window
    )
    traces[[i]] <- .ms_targets_add_trace_context(
      raw_trace,
      target_tbl$candidate_id[[i]],
      target_tbl$ion_id[[i]]
    )
    trace_processing[[i]] <- attr(raw_trace, "processing", exact = TRUE)
    classifications[[i]] <- .ms_targets_classify(
      raw_trace,
      time_range = if (is.null(time_ranges)) {
        time_range
      } else {
        time_ranges[[i]]
      },
      min_height = min_height,
      x = x
    )
  }
  names(traces) <- trace_names

  positive_keys <- lapply(classifications, `[[`, "positive_point_keys")
  competing <- vector("list", n_targets)
  for (i in seq_len(n_targets)) {
    competitors <- character()
    if (length(positive_keys[[i]]) > 0L) {
      for (j in seq_len(n_targets)) {
        if (
          i == j ||
            identical(
              target_tbl$candidate_id[[i]],
              target_tbl$candidate_id[[j]]
            )
        ) {
          next
        }
        if (length(intersect(positive_keys[[i]], positive_keys[[j]])) > 0L) {
          competitors <- c(competitors, target_tbl$candidate_id[[j]])
        }
      }
    }
    competing[[i]] <- sort(unique(competitors))
    if (
      length(competing[[i]]) > 0L &&
        identical(classifications[[i]]$status, "detected")
    ) {
      classifications[[i]]$status <- "ambiguous"
      classifications[[i]]$evidence <- "positive_xic_competing_candidates"
    }
  }

  summary <- target_tbl
  summary$mz_lower <- vapply(windows, `[[`, numeric(1), 1L)
  summary$mz_upper <- vapply(windows, `[[`, numeric(1), 2L)
  summary$sampled_time_start <- vapply(
    classifications,
    `[[`,
    numeric(1),
    "sampled_time_start"
  )
  summary$sampled_time_end <- vapply(
    classifications,
    `[[`,
    numeric(1),
    "sampled_time_end"
  )
  summary$n_points <- vapply(classifications, `[[`, integer(1), "n_points")
  summary$apex_time <- vapply(classifications, `[[`, numeric(1), "apex_time")
  summary$height <- vapply(classifications, `[[`, numeric(1), "height")
  summary$area <- vapply(classifications, `[[`, numeric(1), "area")
  summary$status <- vapply(classifications, `[[`, character(1), "status")
  summary$evidence <- vapply(classifications, `[[`, character(1), "evidence")
  summary$competing_candidate_ids <- competing
  summary$saturation_unknown <- vapply(
    classifications,
    `[[`,
    logical(1),
    "saturation_unknown"
  )
  summary$identity_claim <- rep("none", n_targets)
  summary$point_links <- lapply(classifications, `[[`, "point_links")
  if (peak_shape) {
    shapes <- lapply(classifications, .ms_targets_peak_shape)
    summary <- dplyr::bind_cols(summary, dplyr::bind_rows(shapes))
  }

  target_processing <- target_tbl
  target_processing$mz_lower <- summary$mz_lower
  target_processing$mz_upper <- summary$mz_upper
  target_processing$trace_processing <- trace_processing

  first_processing <- trace_processing[[1L]]
  processing <- list(
    version = 1L,
    operation = "targeted_ms_evidence",
    package = "measure",
    package_version = as.character(utils::packageVersion("measure")),
    stream_id = stream_id,
    polarity = polarity,
    ms_level = 1L,
    time_range = time_range,
    time_unit = first_processing$time_unit,
    tolerance = tolerance_info$value,
    tolerance_unit = tolerance_info$unit,
    tolerance_semantics = "positive_half_width",
    min_height = min_height,
    area = "raw_trapezoid_irregular_grid",
    baseline = "none",
    identity_claim = "none",
    targets = target_processing
  )

  if (!is.null(time_ranges)) {
    processing$time_range <- NULL
    processing$target_windows <- time_ranges
  }
  if (peak_shape) {
    processing$peak_shape <- list(
      version = 1L,
      source = "raw_selected_xic",
      window = "time_range_closed",
      baseline = "max(first,last)",
      prominence = "apex_height_minus_baseline",
      local_maxima = "strictly_higher_than_both_neighbors_plateaus_once",
      crossing = "nearest_piecewise_linear_at_baseline_plus_half_prominence",
      multiple_peaks = "retain_diagnostics_without_fwhm",
      unavailable = "collapsed_or_nonfinite_shape"
    )
  }

  list(
    summary = summary,
    traces = traces,
    processing = processing
  )
}
