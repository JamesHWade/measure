# ==============================================================================
# Prepare a DAD/PDA array: raw evidence, provenance and declared transformations
# ==============================================================================

#' Prepare a diode-array run for analysis
#'
#' `measure_dad_prepare()` reads a time by wavelength array and applies only the
#' changes you ask for. It keeps the raw array, its units, where it came from,
#' and a record of every change in the order it was made.
#'
#' @param data A numeric matrix with one row per time and one column per
#'   wavelength, or a [measure_acquisition()] with a two-dimensional array.
#' @param times,wavelengths Coordinates of a matrix. They default to its row and
#'   column names, then to positions. Leave them out for an acquisition.
#' @param ... Reserved; must be empty.
#' @param run_id,sample_id,detector_id Names for the run, the sample and the
#'   detector. An acquisition supplies its injection, sample and channel IDs.
#' @param units Named character vector with any of `time`, `wavelength` and
#'   `value`, for example `c(time = "min", wavelength = "nm", value = "mAU")`.
#'   Undeclared units stay missing; nothing is converted.
#' @param array_id,time_axis For an acquisition, which array to read and which
#'   of its two axes is time.
#' @param saturated Optional logical matrix like `data`. `TRUE` is saturated,
#'   `FALSE` is not, and `NA` means nobody has checked. An acquisition supplies
#'   its own.
#' @param saturation_limit Optional detector limit in the units of the values.
#'   Readings at or above it are saturated, and every other reading then counts
#'   as checked. Use `Inf` to declare that the detector never saturated.
#' @param time_range,wavelength_range Optional increasing pairs. Readings
#'   outside them are dropped.
#' @param missing What to do with missing cells: stop (`"error"`), or fill gaps
#'   by linear interpolation in time at the same wavelength (`"interpolate"`).
#' @param blank Optional blank or reference run to subtract. Prepare it with
#'   this function and give it a `run_id`, so the result can name it.
#' @param blank_alignment `"exact"` needs the blank on the same grid.
#'   `"interpolate"` reads the blank at the times and wavelengths of the sample
#'   by linear interpolation. It never extrapolates.
#' @param time_grid,wavelength_grid Optional new coordinates, reached by linear
#'   interpolation inside the measured range. A single number is a step size.
#' @param bands Optional named list of wavelength pairs, for example
#'   `list(uv254 = c(250, 258))`. Each band becomes one column.
#' @param band_summary How to combine the wavelengths in a band.
#' @param baseline Baseline fitted to each wavelength on its own, after all other
#'   changes: `"none"`, `"linear"` (through the first and last scan), `"als"`,
#'   `"arpls"` or `"flatfit"`. This is separate from subtracting a blank.
#' @param baseline_lambda Smoothness of the baseline. See *Baselines*.
#' @param baseline_p For `"als"`, the weight of points above the baseline. For
#'   MOCCA2 `"arpls"`, the offset of the weights. For `"flatfit"`, the derivative
#'   filter length as a fraction of the run.
#' @param baseline_engine `"native"`, or `"mocca2"` to run the MOCCA2 version.
#' @param keep_raw Keep the raw array in the result? With `FALSE`, the result
#'   holds its SHA-256 digest, and [measure_dad_verify()] checks a copy against
#'   it.
#'
#' @section Order of operations:
#' Crop, fill missing cells, subtract the blank, resample, combine bands, then
#' fit the baseline. The `operations` table lists the ones that ran, with their
#' settings and a digest of the array after each.
#'
#' @section Baselines:
#' The native `"als"` and `"arpls"` use the penalty as it is, so the same
#' `baseline_lambda` (default `1e5`) is stiffer on a finely sampled run. MOCCA2
#' scales its penalty with the number of scans, and so does `"flatfit"` in both
#' engines (default `1`).
#'
#' * `"als"` and `"arpls"` suit runs where most scans are baseline. Inside a
#'   narrow window around a peak they bend up into it, so correct the whole run
#'   before you cut out a peak. `"arpls"` copes better with noise.
#' * `"flatfit"` trusts flat stretches most. It needs smooth data and some flat
#'   baseline, and it can follow a broad, flat-topped peak.
#' * `"linear"` assumes the first and last scans are baseline.
#'
#' @section Saturation:
#' A combined band is saturated if any reading in it is, and a resampled reading
#' if either neighbor is. Readings nobody checked stay `NA`.
#'
#' @return A `measure_dad_signal`: a list with
#'
#'   * `matrix`, `times`, `wavelengths`, `saturated`: the prepared array.
#'   * `time_index`, `wavelength_index`: the raw row behind each time and the raw
#'     columns behind each wavelength. After resampling, `time_index` is the
#'     nearest raw row.
#'   * `raw`: the array as supplied, with its coordinates, saturation, digest
#'     and, for an acquisition, the position and source row of every point.
#'   * `source`: run, sample, detector and source-file identifiers.
#'   * `units`, `operations`, `blank`, `baseline`.
#'
#' @seealso [measure_dad_peaks()], [measure_dad_deconvolve()]
#' @family dad-analysis
#' @examples
#' times <- seq(0, 4, by = 0.02)
#' wavelengths <- seq(220, 320, by = 4)
#' peak <- outer(
#'   dnorm(times, 2, 0.12), dnorm(wavelengths, 260, 15) * 1000
#' )
#' run <- measure_dad_prepare(
#'   peak, times, wavelengths,
#'   run_id = "run-1",
#'   units = c(time = "min", wavelength = "nm", value = "mAU"),
#'   time_range = c(1, 3)
#' )
#' run
#' run$operations[c("step", "operation", "detail")]
#' @export
measure_dad_prepare <- function(
  data,
  times = NULL,
  wavelengths = NULL,
  ...,
  run_id = NULL,
  sample_id = NULL,
  detector_id = NULL,
  units = NULL,
  array_id = NULL,
  time_axis = 1L,
  saturated = NULL,
  saturation_limit = NULL,
  time_range = NULL,
  wavelength_range = NULL,
  missing = c("error", "interpolate"),
  blank = NULL,
  blank_alignment = c("exact", "interpolate"),
  time_grid = NULL,
  wavelength_grid = NULL,
  bands = NULL,
  band_summary = c("mean", "sum", "max"),
  baseline = c("none", "linear", "als", "arpls", "flatfit"),
  baseline_lambda = NULL,
  baseline_p = NULL,
  baseline_engine = c("native", "mocca2"),
  keep_raw = TRUE
) {
  rlang::check_dots_empty()
  missing <- rlang::arg_match(missing)
  blank_alignment <- rlang::arg_match(blank_alignment)
  band_summary <- rlang::arg_match(band_summary)
  baseline <- rlang::arg_match(baseline)
  baseline_engine <- rlang::arg_match(baseline_engine)
  rlang::check_bool(keep_raw)
  rlang::check_string(run_id, allow_null = TRUE, allow_empty = FALSE)
  rlang::check_string(sample_id, allow_null = TRUE, allow_empty = FALSE)
  rlang::check_string(detector_id, allow_null = TRUE, allow_empty = FALSE)
  if (!is.null(bands) && !is.null(wavelength_grid)) {
    cli::cli_abort("Supply {.arg bands} or {.arg wavelength_grid}, not both.")
  }

  x <- .dad_extract(
    data,
    times = times,
    wavelengths = wavelengths,
    array_id = array_id,
    time_axis = time_axis,
    saturated = saturated,
    saturation_limit = saturation_limit
  )
  x$source$run_id <- run_id %||% x$source$run_id
  x$source$sample_id <- sample_id %||% x$source$sample_id
  x$source$detector_id <- detector_id %||% x$source$detector_id
  x$units <- .dad_merge_units(x$units, units)

  if (!is.null(time_range) || !is.null(wavelength_range)) {
    x <- .dad_crop(x, time_range, wavelength_range, "crop")
  }
  x <- .dad_fill_missing(x, missing)
  if (!is.null(blank)) {
    x <- .dad_subtract_blank(x, blank, blank_alignment)
  }
  if (!is.null(time_grid) || !is.null(wavelength_grid)) {
    x <- .dad_resample(x, time_grid, wavelength_grid)
  }
  if (!is.null(bands)) {
    x <- .dad_combine_bands(x, bands, band_summary)
  }
  if (baseline != "none") {
    x <- .dad_subtract_baseline(
      x,
      baseline,
      baseline_lambda,
      baseline_p,
      baseline_engine
    )
  }
  if (!keep_raw) {
    x$raw[c("matrix", "saturated", "point_index", "source_rows")] <- list(NULL)
  }
  x
}

#' Check an array against the digest in a DAD result
#'
#' A result made with `keep_raw = FALSE` does not hold the raw array. This
#' function confirms that an array is the one the result came from.
#'
#' @param x A result of [measure_dad_prepare()] or [measure_dad_deconvolve()].
#' @param data,times,wavelengths,array_id,time_axis The raw data, supplied as
#'   they were to [measure_dad_prepare()].
#'
#' @return `TRUE`, invisibly. An array that does not match is an error.
#' @family dad-analysis
#' @examples
#' values <- outer(dnorm(1:40, 20, 3), dnorm(1:8, 4, 2))
#' light <- measure_dad_prepare(values, keep_raw = FALSE)
#' measure_dad_verify(light, values)
#' @export
measure_dad_verify <- function(
  x,
  data,
  times = NULL,
  wavelengths = NULL,
  array_id = NULL,
  time_axis = 1L
) {
  if (inherits(x, "measure_dad_deconvolution")) {
    x <- x$signal
  }
  if (!inherits(x, "measure_dad_signal")) {
    cli::cli_abort("{.arg x} must be a prepared or deconvolved DAD result.")
  }
  found <- .dad_extract(data, times, wavelengths, array_id, time_axis)
  if (!identical(found$raw$sha256, x$raw$sha256)) {
    cli::cli_abort(c(
      "{.arg data} is not the array this result came from.",
      i = "Expected SHA-256 {.val {x$raw$sha256}}.",
      x = "Found {.val {found$raw$sha256}}."
    ))
  }
  invisible(TRUE)
}

#' Read one band of a DAD run as a chromatogram
#'
#' @param x A result of [measure_dad_prepare()].
#' @param wavelength_range Optional increasing pair. The default uses every
#'   wavelength.
#' @param summary How to combine the wavelengths: `"mean"`, `"sum"` or `"max"`.
#'
#' @return A [new_measure_tbl()] with time in `location`.
#' @family dad-analysis
#' @examples
#' values <- outer(dnorm(1:40, 20, 3), dnorm(1:8, 4, 2))
#' run <- measure_dad_prepare(values)
#' measure_dad_trace(run, c(3, 5))
#' @export
measure_dad_trace <- function(
  x,
  wavelength_range = NULL,
  summary = c("mean", "sum", "max")
) {
  .dad_check_signal(x)
  summary <- rlang::arg_match(summary)
  keep <- .dad_in_range(x$wavelengths, wavelength_range, "wavelength_range")
  if (!any(keep)) {
    cli::cli_abort("No wavelengths fall in {.arg wavelength_range}.")
  }
  new_measure_tbl(
    location = x$times,
    value = .dad_row_summary(x$matrix[, keep, drop = FALSE], summary)
  )
}

#' @export
print.measure_dad_signal <- function(x, ...) {
  unit <- function(name) {
    if (is.na(x$units[[name]])) "" else paste0(" ", x$units[[name]])
  }
  span <- function(v, name) {
    paste0(signif(min(v), 5), " to ", signif(max(v), 5), unit(name))
  }
  cat("<measure_dad_signal>\n")
  cat("  Run:         ", x$source$run_id %|NA|% "not named", "\n", sep = "")
  cat(
    "  Time:        ",
    length(x$times),
    " scans, ",
    span(x$times, "time"),
    "\n",
    sep = ""
  )
  cat(
    "  Wavelength:  ",
    length(x$wavelengths),
    " channels, ",
    span(x$wavelengths, "wavelength"),
    "\n",
    sep = ""
  )
  cat(
    "  Values:      ",
    span(x$matrix, "value"),
    if (is.na(x$units[["value"]])) " (unit not declared)",
    "\n",
    sep = ""
  )
  cat("  Saturation:  ", .dad_saturation_text(x$saturated), "\n", sep = "")
  done <- x$operations$operation
  cat("  Operations:  ", paste(done, collapse = " > "), "\n", sep = "")
  if (is.null(x$raw$matrix)) {
    cat("  Raw array:   not kept; SHA-256 ", x$raw$sha256, "\n", sep = "")
  }
  invisible(x)
}

#' @export
tidy.measure_dad_signal <- function(x, ...) {
  tibble::tibble(
    time = rep(x$times, times = length(x$wavelengths)),
    wavelength = rep(x$wavelengths, each = length(x$times)),
    value = as.vector(x$matrix),
    saturated = as.vector(x$saturated)
  )
}

`%|NA|%` <- function(x, y) {
  if (is.null(x) || is.na(x)) y else x
}

.dad_saturation_text <- function(saturated) {
  if (anyNA(saturated)) {
    unknown <- mean(is.na(saturated))
    paste0(
      "not assessed for ",
      if (unknown == 1) "any" else paste0(signif(100 * unknown, 2), "% of the"),
      " readings",
      if (any(saturated, na.rm = TRUE)) {
        paste0("; ", sum(saturated, na.rm = TRUE), " saturated")
      }
    )
  } else if (any(saturated)) {
    paste0(
      sum(saturated),
      " saturated readings in ",
      sum(rowSums(saturated) > 0L),
      " scans"
    )
  } else {
    "checked, none"
  }
}

.dad_check_signal <- function(x, arg = "x", call = rlang::caller_env()) {
  if (!inherits(x, "measure_dad_signal")) {
    cli::cli_abort(
      "{.arg {arg}} must come from {.fn measure_dad_prepare}.",
      call = call
    )
  }
}

.dad_check_range <- function(x, arg, call = rlang::caller_env()) {
  if (!is.numeric(x) || length(x) != 2L || !all(is.finite(x)) || x[1] >= x[2]) {
    cli::cli_abort(
      "{.arg {arg}} must be an increasing finite pair `c(min, max)`.",
      call = call
    )
  }
}

.dad_in_range <- function(v, range, arg, call = rlang::caller_env()) {
  if (is.null(range)) {
    return(rep(TRUE, length(v)))
  }
  .dad_check_range(range, arg, call)
  v >= range[1] & v <= range[2]
}

.dad_row_summary <- function(mat, summary) {
  switch(
    summary,
    mean = rowMeans(mat),
    sum = rowSums(mat),
    max = apply(mat, 1L, max)
  )
}

.dad_digest <- function(...) {
  values <- as.double(c(...))
  # Negative zero and zero are the same reading.
  values[!is.na(values) & values == 0] <- 0
  digest::digest(
    writeBin(values, raw(), endian = "little"),
    algo = "sha256",
    serialize = FALSE
  )
}

.dad_merge_units <- function(found, declared, call = rlang::caller_env()) {
  if (is.null(declared)) {
    return(found)
  }
  declared <- unlist(declared)
  if (
    !is.character(declared) ||
      is.null(names(declared)) ||
      !all(names(declared) %in% names(found)) ||
      anyDuplicated(names(declared))
  ) {
    cli::cli_abort(
      "{.arg units} must be text named {.val time}, {.val wavelength} or {.val value}.",
      call = call
    )
  }
  for (name in names(declared)) {
    if (!is.na(found[[name]]) && !identical(found[[name]], declared[[name]])) {
      cli::cli_abort(
        "The data declare {.val {found[[name]]}} for {name}, not {.val {declared[[name]]}}.",
        call = call
      )
    }
    found[[name]] <- declared[[name]]
  }
  found
}

.dad_record <- function(x, operation, detail, settings = list()) {
  step <- NROW(x$operations) + 1L
  x$operations <- dplyr::bind_rows(
    x$operations,
    tibble::tibble(
      step = step,
      operation = operation,
      detail = detail,
      settings = list(settings),
      n_times = length(x$times),
      n_wavelengths = length(x$wavelengths),
      sha256 = .dad_digest(x$times, x$wavelengths, x$matrix)
    )
  )
  x
}

#' Read a matrix or acquisition into a signal without changing any value
#' @noRd
.dad_extract <- function(
  data,
  times = NULL,
  wavelengths = NULL,
  array_id = NULL,
  time_axis = 1L,
  saturated = NULL,
  saturation_limit = NULL,
  call = rlang::caller_env()
) {
  units <- c(
    time = NA_character_,
    wavelength = NA_character_,
    value = NA_character_
  )
  source <- list(
    run_id = NA_character_,
    sample_id = NA_character_,
    detector_id = NA_character_,
    stream_id = NA_character_,
    array_id = NA_character_,
    source_id = NA_character_,
    source_sha256 = NA_character_
  )
  point_index <- source_rows <- NULL
  scans <- NULL

  if (inherits(data, "measure_acquisition")) {
    if (!is.null(times) || !is.null(wavelengths) || !is.null(saturated)) {
      cli::cli_abort(
        "An acquisition supplies its own {.arg times}, {.arg wavelengths} and {.arg saturated}.",
        call = call
      )
    }
    read <- .dad_read_acquisition(data, array_id, time_axis, call)
    mat <- read$matrix
    times <- read$times
    wavelengths <- read$wavelengths
    saturated <- read$saturated
    point_index <- read$point_index
    source_rows <- read$source_rows
    units <- read$units
    source <- utils::modifyList(source, read$source)
    scans <- read$scans
  } else if (is.matrix(data) && is.numeric(data)) {
    mat <- unname(data)
    storage.mode(mat) <- "double"
    attributes(mat) <- list(dim = dim(mat))
    times <- .dad_axis(times, rownames(data), nrow(data), "times", call)
    wavelengths <- .dad_axis(
      wavelengths,
      colnames(data),
      ncol(data),
      "wavelengths",
      call
    )
    if (is.null(saturated)) {
      saturated <- matrix(NA, nrow(mat), ncol(mat))
    } else if (!is.logical(saturated) || !identical(dim(saturated), dim(mat))) {
      cli::cli_abort(
        "{.arg saturated} must be a logical matrix with the shape of {.arg data}.",
        call = call
      )
    }
    saturated <- unname(saturated)
  } else {
    cli::cli_abort(
      "{.arg data} must be a numeric matrix (time by wavelength) or a {.cls measure_acquisition}.",
      call = call
    )
  }

  if (!is.null(saturation_limit)) {
    if (
      !is.numeric(saturation_limit) ||
        length(saturation_limit) != 1L ||
        is.na(saturation_limit)
    ) {
      cli::cli_abort("{.arg saturation_limit} must be one number.", call = call)
    }
    saturated <- ifelse(is.na(saturated), FALSE, saturated) |
      (!is.na(mat) & mat >= saturation_limit)
  }

  time_order <- order(times)
  wavelength_order <- order(wavelengths)
  x <- structure(
    list(
      matrix = mat[time_order, wavelength_order, drop = FALSE],
      times = times[time_order],
      wavelengths = wavelengths[wavelength_order],
      saturated = saturated[time_order, wavelength_order, drop = FALSE],
      time_index = time_order,
      wavelength_index = as.list(wavelength_order),
      bands = NULL,
      raw = list(
        matrix = mat,
        times = times,
        wavelengths = wavelengths,
        saturated = saturated,
        point_index = point_index,
        source_rows = source_rows,
        sha256 = .dad_digest(dim(mat), times, wavelengths, mat)
      ),
      source = source,
      units = units,
      operations = NULL,
      blank = NULL,
      baseline = NULL,
      scans = scans
    ),
    class = "measure_dad_signal"
  )
  .dad_record(
    x,
    "read",
    paste(nrow(mat), "scans by", ncol(mat), "wavelengths"),
    list(
      array_id = source$array_id,
      time_axis = as.integer(time_axis),
      saturation_limit = saturation_limit
    )
  )
}

.dad_axis <- function(values, labels, n, arg, call) {
  if (is.null(values)) {
    parsed <- suppressWarnings(as.numeric(labels))
    values <- if (length(parsed) == n && all(is.finite(parsed))) {
      parsed
    } else {
      seq_len(n)
    }
  }
  if (!is.numeric(values) || length(values) != n || !all(is.finite(values))) {
    cli::cli_abort(
      "{.arg {arg}} must be {n} finite number{?s}, one for each {if (arg == 'times') 'row' else 'column'}.",
      call = call
    )
  }
  if (anyDuplicated(values)) {
    cli::cli_abort("{.arg {arg}} has duplicate values.", call = call)
  }
  as.double(values)
}

.dad_read_acquisition <- function(data, array_id, time_axis, call) {
  arrays <- data$arrays
  if (nrow(arrays) == 0L) {
    cli::cli_abort("{.arg data} has no two-dimensional arrays.", call = call)
  }
  if (is.null(array_id)) {
    if (nrow(arrays) > 1L) {
      cli::cli_abort(
        "{.arg data} has {nrow(arrays)} arrays; choose one with {.arg array_id}.",
        call = call
      )
    }
    row <- 1L
  } else {
    row <- match(array_id, arrays$array_id)
    if (is.na(row)) {
      cli::cli_abort(
        "Array {.val {array_id}} was not found in {.arg data}.",
        call = call
      )
    }
  }
  if (length(time_axis) != 1L || !time_axis %in% 1:2) {
    cli::cli_abort("{.arg time_axis} must be 1 or 2.", call = call)
  }
  payload <- arrays$.measures[[row]]
  wavelength_axis <- 3L - as.integer(time_axis)
  t_raw <- as.double(payload[[paste0("location_", time_axis)]])
  w_raw <- as.double(payload[[paste0("location_", wavelength_axis)]])
  if (length(t_raw) == 0L || !all(is.finite(c(t_raw, w_raw)))) {
    cli::cli_abort("The array needs finite coordinates.", call = call)
  }
  times <- sort(unique(t_raw))
  wavelengths <- sort(unique(w_raw))
  cell <- cbind(match(t_raw, times), match(w_raw, wavelengths))
  if (anyDuplicated(cell)) {
    cli::cli_abort(
      "The array has duplicate (time, wavelength) coordinates.",
      call = call
    )
  }
  grid <- function(values, empty) {
    out <- matrix(empty, length(times), length(wavelengths))
    if (length(values) == nrow(cell)) {
      out[cell] <- values
    }
    out
  }
  units <- attr(payload, "dim_units", exact = TRUE)
  stream <- match(arrays$stream_id[[row]], data$streams$stream_id)
  get <- function(table, column, at) {
    value <- if (length(at) == 1L && !is.na(at)) table[[column]][at]
    if (length(value) == 1L) as.character(value) else NA_character_
  }
  injection <- get(data$streams, "injection_id", stream)
  source_id <- get(data$streams, "source_id", stream)
  injections <- data$record$injections
  sources <- data$record$sources
  list(
    matrix = grid(as.double(payload$value), NA_real_),
    times = times,
    wavelengths = wavelengths,
    saturated = grid(as.logical(arrays$.saturated[[row]]), NA),
    point_index = grid(seq_len(nrow(cell)), NA_integer_),
    source_rows = grid(as.integer(arrays$.source_rows[[row]]), NA_integer_),
    units = c(
      time = if (length(units) == 2L) units[[time_axis]] else NA_character_,
      wavelength = if (length(units) == 2L) {
        units[[wavelength_axis]]
      } else {
        NA_character_
      },
      value = get(data$streams, "value_unit", stream)
    ),
    source = list(
      run_id = injection,
      sample_id = get(
        injections,
        "sample_id",
        match(injection, injections$injection_id)
      ),
      detector_id = get(data$streams, "channel_id", stream),
      stream_id = arrays$stream_id[[row]],
      array_id = arrays$array_id[[row]],
      source_id = source_id,
      source_sha256 = get(
        sources,
        "source_sha256",
        match(source_id, sources$source_id)
      )
    ),
    scans = .dad_ms_scans(data, injection, arrays$stream_id[[row]])
  )
}

#' MS scans of the same injection, on the clock of the DAD detector
#' @noRd
.dad_ms_scans <- function(data, injection, dad_stream) {
  streams <- data$streams
  if (is.na(injection) || is.null(data$scans) || nrow(data$scans) == 0L) {
    return(NULL)
  }
  ms <- streams$stream_id[
    streams$injection_id == injection & streams$kind == "ms"
  ]
  scans <- data$scans[
    data$scans$stream_id %in% ms & data$scans$scan_status == "acquired",
  ]
  if (nrow(scans) == 0L) {
    return(NULL)
  }
  context <- attr(data, "measure_ms_metadata", exact = TRUE)$stream_context
  offset <- function(ids) {
    at <- match(ids, context$stream_id)
    list(
      value = (context$detector_offset %||% NA_real_)[at],
      unit = (context$detector_offset_unit %||% NA_character_)[at]
    )
  }
  own <- offset(scans$stream_id)
  dad <- offset(rep(dad_stream, nrow(scans)))
  tibble::tibble(
    stream_id = scans$stream_id,
    scan_id = scans$scan_id,
    scan_index = scans$scan_index,
    retention_time = scans$retention_time,
    time_unit = streams$time_unit[match(scans$stream_id, streams$stream_id)],
    ms_level = scans$ms_level,
    polarity = scans$polarity,
    detector_offset = own$value,
    detector_offset_unit = own$unit,
    dad_offset = dad$value,
    dad_offset_unit = dad$unit,
    .measures = as.list(scans$.measures)
  )
}

.dad_crop <- function(
  x,
  time_range,
  wavelength_range,
  operation,
  call = rlang::caller_env()
) {
  keep_t <- .dad_in_range(x$times, time_range, "time_range", call)
  keep_w <- .dad_in_range(
    x$wavelengths,
    wavelength_range,
    "wavelength_range",
    call
  )
  if (sum(keep_t) < 3L) {
    cli::cli_abort(
      "Only {sum(keep_t)} scan{?s} fall in {.arg time_range}; at least 3 are needed.",
      call = call
    )
  }
  if (!any(keep_w)) {
    cli::cli_abort(
      "No wavelengths fall in {.arg wavelength_range}.",
      call = call
    )
  }
  x$times <- x$times[keep_t]
  x$wavelengths <- x$wavelengths[keep_w]
  x$matrix <- x$matrix[keep_t, keep_w, drop = FALSE]
  x$saturated <- x$saturated[keep_t, keep_w, drop = FALSE]
  x$time_index <- x$time_index[keep_t]
  x$wavelength_index <- x$wavelength_index[keep_w]
  x$bands <- x$bands[keep_w]
  if (!is.null(x$baseline$values)) {
    x$baseline$values <- x$baseline$values[keep_t, keep_w, drop = FALSE]
  }
  describe <- function(range, name) {
    if (is.null(range)) {
      NULL
    } else {
      paste(name, signif(range[1], 6), "to", signif(range[2], 6))
    }
  }
  .dad_record(
    x,
    operation,
    paste(
      c(
        describe(time_range, "time"),
        describe(wavelength_range, "wavelength")
      ),
      collapse = ", "
    ),
    list(time_range = time_range, wavelength_range = wavelength_range)
  )
}

.dad_fill_missing <- function(x, missing, call = rlang::caller_env()) {
  bad <- !is.finite(x$matrix)
  if (!any(bad)) {
    return(x)
  }
  if (missing == "error") {
    cli::cli_abort(
      c(
        "{sum(bad)} cell{?s} of the array {?is/are} missing or not finite.",
        i = "Crop to a complete region, or use {.code missing = \"interpolate\"}."
      ),
      call = call
    )
  }
  for (j in which(colSums(bad) > 0L)) {
    ok <- !bad[, j]
    gaps <- which(!ok)
    if (
      sum(ok) < 2L || min(gaps) < min(which(ok)) || max(gaps) > max(which(ok))
    ) {
      cli::cli_abort(
        "Wavelength {x$wavelengths[j]} is missing readings at the edge, which cannot be interpolated.",
        call = call
      )
    }
    x$matrix[gaps, j] <- stats::approx(
      x$times[ok],
      x$matrix[ok, j],
      xout = x$times[gaps]
    )$y
  }
  .dad_record(
    x,
    "fill missing",
    paste(sum(bad), "cells by linear interpolation in time"),
    list(n_filled = sum(bad), method = "linear in time")
  )
}

.dad_grid_step <- function(v) {
  if (length(v) < 2L) 1 else stats::median(diff(v))
}

.dad_same_grid <- function(a, b) {
  length(a) == length(b) && all(abs(a - b) <= 1e-6 * .dad_grid_step(a))
}

#' Linear interpolation of a matrix onto new row and column coordinates
#' @noRd
.dad_interpolate <- function(mat, from_t, from_w, to_t, to_w) {
  along <- function(m, from, to) {
    if (.dad_same_grid(from, to)) {
      return(m)
    }
    at <- findInterval(to, from, rightmost.closed = TRUE, all.inside = TRUE)
    part <- (to - from[at]) / (from[at + 1L] - from[at])
    m[at, , drop = FALSE] * (1 - part) + m[at + 1L, , drop = FALSE] * part
  }
  t(along(t(along(mat, from_t, to_t)), from_w, to_w))
}

#' Interpolated saturation: a reading is suspect when a neighbor it uses is
#' @noRd
.dad_interpolate_mask <- function(mask, from_t, from_w, to_t, to_w) {
  touched <- function(flag) {
    .dad_interpolate(flag + 0, from_t, from_w, to_t, to_w) > 1e-9
  }
  hit <- touched(!is.na(mask) & mask)
  out <- matrix(FALSE, length(to_t), length(to_w))
  out[touched(is.na(mask))] <- NA
  out[hit] <- TRUE
  out
}

.dad_subtract_blank <- function(
  x,
  blank,
  alignment,
  call = rlang::caller_env()
) {
  if (!inherits(blank, "measure_dad_signal")) {
    cli::cli_abort(
      c(
        "{.arg blank} must name the run it came from.",
        i = "Use {.code measure_dad_prepare(blank, ..., run_id = \"blank-1\")}."
      ),
      call = call
    )
  }
  blank_id <- blank$source$run_id
  if (is.na(blank_id)) {
    cli::cli_abort("Give the blank a {.arg run_id}.", call = call)
  }
  if (identical(blank_id, x$source$run_id)) {
    cli::cli_abort(
      "The blank and the sample are both run {.val {blank_id}}.",
      call = call
    )
  }
  changed <- setdiff(
    blank$operations$operation,
    c("read", "crop", "window", "fill missing")
  )
  if (length(changed) > 0L) {
    cli::cli_abort(
      "The blank must hold measured values, but it was changed by: {.val {changed}}.",
      call = call
    )
  }

  sides <- list(sample = c(x$units), blank = c(blank$units))
  sides$sample[["detector"]] <- x$source$detector_id
  sides$blank[["detector"]] <- blank$source$detector_id
  unknown <- is.na(sides$sample) | is.na(sides$blank)
  differs <- !unknown & sides$sample != sides$blank
  if (any(differs)) {
    what <- names(sides$sample)[differs]
    shown <- paste0(
      what,
      ": ",
      sides$sample[differs],
      " in the sample, ",
      sides$blank[differs],
      " in the blank"
    )
    cli::cli_abort(
      c(
        "The blank does not match the sample.",
        stats::setNames(shown, rep("x", length(shown)))
      ),
      call = call
    )
  }

  same <- .dad_same_grid(x$times, blank$times) &&
    .dad_same_grid(x$wavelengths, blank$wavelengths)
  inside <- function(v, range) {
    slack <- 1e-6 * .dad_grid_step(range)
    min(v) >= min(range) - slack && max(v) <= max(range) + slack
  }
  if (!same) {
    if (
      !inside(x$times, blank$times) || !inside(x$wavelengths, blank$wavelengths)
    ) {
      cli::cli_abort(
        "The blank does not cover the time and wavelength range of the sample.",
        call = call
      )
    }
    if (alignment == "exact") {
      # A blank that covers more than a cropped sample still matches exactly
      # when it has a reading at every sample coordinate.
      near <- function(to, from) {
        at <- vapply(to, function(v) which.min(abs(from - v)), integer(1))
        ok <- all(abs(from[at] - to) <= 1e-6 * .dad_grid_step(from))
        if (ok) at
      }
      rows <- near(x$times, blank$times)
      cols <- near(x$wavelengths, blank$wavelengths)
      if (is.null(rows) || is.null(cols)) {
        cli::cli_abort(
          c(
            "The blank was measured on a different grid.",
            i = "Use {.code blank_alignment = \"interpolate\"} to read it at the sample's coordinates."
          ),
          call = call
        )
      }
      values <- blank$matrix[rows, cols, drop = FALSE]
      mask <- blank$saturated[rows, cols, drop = FALSE]
      how <- "exact"
    } else {
      values <- .dad_interpolate(
        blank$matrix,
        blank$times,
        blank$wavelengths,
        x$times,
        x$wavelengths
      )
      mask <- .dad_interpolate_mask(
        blank$saturated,
        blank$times,
        blank$wavelengths,
        x$times,
        x$wavelengths
      )
      how <- "linear interpolation"
    }
  } else {
    values <- blank$matrix
    mask <- blank$saturated
    how <- "exact"
  }

  x$matrix <- x$matrix - values
  # An unchecked blank does not make a checked sample unchecked, but a
  # saturated blank spoils the difference.
  x$saturated[!is.na(mask) & mask] <- TRUE
  x$blank <- list(
    source = blank$source,
    sha256 = blank$raw$sha256,
    alignment = how,
    values = values
  )
  unverified <- names(sides$sample)[unknown]
  .dad_record(
    x,
    "subtract blank",
    paste0(
      blank_id,
      ", grid: ",
      how,
      if (length(unverified) > 0L) {
        paste0("; not declared, so not compared: ", toString(unverified))
      }
    ),
    list(
      blank_run_id = blank_id,
      blank_sha256 = blank$raw$sha256,
      alignment = how,
      not_compared = unverified
    )
  )
}

.dad_resample <- function(
  x,
  time_grid,
  wavelength_grid,
  call = rlang::caller_env()
) {
  make <- function(grid, from, arg) {
    if (is.null(grid)) {
      return(from)
    }
    if (!is.numeric(grid) || !all(is.finite(grid)) || length(grid) == 0L) {
      cli::cli_abort("{.arg {arg}} must be finite numbers.", call = call)
    }
    if (length(grid) == 1L) {
      if (grid <= 0 || grid > diff(range(from))) {
        cli::cli_abort(
          "A step in {.arg {arg}} must be positive and fit in the measured range.",
          call = call
        )
      }
      grid <- seq(min(from), max(from), by = grid)
    }
    if (is.unsorted(grid, strictly = TRUE)) {
      cli::cli_abort("{.arg {arg}} must increase.", call = call)
    }
    if (min(grid) < min(from) || max(grid) > max(from)) {
      cli::cli_abort(
        "{.arg {arg}} reaches outside the measured range; values are never extrapolated.",
        call = call
      )
    }
    as.double(grid)
  }
  new_t <- make(time_grid, x$times, "time_grid")
  new_w <- make(wavelength_grid, x$wavelengths, "wavelength_grid")
  nearest <- function(to, from) {
    vapply(to, function(v) which.min(abs(from - v)), integer(1))
  }
  before <- c(length(x$times), length(x$wavelengths))
  x$matrix <- .dad_interpolate(x$matrix, x$times, x$wavelengths, new_t, new_w)
  x$saturated <- .dad_interpolate_mask(
    x$saturated,
    x$times,
    x$wavelengths,
    new_t,
    new_w
  )
  x$time_index <- x$time_index[nearest(new_t, x$times)]
  x$wavelength_index <- x$wavelength_index[nearest(new_w, x$wavelengths)]
  x$times <- new_t
  x$wavelengths <- new_w
  .dad_record(
    x,
    "resample",
    paste0(
      paste(before, collapse = " by "),
      " to ",
      length(new_t),
      " by ",
      length(new_w),
      ", linear"
    ),
    list(
      time_grid = if (!is.null(time_grid)) new_t,
      wavelength_grid = if (!is.null(wavelength_grid)) new_w,
      method = "linear"
    )
  )
}

.dad_combine_bands <- function(x, bands, summary, call = rlang::caller_env()) {
  if (!is.list(bands) || length(bands) == 0L || !rlang::is_named(bands)) {
    cli::cli_abort("{.arg bands} must be a named list of pairs.", call = call)
  }
  if (anyDuplicated(names(bands))) {
    cli::cli_abort("{.arg bands} must have unique names.", call = call)
  }
  members <- lapply(names(bands), function(name) {
    which(.dad_in_range(
      x$wavelengths,
      bands[[name]],
      paste0("bands$", name),
      call
    ))
  })
  empty <- lengths(members) == 0L
  if (any(empty)) {
    cli::cli_abort(
      "No wavelengths fall in band{?s} {.val {names(bands)[empty]}}.",
      call = call
    )
  }
  center <- vapply(members, function(m) mean(x$wavelengths[m]), numeric(1))
  if (anyDuplicated(center)) {
    cli::cli_abort("Two bands have the same center wavelength.", call = call)
  }
  members <- members[order(center)]
  labels <- names(bands)[order(center)]
  x$matrix <- vapply(
    members,
    function(m) .dad_row_summary(x$matrix[, m, drop = FALSE], summary),
    numeric(length(x$times))
  )
  x$saturated <- vapply(
    members,
    function(m) apply(x$saturated[, m, drop = FALSE], 1L, any),
    logical(length(x$times))
  )
  x$wavelength_index <- lapply(members, function(m) {
    unlist(x$wavelength_index[m])
  })
  x$wavelengths <- sort(center)
  x$bands <- labels
  .dad_record(
    x,
    "combine bands",
    paste0(toString(labels), " (", summary, ")"),
    list(bands = bands, summary = summary)
  )
}

.dad_subtract_baseline <- function(
  x,
  method,
  lambda,
  p,
  engine,
  call = rlang::caller_env()
) {
  rlang::check_number_decimal(
    lambda,
    min = 0,
    allow_null = TRUE,
    allow_infinite = FALSE,
    call = call
  )
  rlang::check_number_decimal(
    p,
    allow_null = TRUE,
    allow_infinite = FALSE,
    call = call
  )
  if (method == "linear") {
    if (engine == "mocca2") {
      cli::cli_abort("MOCCA2 has no linear baseline.", call = call)
    }
    if (!is.null(lambda) || !is.null(p)) {
      cli::cli_abort(
        "A linear baseline has no {.arg baseline_lambda} or {.arg baseline_p}.",
        call = call
      )
    }
  } else {
    default_p <- list(
      native = list(als = 0.01, arpls = NULL, flatfit = 0.03),
      mocca2 = list(als = 0.001, arpls = 2, flatfit = 0.03)
    )[[engine]][[method]]
    if (is.null(default_p) && !is.null(p)) {
      cli::cli_abort(
        "The native arPLS baseline has no {.arg baseline_p}.",
        call = call
      )
    }
    p <- p %||% default_p
    lambda <- lambda %||%
      if (engine == "native" && method != "flatfit") 1e5 else 1
    limit <- if (method == "arpls") Inf else 1
    if (!is.null(p) && (p <= 0 || p >= limit)) {
      cli::cli_abort(
        "{.arg baseline_p} must be positive{if (limit == 1) ' and below 1'}.",
        call = call
      )
    }
  }
  if (length(x$times) < 5L) {
    cli::cli_abort("A baseline needs at least 5 scans.", call = call)
  }

  version <- as.character(utils::packageVersion("measure"))
  notes <- character()
  if (engine == "mocca2") {
    fit <- .mocca2_baseline(x$matrix, method, lambda, p, call)
    values <- fit$baseline
    version <- fit$version
    notes <- fit$messages
  } else {
    one <- switch(
      method,
      linear = function(y) {
        n <- length(y)
        y[1L] + (y[n] - y[1L]) * (x$times - x$times[1L]) / diff(range(x$times))
      },
      als = function(y) .als_baseline(y, lambda, p, max_iter = 50L),
      arpls = function(y) {
        .arpls_baseline(y, lambda, max_iter = 50L, tol = 1e-5)
      },
      flatfit = function(y) .flatfit_baseline(y, lambda, p)
    )
    values <- apply(x$matrix, 2L, one)
  }
  x$matrix <- x$matrix - values
  settings <- list(
    method = method,
    engine = engine,
    engine_version = version,
    lambda = lambda,
    p = p,
    messages = notes
  )
  x$baseline <- c(settings, list(values = values))
  .dad_record(
    x,
    "subtract baseline",
    paste0(
      method,
      " at each wavelength, ",
      engine,
      if (!is.null(lambda)) paste0(", lambda ", format(lambda)),
      if (!is.null(p)) paste0(", p ", format(p))
    ),
    settings
  )
}

#' FlatFit baseline: a smooth curve that trusts flat stretches most
#'
#' Weights are the inverse of the scaled squared slope plus squared curvature,
#' as in MOCCA2. The penalty scales with the fourth power of the length.
#' @noRd
.flatfit_baseline <- function(y, lambda, p) {
  n <- length(y)
  window <- max(5L, as.integer(n * p))
  window <- window + (window %% 2L == 0L)
  window <- min(window, n - (n %% 2L == 0L))
  slope <- .savgol_slope(y, window)
  curvature <- c(
    slope[2L] - slope[1L],
    (slope[-(1:2)] - slope[-((n - 1L):n)]) / 2,
    slope[n] - slope[n - 1L]
  )
  share <- function(v) {
    v <- v^2
    if (sum(v) > 0) v / sum(v) else v
  }
  weight <- 1 / (share(slope) + share(curvature) + 1e-10)
  # Only the ratio of weight to penalty matters; keep both near one.
  scale <- stats::median(weight)
  .whittaker_smooth(y, weight / scale, lambda * n^4 / scale)
}

#' Savitzky-Golay first derivative of a cubic, with polynomial ends
#' @noRd
.savgol_slope <- function(y, window) {
  n <- length(y)
  half <- (window - 1L) / 2L
  design <- outer(-half:half, 0:3, `^`)
  fit <- solve(crossprod(design), t(design))
  out <- numeric(n)
  middle <- seq.int(half + 1L, n - half)
  out[middle] <- vapply(
    middle,
    function(i) sum(fit[2L, ] * y[(i - half):(i + half)]),
    numeric(1)
  )
  ends <- function(rows, at) {
    beta <- fit %*% y[rows]
    beta[2L] + 2 * beta[3L] * at + 3 * beta[4L] * at^2
  }
  out[seq_len(half)] <- ends(seq_len(window), seq.int(-half, -1L))
  out[seq.int(n - half + 1L, n)] <- ends(
    seq.int(n - window + 1L, n),
    seq_len(half)
  )
  out
}
