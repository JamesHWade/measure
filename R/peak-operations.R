# ==============================================================================
# Peak Operations
#
# This file contains steps for peak detection and analysis:
# - step_measure_peaks_detect: Detect peaks in measurements
# - step_measure_peaks_integrate: Calculate peak areas
# - step_measure_peaks_properties: Calculate peak metrics
# - step_measure_peaks_filter: Filter peaks by criteria
# - step_measure_peaks_to_table: Convert peaks to tidy table
# ==============================================================================

# ==============================================================================
# Peak data structures
# ==============================================================================

#' Create a new peaks tibble
#'
#' Creates a `peaks_tbl` with the standard peak columns. Additional columns can
#' carry technique-specific metadata and are kept with the returned tibble.
#'
#' @param peak_id Integer vector of peak identifiers.
#' @param location Numeric vector of peak locations (e.g., retention time).
#' @param height Numeric vector of peak heights.
#' @param left_base Numeric vector of left baseline locations.
#' @param right_base Numeric vector of right baseline locations.
#' @param area Numeric vector of peak areas (can be NA if not yet calculated).
#' @param ... Additional named columns to include after the standard columns.
#'
#' @return A tibble with class `peaks_tbl` and the standard peak columns,
#'   followed by any additional columns supplied through `...`.
#'
#' @examples
#' new_peaks_tbl(
#'   peak_id = 1L,
#'   location = 4.2,
#'   height = 3.1,
#'   left_base = 3.9,
#'   right_base = 4.5,
#'   area = 0.8,
#'   algorithm_score = 0.97
#' )
#'
#' @export
new_peaks_tbl <- function(
  peak_id = integer(),
  location = double(),
  height = double(),
  left_base = double(),
  right_base = double(),
  area = double(),
  ...
) {
  x <- tibble::tibble(
    peak_id = peak_id,
    location = location,
    height = height,
    left_base = left_base,
    right_base = right_base,
    area = area,
    ...
  )
  class(x) <- c("peaks_tbl", class(x))
  x
}

#' Create a new peaks list
#'
#' Wraps a list of peak tables as a `peaks_list` for use in a data frame
#' column. Additional columns on each peak table are preserved.
#'
#' @param x A list of peak tibbles, usually created by [new_peaks_tbl()].
#'
#' @return A list-like vector with class `peaks_list`.
#'
#' @examples
#' peaks <- new_peaks_tbl(
#'   peak_id = 1L,
#'   location = 4.2,
#'   height = 3.1,
#'   left_base = 3.9,
#'   right_base = 4.5,
#'   area = 0.8,
#'   algorithm_score = 0.97
#' )
#' new_peaks_list(list(peaks))
#'
#' @export
new_peaks_list <- function(x = list()) {
  if (!is.list(x)) {
    cli::cli_abort("{.arg x} must be a list.")
  }
  # Use vctrs for proper list-column behavior
  x <- vctrs::new_list_of(
    x,
    ptype = new_peaks_tbl(),
    class = "peaks_list"
  )
  x
}

#' Test if object is a peaks list
#' @param x Object to test.
#' @return Logical.
#' @export
is_peaks_list <- function(x) {
  inherits(x, "peaks_list")
}

#' @export
format.peaks_list <- function(x, ...) {
  if (length(x) == 0) {
    return(character())
  }
  n_peaks <- vapply(x, nrow, integer(1))
  paste0("<peaks [", n_peaks, "]>")
}

#' Find peaks columns in a data frame
#' @param data A data frame.
#' @return Character vector of column names.
#' @export
find_peaks_cols <- function(data) {
  if (!is.data.frame(data)) {
    cli::cli_abort("{.arg data} must be a data frame.")
  }
  is_peaks <- vapply(data, is_peaks_list, logical(1))
  names(data)[is_peaks]
}

# ==============================================================================
# Peak detection algorithms
# ==============================================================================

#' Find interior local maxima, counting a flat top once at its midpoint
#'
#' Clipped, rounded and digitized signals can repeat the highest reading. A run
#' of equal readings is a maximum when the readings on both sides are lower.
#' @noRd
.local_maxima <- function(value) {
  runs <- rle(value)
  heights <- runs$values
  n <- length(heights)
  if (n < 3) {
    return(integer())
  }
  inner <- seq(2L, n - 1L)
  top <- inner[which(
    heights[inner] > heights[inner - 1L] & heights[inner] > heights[inner + 1L]
  )]
  last <- cumsum(runs$lengths)[top]
  first <- last - runs$lengths[top] + 1L
  (first + last) %/% 2L
}

#' Detect peaks using derivative method
#' @noRd
.detect_peaks_derivative <- function(
  location,
  value,
  min_height = 0,
  min_distance = 0
) {
  n <- length(value)
  if (n < 3) {
    return(new_peaks_tbl())
  }

  # First derivative (forward difference)
  d1 <- diff(value)

  # Find zero crossings (positive to negative = peak)
  peaks_idx <- which(d1[-length(d1)] > 0 & d1[-1] <= 0) + 1

  if (length(peaks_idx) == 0) {
    return(new_peaks_tbl())
  }

  # Filter by minimum height
  if (min_height > 0) {
    peaks_idx <- peaks_idx[value[peaks_idx] >= min_height]
  }

  if (length(peaks_idx) == 0) {
    return(new_peaks_tbl())
  }

  # Filter by minimum distance (O(n) incremental approach)
  if (min_distance > 0 && length(peaks_idx) > 1) {
    # Sort by height descending to keep highest peaks
    height_order <- order(value[peaks_idx], decreasing = TRUE)
    sorted_idx <- peaks_idx[height_order]
    n_peaks <- length(sorted_idx)

    keep <- logical(n_peaks)
    keep[1] <- TRUE # Always keep the highest peak
    kept_locs <- numeric(n_peaks)
    kept_locs[1] <- location[sorted_idx[1]]
    n_kept <- 1L

    for (i in seq_len(n_peaks)[-1]) {
      current_loc <- location[sorted_idx[i]]
      if (all(abs(current_loc - kept_locs[seq_len(n_kept)]) >= min_distance)) {
        keep[i] <- TRUE
        n_kept <- n_kept + 1L
        kept_locs[n_kept] <- current_loc
      }
    }

    # Restore original order (by location)
    kept_idx <- sorted_idx[keep]
    peaks_idx <- kept_idx[order(location[kept_idx])]
  }

  if (length(peaks_idx) == 0) {
    return(new_peaks_tbl())
  }

  # Find peak bases (local minima on each side)
  left_bases <- integer(length(peaks_idx))
  right_bases <- integer(length(peaks_idx))

  for (i in seq_along(peaks_idx)) {
    pk <- peaks_idx[i]

    # Find left base (search backwards for local minimum, stopping at NA gaps)
    left_idx <- pk - 1
    while (
      left_idx > 1 &&
        !is.na(value[left_idx]) &&
        !is.na(value[left_idx - 1]) &&
        value[left_idx] >= value[left_idx - 1]
    ) {
      left_idx <- left_idx - 1
    }
    if (is.na(value[left_idx])) {
      left_idx <- pk
    }
    left_bases[i] <- left_idx

    # Find right base (search forwards for local minimum, stopping at NA gaps)
    right_idx <- pk + 1
    while (
      right_idx < n &&
        !is.na(value[right_idx]) &&
        !is.na(value[right_idx + 1]) &&
        value[right_idx] >= value[right_idx + 1]
    ) {
      right_idx <- right_idx + 1
    }
    if (is.na(value[right_idx])) {
      right_idx <- pk
    }
    right_bases[i] <- right_idx
  }

  new_peaks_tbl(
    peak_id = seq_along(peaks_idx),
    location = location[peaks_idx],
    height = value[peaks_idx],
    left_base = location[left_bases],
    right_base = location[right_bases],
    area = rep(NA_real_, length(peaks_idx))
  )
}

#' Detect peaks using prominence method
#' @noRd
.detect_peaks_prominence <- function(
  location,
  value,
  min_prominence = 0,
  min_height = 0,
  min_distance = 0,
  boundary_baseline = NULL,
  boundary_tolerance = NULL
) {
  band <- .prominence_boundary_band(
    location,
    value,
    boundary_baseline,
    boundary_tolerance
  )
  n <- length(value)
  if (n < 3) {
    return(new_peaks_tbl())
  }

  peaks_idx <- .local_maxima(value)

  if (length(peaks_idx) == 0) {
    return(new_peaks_tbl())
  }

  # Prominence is the height above the higher of the two contour bases
  bases <- .Call(measure_prominence, as.double(value), as.integer(peaks_idx))
  left_bases <- bases[[1]]
  right_bases <- bases[[2]]
  prominences <- value[peaks_idx] - pmax(value[left_bases], value[right_bases])

  # Filter by prominence
  if (min_prominence > 0) {
    keep <- prominences >= min_prominence
    peaks_idx <- peaks_idx[keep]
    prominences <- prominences[keep]
    left_bases <- left_bases[keep]
    right_bases <- right_bases[keep]
  }

  if (length(peaks_idx) == 0) {
    return(new_peaks_tbl())
  }

  # Filter by minimum height
  if (min_height > 0) {
    keep <- value[peaks_idx] >= min_height
    peaks_idx <- peaks_idx[keep]
    prominences <- prominences[keep]
    left_bases <- left_bases[keep]
    right_bases <- right_bases[keep]
  }

  if (length(peaks_idx) == 0) {
    return(new_peaks_tbl())
  }

  # Filter by minimum distance (O(n) incremental approach)
  if (min_distance > 0 && length(peaks_idx) > 1) {
    # Sort by prominence descending to keep most prominent peaks
    prom_order <- order(prominences, decreasing = TRUE)
    n_peaks <- length(prom_order)

    keep <- logical(n_peaks)
    keep[1] <- TRUE # Always keep the most prominent peak
    kept_locs <- numeric(n_peaks)
    kept_locs[1] <- location[peaks_idx[prom_order[1]]]
    n_kept <- 1L

    for (i in seq_len(n_peaks)[-1]) {
      current_loc <- location[peaks_idx[prom_order[i]]]
      if (all(abs(current_loc - kept_locs[seq_len(n_kept)]) >= min_distance)) {
        keep[i] <- TRUE
        n_kept <- n_kept + 1L
        kept_locs[n_kept] <- current_loc
      }
    }

    # Get indices of kept peaks in original order
    kept_order <- prom_order[keep]
    kept_order <- kept_order[order(location[peaks_idx[kept_order]])]

    peaks_idx <- peaks_idx[kept_order]
    left_bases <- left_bases[kept_order]
    right_bases <- right_bases[kept_order]
  }

  if (length(peaks_idx) == 0) {
    return(new_peaks_tbl())
  }

  clipped_bases <- .clip_peak_bases_to_valleys(
    value,
    peaks_idx,
    left_bases,
    right_bases
  )
  if (!is.null(band)) {
    clipped_bases <- .prominence_return_bounds(
      location,
      value,
      peaks_idx,
      clipped_bases,
      band
    )
  }

  # Evaluate contour coordinates before tibble construction so `location`
  # cannot resolve to the new peak-location column inside `tibble()`.
  prominence_left_base <- location[left_bases]
  prominence_right_base <- location[right_bases]

  new_peaks_tbl(
    peak_id = seq_along(peaks_idx),
    location = location[peaks_idx],
    height = value[peaks_idx],
    left_base = location[clipped_bases$left],
    right_base = location[clipped_bases$right],
    area = rep(NA_real_, length(peaks_idx)),
    prominence_left_base = prominence_left_base,
    prominence_right_base = prominence_right_base
  )
}

#' Clip prominence bounds between adjacent retained peaks
#'
#' Bounds are sample indices in acquisition order. A tied minimum is resolved
#' at its first sample in that order.
#' @noRd
.clip_peak_bases_to_valleys <- function(
  value,
  peaks_idx,
  left_bases,
  right_bases
) {
  if (length(peaks_idx) < 2L) {
    return(list(left = left_bases, right = right_bases))
  }

  by_sample <- order(peaks_idx)
  for (k in seq_len(length(by_sample) - 1L)) {
    first <- by_sample[k]
    second <- by_sample[k + 1L]
    between <- seq.int(peaks_idx[first], peaks_idx[second])
    valley <- between[which.min(value[between])]

    right_bases[first] <- min(right_bases[first], valley)
    left_bases[second] <- max(left_bases[second], valley)
  }

  list(left = left_bases, right = right_bases)
}

# ==============================================================================
# step_measure_peaks_detect
# ==============================================================================

.is_peak_tune_parameter <- function(x) {
  rlang::is_call(x, "tune")
}

.validate_peak_tuning <- function(step, preparing = FALSE) {
  params <- step$algorithm_params
  nested <- vapply(params, .contains_tune_marker, logical(1))
  if (any(nested)) {
    keys <- names(params)
    if (
      is.null(keys) || anyNA(keys) || !all(nzchar(keys)) || anyDuplicated(keys)
    ) {
      cli::cli_abort(
        "Tuning {.arg algorithm_params} requires unique, non-empty parameter names."
      )
    }
    markers <- keys[nested]
    unsupported <- setdiff(markers, .peak_cwt_tunable_names(step))
    if (length(unsupported)) {
      cli::cli_abort(
        "Nested tuning is unsupported for {.val {unsupported}} with detector {.val {step$algorithm}}."
      )
    }
    if (!all(vapply(params[nested], .is_peak_tune_parameter, logical(1)))) {
      cli::cli_abort(
        "Supply a single {.fn tune::tune} marker for each tunable detector parameter."
      )
    }
    if (preparing) {
      cli::cli_abort(
        "Finalize the unresolved detector tuning parameters {.val {markers}} before preparing the recipe."
      )
    }
  }

  direct <- c("min_height", "min_distance", "min_prominence", "snr_threshold")
  tuned <- direct[vapply(step[direct], .is_peak_tune_parameter, logical(1))]
  overridden <- intersect(tuned, names(params))
  if ("snr_threshold" %in% tuned && "min_height" %in% names(params)) {
    overridden <- union(overridden, "snr_threshold")
  }
  if (length(overridden)) {
    cli::cli_abort(
      "An entry in {.arg algorithm_params} overrides the direct tuning parameter {.val {overridden}}."
    )
  }
}

.validate_peak_nonnegative <- function(x, arg, allow_logical = FALSE) {
  if (.is_peak_tune_parameter(x)) {
    return(invisible(NULL))
  }

  if (allow_logical && is.logical(x) && length(x) == 1L && !is.na(x)) {
    return(invisible(NULL))
  }

  if (!is.numeric(x) || length(x) != 1L || !is.finite(x) || x < 0) {
    if (allow_logical) {
      cli::cli_abort(
        "{.arg {arg}} must be `FALSE`, `TRUE`, or a single finite, non-negative number."
      )
    }
    cli::cli_abort(
      "{.arg {arg}} must be a single finite, non-negative number."
    )
  }

  invisible(NULL)
}

.validate_peak_fit_iterations <- function(x) {
  if (.is_peak_tune_parameter(x)) {
    return(invisible(NULL))
  }

  if (
    !is.numeric(x) ||
      length(x) != 1L ||
      !is.finite(x) ||
      x < 1 ||
      x != trunc(x) ||
      x > .Machine$integer.max
  ) {
    cli::cli_abort(
      "{.arg max_iter} must be a single finite positive integer."
    )
  }

  invisible(NULL)
}

.validate_peak_fit_r_squared <- function(x) {
  if (.is_peak_tune_parameter(x)) {
    return(invisible(NULL))
  }

  if (
    !is.numeric(x) ||
      length(x) != 1L ||
      !is.finite(x) ||
      x < 0 ||
      x > 1
  ) {
    cli::cli_abort(
      paste(
        "{.arg quality_threshold} must be a single finite number",
        "between 0 and 1."
      )
    )
  }

  invisible(NULL)
}

.validate_peak_detection_parameters <- function(
  min_height,
  min_distance,
  min_prominence,
  snr_threshold
) {
  .validate_peak_nonnegative(min_height, "min_height")
  .validate_peak_nonnegative(min_distance, "min_distance")
  .validate_peak_nonnegative(min_prominence, "min_prominence")
  .validate_peak_nonnegative(
    snr_threshold,
    "snr_threshold",
    allow_logical = TRUE
  )
  invisible(NULL)
}

#' Detect Peaks in Measurements
#'
#' `step_measure_peaks_detect()` creates a *specification* of a recipe step that
#' detects peaks in measurement data and stores them in a new `.peaks` column.
#'
#' @param recipe A recipe object.
#' @param algorithm Peak detection algorithm. One of `"prominence"` (default),
#'   `"derivative"`, `"local_maxima"`, `"cwt"`, or any algorithm registered via
#'   [register_peak_algorithm()]. Use [peak_algorithms()] to see available
#'   algorithms.
#' @param min_height Minimum peak height in the measurement's signal units. If
#'   `snr_threshold = TRUE`, the existing logical mode interprets this as a
#'   multiple of the signal's median absolute deviation (MAD).
#' @param min_distance Minimum distance between peaks in x-axis units.
#' @param min_prominence Minimum peak prominence (only for `algorithm = "prominence"`).
#' @param snr_threshold `FALSE` (default) disables SNR filtering; `TRUE` retains
#'   the legacy behavior of interpreting `min_height` as an SNR multiple. A
#'   non-negative number sets an additional minimum SNR threshold in MAD units.
#'   In numeric mode, a candidate must meet both the absolute `min_height` and
#'   SNR thresholds. A numeric value of zero adds no SNR filtering.
#' @param algorithm_params Named list of additional algorithm-specific parameters.
#'   These are passed to the algorithm function along with the standard parameters.
#' @param measures Optional character vector of measure column names.
#' @param role Not used.
#' @param trained Logical indicating if the step has been trained.
#' @param skip Logical. Should the step be skipped when baking?
#' @param id Unique step identifier.
#'
#' @return An updated recipe with the new step added.
#'
#' @details
#' This step detects peaks in measurement data and creates a new `.peaks`
#' column containing the detected peaks for each sample. The original
#' `.measures` column is preserved.
#'
#' **Detection algorithms:**
#'
#' - `"prominence"` (default): Finds local maxima and calculates their prominence
#'   (the height above the surrounding contour). Use `min_prominence` to
#'   exclude maxima below the chosen prominence threshold.
#'
#' - `"derivative"`: Finds peaks by detecting zero-crossings in the first
#'   derivative. Noise can introduce additional zero-crossings.
#'
#' - `"local_maxima"`: Finds local maxima above the chosen height threshold,
#'   including maxima caused by noise.
#'
#' - `"cwt"`: Links Mexican-hat wavelet maxima across widths to identify
#'   persistent peaks. Requires a uniformly spaced axis. See
#'   [peak_detection_cwt] for widths, local SNR, missing data, and limits.
#'
#' Additional algorithms can be registered by technique packs using
#' [register_peak_algorithm()].
#'
#' Rounded or clipped signals can repeat the highest reading. `"prominence"`
#' and `"local_maxima"` count such a flat top as one peak at its midpoint. If
#' the detector saturated, the area is too small. This step can't tell
#' saturation from rounding, so check the detector's range.
#'
#' The detection thresholds are tunable with [peak_min_height()],
#' [peak_min_distance()], [peak_min_prominence()], and
#' [peak_snr_threshold()]. The default search ranges are only starting points:
#' height and prominence use signal units, distance uses x-axis units, and SNR
#' uses MAD units. Adjust the ranges to the measurement scale. Prominence is
#' offered as a tunable threshold only for the built-in prominence algorithm.
#' For the built-in CWT detector, use, for example,
#' `algorithm_params = list(min_snr = tune::tune("ridge_snr"))` to search
#' over wavelet ridge SNR. A grid column named `ridge_snr` supplies the
#' candidate values. See [cwt_min_snr()] for the supported scalar controls.
#'
#' **Peak properties stored:**
#'
#' - `peak_id`: Integer identifier
#' - `location`: X-axis position of peak apex
#' - `height`: Y-value at peak apex
#' - `left_base`, `right_base`: X-axis positions of peak integration bounds
#' - `prominence_left_base`, `prominence_right_base`: Original contour bases
#'   for prominence-based detection
#' - `area`: Initially NA; use `step_measure_peaks_integrate()` to calculate
#'
#' For `algorithm = "prominence"`, each pair of adjacent retained peaks is
#' bounded at the lowest sampled value between their apexes. If values tie, the
#' first sample in acquisition order is used. These bounds do not overlap in
#' their interiors. The original prominence contour bases are retained in
#' `prominence_left_base` and `prominence_right_base` for prominence
#' calculations. This rule considers retained peaks only, so a filtered-out
#' neighboring peak does not create a boundary. A low sample can also be far
#' from its peak on a noisy or sloped baseline, so these bounds do not by
#' themselves remove baseline or noise bias.
#'
#' To end a prominence peak when the signal returns to a known baseline,
#' supply both `boundary_baseline` and `boundary_tolerance` in
#' `algorithm_params`. The baseline is a finite signal level or a function
#' of the location vector returning a level or one value per location.
#' Set the positive tolerance in signal units, for example from independent
#' blank or noise measurements. For a zero-corrected trace with a noise
#' standard deviation of 0.05, `list(boundary_baseline = 0,
#' boundary_tolerance = 0.15)` places the band three standard deviations
#' above zero.
#'
#' Starting at the apex, each boundary is the nearest sample on that side
#' at or below baseline plus tolerance, inside the default clipped bounds.
#' This requires a finite signal on a strictly monotonic axis, an apex above
#' the band and a sampled return on both sides. An unresolved peak raises an
#' error with its location. A noise excursion can end a window early, and
#' unresolved neighbors can contribute to the same window if the signal
#' stays above the band between them. The original contours still determine
#' prominence. Integration uses its own `baseline` setting.
#'
#' Deconvolution uses current `left_base` and `right_base` as finite limits, so
#' fitted areas omit model tails outside them.
#'
#' Use [step_measure_peaks_properties()] to calculate additional peak metrics
#' such as prominence and full width at half maximum (FWHM).
#'
#' @seealso [peak_algorithms()], [register_peak_algorithm()]
#' @family peak-operations
#' @export
#'
#' @examples
#' library(recipes)
#'
#' rec <- recipe(water + fat + protein ~ ., data = meats_long) |>
#'   update_role(id, new_role = "id") |>
#'   step_measure_input_long(transmittance, location = vars(channel)) |>
#'   step_measure_peaks_detect(min_height = 0.5, min_distance = 5) |>
#'   prep()
#'
#' result <- bake(rec, new_data = NULL)
#' # Result now has .peaks column alongside .measures
#'
#' # Use a different algorithm
#' rec2 <- recipe(water + fat + protein ~ ., data = meats_long) |>
#'   update_role(id, new_role = "id") |>
#'   step_measure_input_long(transmittance, location = vars(channel)) |>
#'   step_measure_peaks_detect(algorithm = "derivative", min_height = 0.5) |>
#'   prep()
step_measure_peaks_detect <- function(
  recipe,
  algorithm = "prominence",
  min_height = 0,

  min_distance = 0,
  min_prominence = 0,
  snr_threshold = FALSE,
  algorithm_params = list(),
  measures = NULL,
  role = NA,
  trained = FALSE,
  skip = FALSE,
  id = recipes::rand_id("measure_peaks_detect")
) {
  # Validate algorithm
  if (!is.character(algorithm) || length(algorithm) != 1) {
    cli::cli_abort("{.arg algorithm} must be a single character string.")
  }
  if (!has_peak_algorithm(algorithm)) {
    available <- peak_algorithms()$name
    cli::cli_abort(
      c(
        "Unknown peak detection algorithm {.val {algorithm}}.",
        "i" = "Available algorithms: {.val {available}}"
      )
    )
  }

  .validate_peak_detection_parameters(
    min_height,
    min_distance,
    min_prominence,
    snr_threshold
  )

  if (!is.list(algorithm_params)) {
    cli::cli_abort("{.arg algorithm_params} must be a list.")
  }

  step <- step_measure_peaks_detect_new(
    algorithm = algorithm,
    min_height = min_height,
    min_distance = min_distance,
    min_prominence = min_prominence,
    snr_threshold = snr_threshold,
    algorithm_params = algorithm_params,
    measures = measures,
    role = role,
    trained = trained,
    skip = skip,
    id = id
  )
  .validate_peak_tuning(step)
  recipes::add_step(recipe, step)
}

step_measure_peaks_detect_new <- function(
  algorithm,
  min_height,
  min_distance,
  min_prominence,
  snr_threshold,
  algorithm_params,
  measures,
  role,
  trained,
  skip,
  id
) {
  recipes::step(
    subclass = "measure_peaks_detect",
    algorithm = algorithm,
    min_height = min_height,
    min_distance = min_distance,
    min_prominence = min_prominence,
    snr_threshold = snr_threshold,
    algorithm_params = algorithm_params,
    measures = measures,
    role = role,
    trained = trained,
    skip = skip,
    id = id
  )
}

#' @export
prep.step_measure_peaks_detect <- function(x, training, info = NULL, ...) {
  .validate_peak_tuning(x, preparing = TRUE)
  .validate_peak_detection_parameters(
    x$min_height,
    x$min_distance,
    x$min_prominence,
    x$snr_threshold
  )

  check_for_measure(training)

  if (is.null(x$measures)) {
    measure_cols <- find_measure_cols(training)
  } else {
    measure_cols <- x$measures
  }

  step_measure_peaks_detect_new(
    algorithm = x$algorithm,
    min_height = x$min_height,
    min_distance = x$min_distance,
    min_prominence = x$min_prominence,
    snr_threshold = x$snr_threshold,
    algorithm_params = x$algorithm_params,
    measures = measure_cols,
    role = x$role,
    trained = TRUE,
    skip = x$skip,
    id = x$id
  )
}

#' @export
bake.step_measure_peaks_detect <- function(object, new_data, ...) {
  algorithm <- object$algorithm
  min_height <- object$min_height
  min_distance <- object$min_distance
  min_prominence <- object$min_prominence
  snr_threshold <- object$snr_threshold
  algorithm_params <- object$algorithm_params %||% list()

  # Process each measure column
  for (col in object$measures) {
    peaks_col_name <- sub("^\\.?measures?", ".peaks", col)
    if (peaks_col_name == col) {
      peaks_col_name <- ".peaks"
    }

    peaks_list <- purrr::map(new_data[[col]], function(m) {
      loc <- m$location
      val <- m$value

      # Calculate height threshold
      height_thresh <- min_height
      if (isTRUE(snr_threshold) && min_height > 0) {
        noise <- stats::mad(val, constant = 1)
        if (is.finite(noise) && noise > 0) {
          height_thresh <- min_height * noise
        }
      }
      if (is.numeric(snr_threshold) && snr_threshold > 0) {
        noise <- stats::mad(val, constant = 1)
        if (is.finite(noise) && noise > 0) {
          height_thresh <- max(height_thresh, snr_threshold * noise)
        }
      }

      # Get algorithm's default params to know what it accepts
      algo_info <- get_peak_algorithm(algorithm)
      algo_param_names <- names(algo_info$default_params)

      # Validate algorithm_params keys
      if (length(algorithm_params) > 0) {
        invalid_params <- setdiff(names(algorithm_params), algo_param_names)
        if (length(invalid_params) > 0) {
          cli::cli_abort(
            c(
              "Invalid algorithm parameters: {.val {invalid_params}}",
              "i" = "Algorithm {.val {algorithm}} accepts: {.val {algo_param_names}}"
            )
          )
        }
      }

      # Build params for algorithm - only include supported params
      all_params <- list(
        min_height = height_thresh,
        min_distance = min_distance,
        min_prominence = min_prominence
      )
      # Filter to only params the algorithm supports
      params <- all_params[names(all_params) %in% algo_param_names]
      # Add validated algorithm-specific params
      params <- utils::modifyList(params, algorithm_params)

      # Use registry-based algorithm dispatch
      do.call(
        .run_peak_algorithm,
        c(list(name = algorithm, location = loc, value = val), params)
      )
    })

    new_data[[peaks_col_name]] <- new_peaks_list(peaks_list)
  }

  tibble::as_tibble(new_data)
}

#' @export
print.step_measure_peaks_detect <- function(
  x,
  width = max(20, options()$width - 30),
  ...
) {
  title <- paste0("Peak detection (", x$algorithm, ")")
  print_measure_step(title, x, width)
}

#' @rdname tidy.recipe
#' @export
#' @keywords internal
tidy.step_measure_peaks_detect <- function(x, ...) {
  tibble::tibble(
    terms = if (is_trained(x)) x$measures else "<all measure columns>",
    algorithm = x$algorithm,
    min_height = .tidy_step_parameter(x$min_height),
    min_distance = .tidy_step_parameter(x$min_distance),
    min_prominence = .tidy_step_parameter(x$min_prominence),
    snr_threshold = .tidy_step_parameter(x$snr_threshold),
    id = x$id
  )
}

# ==============================================================================
# step_measure_peaks_integrate
# ==============================================================================

#' Integrate Peak Areas
#'
#' `step_measure_peaks_integrate()` creates a *specification* of a recipe step
#' that calculates the area under each detected peak.
#'
#' @param recipe A recipe object.
#' @param method Integration method. One of `"trapezoid"` (default) or
#'   `"simpson"`.
#' @param baseline Baseline handling. One of `"local"` (linear interpolation
#'   between peak bases), `"none"` (integrate to zero), or `"global"` (use
#'   minimum value as baseline).
#' @param skim Rider-peak skimming mode for minor peaks eluting on the tail of a
#'   larger parent peak: `"none"` (default), `"tangent"` (straight tangent chord
#'   from valley to rider right base), or `"exponential"` (exponential decay
#'   matched to the parent peak's trailing tail). Skimmed tail area is credited
#'   to the parent peak so total chromatographic area is conserved.
#' @param skim_ratio Minimum parent-to-rider height ratio (greater than 1)
#'   required to trigger skimming when `skim != "none"`. Default is `10`.
#' @param measures Optional character vector of measure column names.
#' @param role Not used.
#' @param trained Logical indicating if the step has been trained.
#' @param skip Logical. Should the step be skipped when baking?
#' @param id Unique step identifier.
#'
#' @return An updated recipe with the new step added.
#'
#' @details
#' This step calculates the area under each peak detected by
#' `step_measure_peaks_detect()`. The areas are stored in the `area` column
#' of the `.peaks` tibble.
#'
#' **Integration methods:**
#'
#' - `"trapezoid"`: Trapezoidal rule integration. Fast and accurate for
#'   well-resolved peaks.
#'
#' - `"simpson"`: Simpson's rule integration. More accurate for smooth curves
#'   but requires odd number of points.
#'
#' **Baseline handling:**
#'
#' - `"local"`: Subtracts a linear baseline connecting the left and right
#'   peak bases before integration.
#'
#' - `"none"`: Integrates directly to y=0.
#'
#' - `"global"`: Subtracts the minimum value in the peak region.
#'
#' By default for prominence-based detection, `left_base` and `right_base` are clipped to
#' the lowest sampled value between adjacent retained peaks. Ties use the
#' first sample in acquisition order. Only retained peaks define these bounds:
#' an adjacent peak removed by a detection threshold does not split the
#' interval. Consequently a bound can remain wide or include baseline/noise,
#' and `baseline = "none"` retains any background signal within the interval.
#' When the detector uses `boundary_baseline` and `boundary_tolerance`,
#' integration uses the sampled return bounds from [step_measure_peaks_detect()].
#' The supplied reference sets the window only. With `baseline = "local"`,
#' the integrator draws its baseline through the observed window endpoints.
#' Deconvolution uses current `left_base` and `right_base` as finite limits, so
#' fitted areas omit model tails outside them.
#'
#' Peaks with fitted model metadata from
#' [step_measure_peaks_deconvolve()] are integrated from their individual fitted
#' component over the finite bounds stored in \code{left_base} and \code{right_base}.
#' The method and baseline settings apply only to observed-signal integration.
#' The \code{area_basis} column records whether each area came from the fitted
#' component or the observed signal.
#'
#' @family peak-operations
#' @export
#'
#' @examples
#' library(recipes)
#'
#' rec <- recipe(water + fat + protein ~ ., data = meats_long) |>
#'   update_role(id, new_role = "id") |>
#'   step_measure_input_long(transmittance, location = vars(channel)) |>
#'   step_measure_peaks_detect(min_height = 0.5) |>
#'   step_measure_peaks_integrate() |>
#'   prep()
#'
#' result <- bake(rec, new_data = NULL)
step_measure_peaks_integrate <- function(
  recipe,
  method = c("trapezoid", "simpson"),
  baseline = c("local", "none", "global"),
  skim = c("none", "tangent", "exponential"),
  skim_ratio = 10,
  measures = NULL,
  role = NA,
  trained = FALSE,
  skip = FALSE,
  id = recipes::rand_id("measure_peaks_integrate")
) {
  method <- rlang::arg_match(method)
  baseline <- rlang::arg_match(baseline)
  skim <- rlang::arg_match(skim)
  if (
    !is.numeric(skim_ratio) ||
      length(skim_ratio) != 1L ||
      !is.finite(skim_ratio) ||
      skim_ratio <= 1
  ) {
    cli::cli_abort(
      "{.arg skim_ratio} must be a single finite number greater than 1."
    )
  }

  recipes::add_step(
    recipe,
    step_measure_peaks_integrate_new(
      method = method,
      baseline = baseline,
      skim = skim,
      skim_ratio = skim_ratio,
      measures = measures,
      role = role,
      trained = trained,
      skip = skip,
      id = id
    )
  )
}

step_measure_peaks_integrate_new <- function(
  method,
  baseline,
  skim = "none",
  skim_ratio = 10,
  measures,
  role,
  trained,
  skip,
  id
) {
  recipes::step(
    subclass = "measure_peaks_integrate",
    method = method,
    baseline = baseline,
    skim = skim,
    skim_ratio = skim_ratio,
    measures = measures,
    role = role,
    trained = trained,
    skip = skip,
    id = id
  )
}

#' @export
prep.step_measure_peaks_integrate <- function(x, training, info = NULL, ...) {
  # Check for peaks column
  peaks_cols <- find_peaks_cols(training)
  if (length(peaks_cols) == 0) {
    cli::cli_abort(
      c(
        "No peaks column found.",
        "i" = "Use {.fn step_measure_peaks_detect} before integration."
      )
    )
  }

  if (is.null(x$measures)) {
    measure_cols <- find_measure_cols(training)
  } else {
    measure_cols <- x$measures
  }

  step_measure_peaks_integrate_new(
    method = x$method,
    baseline = x$baseline,
    skim = x$skim %||% "none",
    skim_ratio = x$skim_ratio %||% 10,
    measures = measure_cols,
    role = x$role,
    trained = TRUE,
    skip = x$skip,
    id = x$id
  )
}

#' Integrate a single peak
#' @noRd
.integrate_peak <- function(
  location,
  value,
  left_base,
  right_base,
  method = "trapezoid",
  baseline_type = "local"
) {
  # Find indices within peak range
  bounds <- sort(c(left_base, right_base))
  idx <- which(location >= bounds[1] & location <= bounds[2])
  if (length(idx) < 2) {
    return(NA_real_)
  }

  x <- location[idx]
  y <- value[idx]
  axis_order <- order(x)
  x <- x[axis_order]
  y <- y[axis_order]

  # Handle baseline
  if (baseline_type == "local") {
    # Linear baseline from left to right base
    y_left <- value[which.min(abs(location - left_base))]
    y_right <- value[which.min(abs(location - right_base))]
    baseline_y <- y_left +
      (y_right - y_left) * (x - left_base) / (right_base - left_base)
    y <- y - baseline_y
  } else if (baseline_type == "global") {
    y <- y - min(y)
  }
  # "none" - integrate as-is

  # Ensure non-negative
  y <- pmax(y, 0)

  if (method == "trapezoid") {
    # Trapezoidal rule
    area <- sum(diff(x) * (y[-1] + y[-length(y)]) / 2)
  } else {
    # Simpson's rule assumes equal spacing; use trapezoids on irregular axes.
    n <- length(x)
    spacing <- diff(x)
    spacing_tolerance <- max(
      sqrt(.Machine$double.eps) * max(abs(spacing)),
      .Machine$double.eps * max(abs(x)) * 8,
      .Machine$double.xmin
    )
    equal_spacing <- all(abs(spacing - spacing[1]) <= spacing_tolerance)
    if (n < 3 || !equal_spacing) {
      area <- sum(diff(x) * (y[-1] + y[-length(y)]) / 2)
    } else if ((n - 1) %% 2 == 0) {
      # Even number of intervals - standard Simpson's
      h <- (x[n] - x[1]) / (n - 1)
      area <- h /
        3 *
        (y[1] +
          4 * sum(y[seq(2, n - 1, 2)]) +
          2 * sum(y[seq(3, n - 2, 2)]) +
          y[n])
    } else {
      # Odd number of intervals - use Simpson's 3/8 for last segment
      h <- (x[n - 1] - x[1]) / (n - 2)
      area <- h /
        3 *
        (y[1] +
          4 * sum(y[seq(2, n - 2, 2)]) +
          2 * sum(y[seq(3, n - 3, 2)]) +
          y[n - 1])
      # Add last segment with trapezoidal
      area <- area + (x[n] - x[n - 1]) * (y[n] + y[n - 1]) / 2
    }
  }

  area
}

#' @noRd
.peak_fit_metadata <- function(peaks, i) {
  has_model <- "fit_model" %in% names(peaks)
  has_params <- "fit_params" %in% names(peaks)
  if (!has_model && !has_params) {
    return(NULL)
  }
  if (!has_model || !has_params) {
    cli::cli_abort(
      "Fitted component metadata is incomplete for peak {peaks$peak_id[i]}."
    )
  }

  model <- peaks$fit_model[[i]]
  params <- peaks$fit_params[[i]]
  if (is.null(model) && is.null(params)) {
    return(NULL)
  }
  if (!is_peak_model(model) || !is.list(params)) {
    cli::cli_abort(
      "Fitted component metadata is invalid for peak {peaks$peak_id[i]}."
    )
  }

  list(model = model, params = params)
}

.integrate_fitted_peak <- function(peaks, i) {
  component <- .peak_fit_metadata(peaks, i)
  if (is.null(component)) {
    return(NULL)
  }

  bounds <- sort(c(peaks$left_base[i], peaks$right_base[i]))
  tryCatch(
    peak_model_area(component$model, component$params, x_range = bounds),
    error = function(error) {
      cli::cli_abort(
        c(
          "Unable to integrate fitted component for peak {peaks$peak_id[i]}.",
          "i" = "Model {.val {component$model$name}}: {conditionMessage(error)}"
        ),
        call = NULL
      )
    }
  )
}

#' @export
bake.step_measure_peaks_integrate <- function(object, new_data, ...) {
  method <- object$method
  baseline <- object$baseline
  skim <- object$skim %||% "none"
  skim_ratio <- object$skim_ratio %||% 10

  peaks_cols <- find_peaks_cols(new_data)
  measure_cols <- object$measures

  for (i in seq_along(peaks_cols)) {
    peaks_col <- peaks_cols[i]
    measure_col <- measure_cols[min(i, length(measure_cols))]

    new_peaks <- purrr::map2(
      new_data[[peaks_col]],
      new_data[[measure_col]],
      function(peaks, measures) {
        if (nrow(peaks) == 0) {
          return(peaks)
        }

        areas <- numeric(nrow(peaks))
        area_basis <- character(nrow(peaks))
        for (j in seq_len(nrow(peaks))) {
          fitted_area <- .integrate_fitted_peak(peaks, j)
          if (is.null(fitted_area)) {
            areas[j] <- .integrate_peak(
              measures$location,
              measures$value,
              peaks$left_base[j],
              peaks$right_base[j],
              method,
              baseline
            )
            area_basis[j] <- "observed_signal"
          } else {
            areas[j] <- fitted_area
            area_basis[j] <- "fitted_component"
          }
        }
        if (!identical(skim, "none") && nrow(peaks) >= 2L) {
          skimmed <- .apply_rider_skimming(
            location = measures$location,
            value = measures$value,
            peaks = peaks,
            areas = areas,
            area_basis = area_basis,
            skim = skim,
            skim_ratio = skim_ratio,
            baseline_type = baseline
          )
          areas <- skimmed$areas
          area_basis <- skimmed$area_basis
        }
        peaks$area <- areas
        peaks$area_basis <- area_basis
        peaks
      }
    )

    new_data[[peaks_col]] <- new_peaks_list(new_peaks)
  }

  tibble::as_tibble(new_data)
}

#' @export
print.step_measure_peaks_integrate <- function(
  x,
  width = max(20, options()$width - 30),
  ...
) {
  title <- paste0(
    "Peak integration (",
    x$method,
    ", ",
    x$baseline,
    " baseline)"
  )
  print_measure_step(title, x, width)
}

#' @rdname tidy.recipe
#' @export
#' @keywords internal
tidy.step_measure_peaks_integrate <- function(x, ...) {
  tibble::tibble(
    method = x$method,
    baseline = x$baseline,
    id = x$id
  )
}

# ==============================================================================
# step_measure_peaks_properties
# ==============================================================================

#' Calculate Peak Properties
#'
#' `step_measure_peaks_properties()` creates a *specification* of a recipe step
#' that calculates derived peak metrics and compendial USP <621> / EP 2.2.46
#' chromatographic system suitability descriptors from the measured signal and
#' stores them in the `.peaks` tibble.
#'
#' @param recipe A recipe object.
#' @param properties Character vector of peak properties to calculate. Default
#'   is `c("prominence", "fwhm")`. Use `"sst"` to calculate the complete
#'   USP <621> / EP 2.2.46 system suitability suite, or choose any subset of
#'   `"prominence"`, `"fwhm"`, `"width_05"`, `"width_10"`, `"width_base"`,
#'   `"tailing_factor"`, `"asymmetry"`, `"plates"`, `"plates_tangent"`,
#'   `"plates_foley_dorsey"`, `"resolution"`, `"peak_valley_ratio"`,
#'   `"retention_factor"`, `"selectivity"`, `"snr"`, `"snr_mad"`, and
#'   `"saturated"`.
#' @param measures Optional character vector of measure column names.
#' @param dead_time Optional positive column dead time (\eqn{t_0}) in axis
#'   units, used for `retention_factor` (\eqn{k'}) and `selectivity`
#'   (\eqn{\alpha}).
#' @param noise_window Optional length-2 numeric vector `c(min, max)` defining
#'   a peak-free baseline window for USP/EP `snr` (\eqn{2H/h}).
#' @param saturation_tolerance Non-negative relative tolerance for flat-top
#'   saturation detection. Default is `1e-6`.
#' @param role Not used.
#' @param trained Logical indicating if the step has been trained.
#' @param skip Logical. Should the step be skipped when baking?
#' @param id Unique step identifier.
#'
#' @return An updated recipe with the new step added.
#'
#' @details
#' This step calculates peak shape and compendial chromatographic system
#' suitability metrics for each detected or deconvolved peak. See
#' [measure_peak_sst()] for full formula definitions aligned with USP <621>,
#' EP 2.2.46, and Foley-Dorsey (1983).
#'
#' The calculated properties are added as new columns in the `.peaks` tibble and
#' can be exported later with [step_measure_peaks_to_table()].
#'
#' For fitted peaks, prominence uses the original detected minima, while peak
#' widths, tailing, asymmetry, and plates are calculated from the stored
#' component model without a baseline correction.
#'
#' @family peak-operations
#' @seealso [measure_peak_sst()], [measure_system_suitability()]
#' @export
#'
#' @examples
#' library(recipes)
#'
#' rec <- recipe(water + fat + protein ~ ., data = meats_long) |>
#'   update_role(id, new_role = "id") |>
#'   step_measure_input_long(transmittance, location = vars(channel)) |>
#'   step_measure_peaks_detect(min_height = 0.5) |>
#'   step_measure_peaks_properties(c("prominence", "fwhm")) |>
#'   prep()
#'
#' result <- bake(rec, new_data = NULL)
#' result$.peaks[[1]]
step_measure_peaks_properties <- function(
  recipe,
  properties = c("prominence", "fwhm"),
  measures = NULL,
  dead_time = NULL,
  noise_window = NULL,
  saturation_tolerance = 1e-6,
  role = NA,
  trained = FALSE,
  skip = FALSE,
  id = recipes::rand_id("measure_peaks_properties")
) {
  properties <- .expand_peak_properties(properties)
  .validate_sst_args(dead_time, noise_window, saturation_tolerance)

  recipes::add_step(
    recipe,
    step_measure_peaks_properties_new(
      properties = properties,
      measures = measures,
      dead_time = dead_time,
      noise_window = noise_window,
      saturation_tolerance = saturation_tolerance,
      role = role,
      trained = trained,
      skip = skip,
      id = id
    )
  )
}

step_measure_peaks_properties_new <- function(
  properties,
  measures,
  dead_time = NULL,
  noise_window = NULL,
  saturation_tolerance = 1e-6,
  role,
  trained,
  skip,
  id
) {
  recipes::step(
    subclass = "measure_peaks_properties",
    properties = properties,
    measures = measures,
    dead_time = dead_time,
    noise_window = noise_window,
    saturation_tolerance = saturation_tolerance,
    role = role,
    trained = trained,
    skip = skip,
    id = id
  )
}

#' @export
prep.step_measure_peaks_properties <- function(x, training, info = NULL, ...) {
  peaks_cols <- find_peaks_cols(training)
  if (length(peaks_cols) == 0) {
    cli::cli_abort(
      c(
        "No peaks column found.",
        "i" = "Use {.fn step_measure_peaks_detect} before calculating peak properties."
      )
    )
  }

  if (is.null(x$measures)) {
    measure_cols <- find_measure_cols(training)
  } else {
    measure_cols <- x$measures
  }

  step_measure_peaks_properties_new(
    properties = x$properties,
    measures = measure_cols,
    dead_time = x$dead_time,
    noise_window = x$noise_window,
    saturation_tolerance = x$saturation_tolerance %||% 1e-6,
    role = x$role,
    trained = TRUE,
    skip = x$skip,
    id = x$id
  )
}

#' @noRd
.peak_signal_at <- function(location, value, xout) {
  valid <- is.finite(location) & is.finite(value)
  location <- location[valid]
  value <- value[valid]
  if (length(location) < 2L) {
    return(rep(NA_real_, length(xout)))
  }

  axis_order <- order(location)
  stats::approx(
    location[axis_order],
    value[axis_order],
    xout = xout,
    ties = "ordered",
    rule = 2
  )$y
}

#' @noRd
.interpolate_crossing <- function(x1, y1, x2, y2, target) {
  if (!all(is.finite(c(x1, y1, x2, y2, target)))) {
    return(NA_real_)
  }

  if (y1 == y2) {
    return((x1 + x2) / 2)
  }

  x1 + (target - y1) * (x2 - x1) / (y2 - y1)
}

#' @noRd
.find_crossing <- function(x, y, target, side = c("left", "right")) {
  side <- rlang::arg_match(side)

  if (length(x) < 2) {
    return(NA_real_)
  }

  crossings <- which((y[-length(y)] - target) * (y[-1] - target) <= 0)
  if (length(crossings) == 0) {
    return(NA_real_)
  }

  idx <- if (side == "left") {
    crossings[length(crossings)]
  } else {
    crossings[1]
  }

  .interpolate_crossing(
    x[idx],
    y[idx],
    x[idx + 1],
    y[idx + 1],
    target
  )
}

#' @noRd
.calculate_peak_prominence <- function(
  location,
  value,
  peak_location,
  left_base,
  right_base
) {
  if (!all(is.finite(c(peak_location, left_base, right_base)))) {
    return(NA_real_)
  }

  y_vals <- .peak_signal_at(
    location,
    value,
    c(peak_location, left_base, right_base)
  )

  y_vals[1] - max(y_vals[2:3])
}

#' @noRd
.add_peak_properties <- function(
  peaks,
  measures,
  properties,
  dead_time = NULL,
  noise_window = NULL,
  saturation_tolerance = 1e-6
) {
  if (nrow(peaks) == 0) {
    for (property in properties) {
      peaks[[property]] <- if (identical(property, "saturated")) {
        logical()
      } else {
        numeric()
      }
    }
    return(peaks)
  }

  n_peaks <- nrow(peaks)
  loc <- measures$location
  val <- measures$value

  if ("prominence" %in% properties) {
    left_bases <- if ("prominence_left_base" %in% names(peaks)) {
      peaks$prominence_left_base
    } else if ("detected_left_base" %in% names(peaks)) {
      peaks$detected_left_base
    } else {
      peaks$left_base
    }
    right_bases <- if ("prominence_right_base" %in% names(peaks)) {
      peaks$prominence_right_base
    } else if ("detected_right_base" %in% names(peaks)) {
      peaks$detected_right_base
    } else {
      peaks$right_base
    }

    peaks$prominence <- vapply(
      seq_len(n_peaks),
      function(i) {
        .calculate_peak_prominence(
          loc,
          val,
          peaks$location[i],
          left_bases[i],
          right_bases[i]
        )
      },
      numeric(1)
    )
  }

  need_profile <- any(
    properties %in%
      c(
        "fwhm",
        "width_05",
        "width_10",
        "width_base",
        "tailing_factor",
        "asymmetry",
        "plates",
        "plates_tangent",
        "plates_foley_dorsey",
        "resolution",
        "peak_valley_ratio",
        "snr",
        "snr_mad"
      )
  )

  components <- if (need_profile) {
    lapply(seq_len(n_peaks), function(i) .peak_fit_metadata(peaks, i))
  } else {
    NULL
  }

  profiles <- if (need_profile) {
    lapply(seq_len(n_peaks), function(i) {
      .peak_local_profile(
        loc,
        val,
        peaks$location[i],
        peaks$left_base[i],
        peaks$right_base[i]
      )
    })
  } else {
    NULL
  }

  calc_hw <- function(fraction) {
    mat <- t(vapply(
      seq_len(n_peaks),
      function(i) {
        comp <- components[[i]]
        if (is.null(comp)) {
          .peak_half_widths_observed(profiles[[i]], fraction)
        } else {
          .peak_half_widths_fitted(
            comp$model,
            comp$params,
            peaks$location[i],
            loc,
            fraction
          )
        }
      },
      numeric(3)
    ))
    colnames(mat) <- c("left", "right", "width")
    rownames(mat) <- NULL
    mat
  }

  need_50 <- any(properties %in% c("fwhm", "plates", "resolution", "snr"))
  need_10 <- any(
    properties %in% c("width_10", "asymmetry", "plates_foley_dorsey")
  )
  need_05 <- any(properties %in% c("width_05", "tailing_factor"))
  need_base <- any(properties %in% c("width_base", "plates_tangent"))

  hw50 <- if (need_50) calc_hw(0.5) else NULL
  hw10 <- if (need_10) calc_hw(0.1) else NULL
  hw05 <- if (need_05) calc_hw(0.05) else NULL

  fwhm_vals <- if (need_50) unname(hw50[, "width"]) else NULL

  if ("fwhm" %in% properties) {
    peaks$fwhm <- fwhm_vals
  }

  if ("width_05" %in% properties) {
    peaks$width_05 <- unname(hw05[, "width"])
  }

  if ("width_10" %in% properties) {
    peaks$width_10 <- unname(hw10[, "width"])
  }

  wb_vals <- if (need_base) {
    vapply(
      seq_len(n_peaks),
      function(i) {
        .peak_tangent_width(
          profiles[[i]],
          component = components[[i]],
          apex_location = peaks$location[i],
          location = loc
        )
      },
      numeric(1)
    )
  } else {
    NULL
  }

  if ("width_base" %in% properties) {
    peaks$width_base <- unname(wb_vals)
  }

  if ("tailing_factor" %in% properties) {
    # Harmonized USP <621> / EP 2.2.46 symmetry/tailing factor: Tf = W_0.05 / (2 * f)
    f05 <- unname(hw05[, "left"])
    w05 <- unname(hw05[, "width"])
    peaks$tailing_factor <- ifelse(
      is.finite(w05) & is.finite(f05) & f05 > 0,
      w05 / (2 * f05),
      NA_real_
    )
  }

  asym_vals <- if (need_10) {
    a10 <- unname(hw10[, "left"])
    b10 <- unname(hw10[, "right"])
    ifelse(is.finite(a10) & is.finite(b10) & a10 > 0, b10 / a10, NA_real_)
  } else {
    NULL
  }

  if ("asymmetry" %in% properties) {
    peaks$asymmetry <- asym_vals
  }

  tr <- peaks$location

  if ("plates" %in% properties) {
    # Harmonized USP <621> / EP 2.2.46: N = 5.54 * (tR / W_0.5)^2
    peaks$plates <- ifelse(
      is.finite(tr) & tr > 0 & is.finite(fwhm_vals) & fwhm_vals > 0,
      5.54 * (tr / fwhm_vals)^2,
      NA_real_
    )
  }

  if ("plates_tangent" %in% properties) {
    peaks$plates_tangent <- ifelse(
      is.finite(tr) & tr > 0 & is.finite(wb_vals) & wb_vals > 0,
      16 * (tr / wb_vals)^2,
      NA_real_
    )
  }

  if ("plates_foley_dorsey" %in% properties) {
    w10 <- unname(hw10[, "width"])
    peaks$plates_foley_dorsey <- ifelse(
      is.finite(tr) &
        tr > 0 &
        is.finite(w10) &
        w10 > 0 &
        is.finite(asym_vals) &
        asym_vals > 0,
      41.7 * (tr / w10)^2 / (asym_vals + 1.25),
      NA_real_
    )
  }

  ord <- order(tr)

  if ("resolution" %in% properties) {
    # Harmonized USP <621> / EP 2.2.46 half-height resolution relative to previous peak
    res <- rep(NA_real_, n_peaks)
    if (n_peaks >= 2L) {
      for (k in seq.int(2L, n_peaks)) {
        i_prev <- ord[k - 1L]
        i_curr <- ord[k]
        w_sum <- fwhm_vals[i_prev] + fwhm_vals[i_curr]
        dt <- tr[i_curr] - tr[i_prev]
        if (is.finite(dt) && is.finite(w_sum) && w_sum > 0) {
          res[i_curr] <- 1.18 * dt / w_sum
        }
      }
    }
    peaks$resolution <- res
  }

  if ("peak_valley_ratio" %in% properties) {
    pv <- rep(NA_real_, n_peaks)
    if (n_peaks >= 2L) {
      valid_xy <- is.finite(loc) & is.finite(val)
      sx <- loc[valid_xy]
      sy <- val[valid_xy]
      sord <- order(sx)
      sx <- sx[sord]
      sy <- sy[sord]

      for (k in seq.int(2L, n_peaks)) {
        i_prev <- ord[k - 1L]
        i_curr <- ord[k]
        t1 <- tr[i_prev]
        t2 <- tr[i_curr]
        p1 <- profiles[[i_prev]]
        p2 <- profiles[[i_curr]]
        if (!is.finite(t1) || !is.finite(t2) || is.null(p1) || is.null(p2)) {
          next
        }
        between <- which(sx >= t1 & sx <= t2)
        if (length(between) < 2L) {
          next
        }
        # Baseline connecting outer bounds of the adjacent pair
        lo_pair <- min(peaks$left_base[i_prev], peaks$right_base[i_prev])
        hi_pair <- max(peaks$left_base[i_curr], peaks$right_base[i_curr])
        if (!all(is.finite(c(lo_pair, hi_pair))) || hi_pair <= lo_pair) {
          next
        }
        by_ends <- .peak_signal_at(sx, sy, c(lo_pair, hi_pair))
        base_fn <- function(x_eval) {
          by_ends[1] +
            (by_ends[2] - by_ends[1]) * (x_eval - lo_pair) / (hi_pair - lo_pair)
        }
        hv_vals <- sy[between] - base_fn(sx[between])
        hv <- min(hv_vals)
        hp1 <- .peak_signal_at(sx, sy, t1) - base_fn(t1)
        hp2 <- .peak_signal_at(sx, sy, t2) - base_fn(t2)
        hp <- min(hp1, hp2)
        if (!is.finite(hp) || hp <= 0) {
          next
        }
        pv[i_curr] <- if (!is.finite(hv)) {
          NA_real_
        } else if (hv <= 0) {
          Inf
        } else {
          hp / hv
        }
      }
    }
    peaks$peak_valley_ratio <- pv
  }

  k_prime <- if (any(properties %in% c("retention_factor", "selectivity"))) {
    if (is.null(dead_time)) {
      rep(NA_real_, n_peaks)
    } else {
      ifelse(is.finite(tr), (tr - dead_time) / dead_time, NA_real_)
    }
  } else {
    NULL
  }

  if ("retention_factor" %in% properties) {
    peaks$retention_factor <- k_prime
  }

  if ("selectivity" %in% properties) {
    alpha <- rep(NA_real_, n_peaks)
    if (!is.null(dead_time) && n_peaks >= 2L) {
      for (k in seq.int(2L, n_peaks)) {
        i_prev <- ord[k - 1L]
        i_curr <- ord[k]
        k1 <- k_prime[i_prev]
        k2 <- k_prime[i_curr]
        if (is.finite(k1) && is.finite(k2) && k1 > 0 && k2 > 0) {
          alpha[i_curr] <- k2 / k1
        }
      }
    }
    peaks$selectivity <- alpha
  }

  if (any(properties %in% c("snr", "snr_mad"))) {
    peak_heights <- vapply(
      seq_len(n_peaks),
      function(i) {
        if (!is.null(profiles[[i]])) {
          profiles[[i]]$apex_height
        } else if ("height" %in% names(peaks)) {
          peaks$height[i]
        } else {
          NA_real_
        }
      },
      numeric(1)
    )

    if ("snr" %in% properties) {
      h_noise <- .chrom_peak_to_peak_noise(
        loc,
        val,
        peaks,
        noise_window = noise_window,
        fwhm = fwhm_vals
      )
      peaks$snr <- if (is.finite(h_noise) && h_noise > 0) {
        2 * peak_heights / h_noise
      } else {
        rep(NA_real_, n_peaks)
      }
    }

    if ("snr_mad" %in% properties) {
      sigma_mad <- .chrom_mad_noise(val)
      peaks$snr_mad <- if (is.finite(sigma_mad) && sigma_mad > 0) {
        peak_heights / sigma_mad
      } else {
        rep(NA_real_, n_peaks)
      }
    }
  }

  if ("saturated" %in% properties) {
    peaks$saturated <- vapply(
      seq_len(n_peaks),
      function(i) {
        .peak_is_saturated(
          loc,
          val,
          peaks$left_base[i],
          peaks$right_base[i],
          saturation_tolerance = saturation_tolerance
        )
      },
      logical(1)
    )
  }

  peaks
}

#' @export
bake.step_measure_peaks_properties <- function(object, new_data, ...) {
  peaks_cols <- find_peaks_cols(new_data)
  measure_cols <- object$measures

  for (i in seq_along(peaks_cols)) {
    peaks_col <- peaks_cols[i]
    measure_col <- measure_cols[min(i, length(measure_cols))]

    new_peaks <- purrr::map2(
      new_data[[peaks_col]],
      new_data[[measure_col]],
      function(peaks, measures) {
        .add_peak_properties(
          peaks,
          measures,
          object$properties,
          dead_time = object$dead_time,
          noise_window = object$noise_window,
          saturation_tolerance = object$saturation_tolerance %||% 1e-6
        )
      }
    )

    new_data[[peaks_col]] <- new_peaks_list(new_peaks)
  }

  tibble::as_tibble(new_data)
}

#' @export
print.step_measure_peaks_properties <- function(
  x,
  width = max(20, options()$width - 30),
  ...
) {
  title <- paste0(
    "Peak properties (",
    paste(x$properties, collapse = ", "),
    ")"
  )
  print_measure_step(title, x, width)
}

#' @rdname tidy.recipe
#' @export
#' @keywords internal
tidy.step_measure_peaks_properties <- function(x, ...) {
  tibble::tibble(
    terms = if (is_trained(x)) x$measures else "<all measure columns>",
    properties = list(x$properties),
    id = x$id
  )
}

# ==============================================================================
# step_measure_peaks_filter
# ==============================================================================

#' Filter Peaks by Criteria
#'
#' `step_measure_peaks_filter()` creates a *specification* of a recipe step
#' that filters detected peaks based on various criteria.
#'
#' @param recipe A recipe object.
#' @param min_height Minimum peak height. Peaks below this are removed.
#' @param min_area Minimum peak area. Requires prior integration.
#' @param min_area_pct Minimum area as percentage of total. Peaks with area
#'   less than this percentage of total peak area are removed.
#' @param min_prominence Minimum peak prominence. Requires a `prominence`
#'   column, typically added by [step_measure_peaks_properties()].
#' @param max_peaks Maximum number of peaks to keep (keeps largest by area
#'   or height).
#' @param role Not used.
#' @param trained Logical indicating if the step has been trained.
#' @param skip Logical. Should the step be skipped when baking?
#' @param id Unique step identifier.
#'
#' @return An updated recipe with the new step added.
#'
#' @details
#' This step removes peaks that don't meet specified criteria. Multiple
#' criteria can be combined - peaks must pass ALL specified filters.
#'
#' @family peak-operations
#' @export
#'
#' @examples
#' library(recipes)
#'
#' rec <- recipe(water + fat + protein ~ ., data = meats_long) |>
#'   update_role(id, new_role = "id") |>
#'   step_measure_input_long(transmittance, location = vars(channel)) |>
#'   step_measure_peaks_detect(min_height = 0.3) |>
#'   step_measure_peaks_integrate() |>
#'   step_measure_peaks_filter(min_area_pct = 1) |>
#'   prep()
#'
#' result <- bake(rec, new_data = NULL)
step_measure_peaks_filter <- function(
  recipe,
  min_height = NULL,
  min_area = NULL,
  min_area_pct = NULL,
  min_prominence = NULL,
  max_peaks = NULL,
  role = NA,
  trained = FALSE,
  skip = FALSE,
  id = recipes::rand_id("measure_peaks_filter")
) {
  if (!is.null(min_prominence)) {
    if (
      !is.numeric(min_prominence) ||
        length(min_prominence) != 1 ||
        !is.finite(min_prominence) ||
        min_prominence < 0
    ) {
      cli::cli_abort("{.arg min_prominence} must be a non-negative number.")
    }
  }

  recipes::add_step(
    recipe,
    step_measure_peaks_filter_new(
      min_height = min_height,
      min_area = min_area,
      min_area_pct = min_area_pct,
      min_prominence = min_prominence,
      max_peaks = max_peaks,
      role = role,
      trained = trained,
      skip = skip,
      id = id
    )
  )
}

step_measure_peaks_filter_new <- function(
  min_height,
  min_area,
  min_area_pct,
  min_prominence,
  max_peaks,
  role,
  trained,
  skip,
  id
) {
  recipes::step(
    subclass = "measure_peaks_filter",
    min_height = min_height,
    min_area = min_area,
    min_area_pct = min_area_pct,
    min_prominence = min_prominence,
    max_peaks = max_peaks,
    role = role,
    trained = trained,
    skip = skip,
    id = id
  )
}

#' @export
prep.step_measure_peaks_filter <- function(x, training, info = NULL, ...) {
  peaks_cols <- find_peaks_cols(training)
  if (length(peaks_cols) == 0) {
    cli::cli_abort(
      c(
        "No peaks column found.",
        "i" = "Use {.fn step_measure_peaks_detect} before filtering."
      )
    )
  }

  step_measure_peaks_filter_new(
    min_height = x$min_height,
    min_area = x$min_area,
    min_area_pct = x$min_area_pct,
    min_prominence = x$min_prominence,
    max_peaks = x$max_peaks,
    role = x$role,
    trained = TRUE,
    skip = x$skip,
    id = x$id
  )
}

#' @export
bake.step_measure_peaks_filter <- function(object, new_data, ...) {
  peaks_cols <- find_peaks_cols(new_data)

  for (col in peaks_cols) {
    new_peaks <- purrr::map(new_data[[col]], function(peaks) {
      if (nrow(peaks) == 0) {
        return(peaks)
      }

      keep <- rep(TRUE, nrow(peaks))

      # Filter by height
      if (!is.null(object$min_height)) {
        keep <- keep & peaks$height >= object$min_height
      }

      # Filter by area
      if (!is.null(object$min_area)) {
        keep <- keep & !is.na(peaks$area) & peaks$area >= object$min_area
      }

      # Filter by area percentage
      if (!is.null(object$min_area_pct)) {
        total_area <- sum(peaks$area, na.rm = TRUE)
        if (total_area > 0) {
          pct <- peaks$area / total_area * 100
          keep <- keep & !is.na(pct) & pct >= object$min_area_pct
        }
      }

      # Filter by prominence
      if (!is.null(object$min_prominence)) {
        if (!"prominence" %in% names(peaks)) {
          cli::cli_abort(
            c(
              "Cannot filter by {.arg min_prominence} without a {.field prominence} column.",
              "i" = "Use {.fn step_measure_peaks_properties} before prominence-based filtering."
            )
          )
        }
        keep <- keep &
          !is.na(peaks$prominence) &
          peaks$prominence >= object$min_prominence
      }

      peaks <- peaks[keep, , drop = FALSE]

      # Limit number of peaks (keep largest)
      if (!is.null(object$max_peaks) && nrow(peaks) > object$max_peaks) {
        # Sort by area if available, otherwise height
        if (!anyNA(peaks$area)) {
          ord <- order(peaks$area, decreasing = TRUE)
        } else {
          ord <- order(peaks$height, decreasing = TRUE)
        }
        peaks <- peaks[ord[seq_len(object$max_peaks)], , drop = FALSE]
        # Re-sort by location
        peaks <- peaks[order(peaks$location), , drop = FALSE]
        peaks$peak_id <- seq_len(nrow(peaks))
      }

      class(peaks) <- c("peaks_tbl", class(tibble::tibble()))
      peaks
    })

    new_data[[col]] <- new_peaks_list(new_peaks)
  }

  tibble::as_tibble(new_data)
}

#' @export
print.step_measure_peaks_filter <- function(
  x,
  width = max(20, options()$width - 30),
  ...
) {
  filters <- character()
  if (!is.null(x$min_height)) {
    filters <- c(filters, paste0("height>=", x$min_height))
  }
  if (!is.null(x$min_area)) {
    filters <- c(filters, paste0("area>=", x$min_area))
  }
  if (!is.null(x$min_area_pct)) {
    filters <- c(filters, paste0("area>=", x$min_area_pct, "%"))
  }
  if (!is.null(x$max_peaks)) {
    filters <- c(filters, paste0("max ", x$max_peaks))
  }

  title <- paste0("Peak filtering (", paste(filters, collapse = ", "), ")")
  print_measure_step(title, x, width)
}

#' @rdname tidy.recipe
#' @export
#' @keywords internal
tidy.step_measure_peaks_filter <- function(x, ...) {
  tibble::tibble(
    min_height = x$min_height %||% NA_real_,
    min_area = x$min_area %||% NA_real_,
    min_area_pct = x$min_area_pct %||% NA_real_,
    min_prominence = x$min_prominence %||% NA_real_,
    max_peaks = x$max_peaks %||% NA_integer_,
    id = x$id
  )
}

# ==============================================================================
# step_measure_peaks_to_table
# ==============================================================================

#' Convert Peaks to Tidy Table
#'
#' `step_measure_peaks_to_table()` creates a *specification* of a recipe step
#' that converts the peaks list-column to a wide format with one column per
#' peak property.
#'
#' @param recipe A recipe object.
#' @param prefix Prefix for generated column names. Default is `"peak_"`.
#' @param properties Which peak properties to include. Default includes
#'   location, height, and area for each peak.
#' @param max_peaks Maximum number of peaks to include in output. If a sample
#'   has more peaks, only the first `max_peaks` are included.
#' @param role Not used.
#' @param trained Logical indicating if the step has been trained.
#' @param skip Logical. Should the step be skipped when baking?
#' @param id Unique step identifier.
#'
#' @return An updated recipe with the new step added.
#'
#' @details
#' This step converts peak data to a wide format suitable for modeling.
#' For each peak, it creates columns like `peak_1_location`, `peak_1_height`,
#' `peak_1_area`, etc.
#'
#' The `.peaks` and `.measures` columns are removed after conversion.
#'
#' @family peak-operations
#' @export
#'
#' @examples
#' library(recipes)
#'
#' rec <- recipe(water + fat + protein ~ ., data = meats_long) |>
#'   update_role(id, new_role = "id") |>
#'   step_measure_input_long(transmittance, location = vars(channel)) |>
#'   step_measure_peaks_detect(min_height = 0.5) |>
#'   step_measure_peaks_integrate() |>
#'   step_measure_peaks_to_table(max_peaks = 5) |>
#'   prep()
#'
#' result <- bake(rec, new_data = NULL)
step_measure_peaks_to_table <- function(
  recipe,
  prefix = "peak_",
  properties = c("location", "height", "area"),
  max_peaks = 10,
  role = NA,
  trained = FALSE,
  skip = FALSE,
  id = recipes::rand_id("measure_peaks_to_table")
) {
  if (!is.character(prefix) || length(prefix) != 1) {
    cli::cli_abort("{.arg prefix} must be a single string.")
  }
  if (!is.numeric(max_peaks) || length(max_peaks) != 1 || max_peaks < 1) {
    cli::cli_abort("{.arg max_peaks} must be a positive integer.")
  }

  recipes::add_step(
    recipe,
    step_measure_peaks_to_table_new(
      prefix = prefix,
      properties = properties,
      max_peaks = as.integer(max_peaks),
      role = role,
      trained = trained,
      skip = skip,
      id = id
    )
  )
}

step_measure_peaks_to_table_new <- function(
  prefix,
  properties,
  max_peaks,
  role,
  trained,
  skip,
  id
) {
  recipes::step(
    subclass = "measure_peaks_to_table",
    prefix = prefix,
    properties = properties,
    max_peaks = max_peaks,
    role = role,
    trained = trained,
    skip = skip,
    id = id
  )
}

#' @export
prep.step_measure_peaks_to_table <- function(x, training, info = NULL, ...) {
  peaks_cols <- find_peaks_cols(training)
  if (length(peaks_cols) == 0) {
    cli::cli_abort(
      c(
        "No peaks column found.",
        "i" = "Use {.fn step_measure_peaks_detect} before converting to table."
      )
    )
  }

  step_measure_peaks_to_table_new(
    prefix = x$prefix,
    properties = x$properties,
    max_peaks = x$max_peaks,
    role = x$role,
    trained = TRUE,
    skip = x$skip,
    id = x$id
  )
}

#' @export
bake.step_measure_peaks_to_table <- function(object, new_data, ...) {
  peaks_cols <- find_peaks_cols(new_data)
  measure_cols <- find_measure_cols(new_data)

  prefix <- object$prefix
  properties <- object$properties
  max_peaks <- object$max_peaks

  # Generate column names
  col_names <- character()
  for (i in seq_len(max_peaks)) {
    for (prop in properties) {
      col_names <- c(col_names, paste0(prefix, i, "_", prop))
    }
  }

  # Create matrix of values
  n_rows <- nrow(new_data)
  n_cols <- length(col_names)
  result_matrix <- matrix(NA_real_, nrow = n_rows, ncol = n_cols)
  colnames(result_matrix) <- col_names

  for (col in peaks_cols) {
    for (row_idx in seq_len(n_rows)) {
      peaks <- new_data[[col]][[row_idx]]
      n_peaks_available <- min(nrow(peaks), max_peaks)

      if (n_peaks_available > 0) {
        for (i in seq_len(n_peaks_available)) {
          for (prop in properties) {
            col_name <- paste0(prefix, i, "_", prop)
            if (prop %in% names(peaks)) {
              result_matrix[row_idx, col_name] <- peaks[[prop]][i]
            }
          }
        }
      }
    }
  }

  # Add new columns
  result_df <- tibble::as_tibble(result_matrix)
  new_data <- dplyr::bind_cols(new_data, result_df)

  # Remove peaks and measures columns
  new_data <- new_data[,
    !(names(new_data) %in% c(peaks_cols, measure_cols)),
    drop = FALSE
  ]

  tibble::as_tibble(new_data)
}

#' @export
print.step_measure_peaks_to_table <- function(
  x,
  width = max(20, options()$width - 30),
  ...
) {
  title <- paste0("Convert peaks to table (max ", x$max_peaks, " peaks)")
  peaks_col <- x$peaks_col %||% ".peaks"
  print_measure_step(
    title,
    x,
    width,
    tr_obj = peaks_col,
    untr_obj = list(rlang::sym(peaks_col))
  )
}

#' @rdname tidy.recipe
#' @export
#' @keywords internal
tidy.step_measure_peaks_to_table <- function(x, ...) {
  tibble::tibble(
    prefix = x$prefix,
    max_peaks = x$max_peaks,
    properties = list(x$properties),
    id = x$id
  )
}

# ==============================================================================
# step_measure_peaks_deconvolve
# ==============================================================================

#' Deconvolve Overlapping Peaks
#'
#' `step_measure_peaks_deconvolve()` creates a *specification* of a recipe step
#' that resolves overlapping peaks using curve fitting. This step requires
#' peaks to have been detected first using [step_measure_peaks_detect()].
#'
#' @param recipe A recipe object.
#' @param model Peak model to use. Either a single character string naming a
#'   registered model (`"gaussian"`, `"emg"`, `"bemg"`, `"fraser_suzuki"`,
#'   `"ghvl"`, `"bigaussian"`, `"lorentzian"`), `"auto"` (selects the best shape by small-
#'   sample corrected AICc across `"gaussian"`, `"emg"`, `"bemg"`,
#'   `"fraser_suzuki"`, and `"bigaussian"`), a character vector of candidate
#'   model names for AICc selection, or a `peak_model` object created directly.
#'   Use [peak_models()] to see all registered models. Default is `"gaussian"`.
#' @param optimizer Optimization method: `"auto"` (default), `"lbfgsb"`,
#'   `"multistart"`, or `"nelder_mead"`. Auto-selection chooses based on problem
#'   complexity and signal-to-noise ratio.
#' @param max_iter Maximum iterations for optimization. Default is 500. Tune
#'   this with [peak_fit_iterations()].
#' @param tol Convergence tolerance. Default is 1e-6.
#' @param n_starts Number of random starts for `optimizer = "multistart"`.
#'   Default is 5.
#' @param constrain_positions Logical. If `TRUE`, enforce that peak centers
#'   maintain their relative ordering. Default is `TRUE`.
#' @param quality_threshold Minimum R-squared to accept fit. Fits below this
#'   threshold trigger a warning. Default is 0.8. Tune this with
#'   [peak_fit_r_squared()].
#' @param cluster Logical. If `TRUE`, partition peaks into independent
#'   overlapping clusters based on their `[left_base, right_base]` intervals
#'   and deconvolve each cluster on its local axis window. Recommended for
#'   multi-peak chromatograms. Default is `FALSE` for backwards compatibility.
#' @param cluster_gap Non-negative gap tolerance (in axis units) used to merge
#'   nearby peaks into the same cluster when `cluster = TRUE`. Default is `0`
#'   (merge touching or overlapping intervals).
#' @param cluster_pad Non-negative padding fraction of each cluster's width
#'   added on both sides of the local fitting window when `cluster = TRUE`.
#'   Default is `0.25`.
#'   [peak_fit_r_squared()].
#' @param store_components Logical. If \code{TRUE}, also store sampled fitted peak
#'   curves for diagnostics. Fitted models and parameters are always retained
#'   for subsequent component integration. Default is \code{FALSE}.
#' @param smart_init Logical. If `TRUE`, use smart initialization based on
#'   peak properties. Default is `TRUE`.
#' @param peaks_col Name of the peaks column. Default is ".peaks".
#' @param measures_col Name of the measures column. Default is ".measures".
#' @param role Not used.
#' @param trained Logical indicating if the step has been trained.
#' @param skip Logical. Should the step be skipped when baking?
#' @param id Unique step identifier.
#'
#' @return An updated recipe with the new step added. The `.peaks` column
#'   will be updated with deconvolved peak parameters, fitted areas, and
#'   quality metrics.
#'
#' @details
#' Peak deconvolution fits mathematical models to overlapping peaks to
#' estimate their individual contributions. The result depends on the selected
#' peak model, starting values and fit constraints.
#'
#' **Peak Models:**
#'
#' Built-in models (use [peak_models()] to see all):
#' - `"gaussian"`: Symmetric Gaussian (3 params: height, center, width)
#' - `"emg"`: Exponentially Modified Gaussian (4 params, handles tailing)
#' - `"bigaussian"`: Bi-Gaussian (4 params, flexible asymmetry)
#' - `"lorentzian"`: Lorentzian/Cauchy peak (3 params, heavier tails)
#'
#' Technique packs may register additional models.
#'
#' **Optimizers:**
#'
#' - `"auto"`: Selects based on problem complexity and SNR
#' - `"lbfgsb"`: L-BFGS-B (fast, local optimization)
#' - `"multistart"`: Multiple L-BFGS-B runs from perturbed starting values
#' - `"nelder_mead"`: Derivative-free Nelder-Mead simplex
#'
#' **Reported Peak Properties:**
#'
#' For EMG fits, `location` and `height` report the apex of the fitted
#' component within the measured axis range. They use the continuous fitted
#' curve, including on irregular axes, and differ from the precursor Gaussian
#' parameters returned by [optimize_deconvolution()].
#'
#' **Quality Assessment:**
#'
#' Each fit is assessed for quality. The `.peaks` tibble gains columns:
#' - `fit_r_squared`: R-squared of the overall fit
#' - `fit_quality`: Quality grade (A/B/C/D/F)
#' - `purity`: How much of signal at peak max comes from this peak
#'
#' `max_iter` and `quality_threshold` are tunable. The R-squared range is
#' bounded by 0 and 1; choose iteration ranges that fit the model and runtime
#' budget for your data.
#' Before finalization, `tidy()` retains unresolved tuning calls in list columns.
#'
#' The columns \code{fit_model} and \code{fit_params} retain each fitted component. The
#' \code{detected_left_base} and \code{detected_right_base} columns retain original detected
#' minima. The \code{area_basis} column identifies fitted-component areas.
#'
#' \code{left_base} and \code{right_base} define a finite integration interval within the
#' measured axis. The interval retains detected minima where possible and
#' expands as needed to contain the reported fitted apex. Fitted areas integrate
#' each component over this interval without adding a physical baseline.
#'
#' @seealso [optimize_deconvolution()], [assess_deconv_quality()],
#'   [peak_models()], [gaussian_peak_model()]
#' @family peak-operations
#' @export
#'
#' @examples
#' library(recipes)
#'
#' # Create synthetic data with overlapping peaks
#' set.seed(42)
#' x <- seq(0, 20, by = 0.1)
#' y <- 1.5 * exp(-0.5 * ((x - 8) / 1)^2) +
#'   0.8 * exp(-0.5 * ((x - 12) / 1.5)^2) +
#'   rnorm(length(x), sd = 0.02)
#' df <- data.frame(id = "sample1", location = x, value = y)
#'
#' \donttest{
#' # Deconvolve overlapping peaks
#' rec <- recipe(~., data = df) |>
#'   update_role(id, new_role = "id") |>
#'   step_measure_input_long(value, location = vars(location)) |>
#'   step_measure_peaks_detect(min_height = 0.5, min_prominence = 0.3) |>
#'   step_measure_peaks_deconvolve(model = "gaussian") |>
#'   prep()
#'
#' result <- bake(rec, new_data = NULL)
#' # Check fitted peaks
#' result$.peaks[[1]]
#' }
step_measure_peaks_deconvolve <- function(
  recipe,
  model = "gaussian",
  optimizer = "auto",
  max_iter = 500L,
  tol = 1e-6,
  n_starts = 5L,
  constrain_positions = TRUE,
  quality_threshold = 0.8,
  store_components = FALSE,
  smart_init = TRUE,
  cluster = FALSE,
  cluster_gap = 0,
  cluster_pad = 0.25,
  peaks_col = ".peaks",
  measures_col = ".measures",
  role = NA,
  trained = FALSE,
  skip = FALSE,
  id = recipes::rand_id("measure_peaks_deconvolve")
) {
  # Validate model - character (single, "auto", or candidate vector) or peak_model
  if (is.character(model)) {
    if (length(model) == 0L || anyNA(model)) {
      cli::cli_abort(
        "{.arg model} must be a non-empty character vector or {.cls peak_model} object."
      )
    }
    if (length(model) == 1L && identical(model, "auto")) {
      # Resolved dynamically against registered models during bake
    } else {
      unknown <- model[!vapply(model, has_peak_model, logical(1))]
      if (length(unknown) > 0L) {
        available <- peak_models()$name
        cli::cli_abort(
          c(
            "Unknown peak model{?s} {.val {unknown}}.",
            "i" = "Available models: {.val {available}} (or {.val auto})"
          )
        )
      }
    }
  } else if (!is_peak_model(model)) {
    cli::cli_abort(
      "{.arg model} must be a character string or {.cls peak_model} object."
    )
  }

  if (!is.logical(cluster) || length(cluster) != 1L || is.na(cluster)) {
    cli::cli_abort("{.arg cluster} must be a single `TRUE` or `FALSE` value.")
  }
  if (
    !is.numeric(cluster_gap) ||
      length(cluster_gap) != 1L ||
      !is.finite(cluster_gap) ||
      cluster_gap < 0
  ) {
    cli::cli_abort(
      "{.arg cluster_gap} must be a single non-negative finite number."
    )
  }
  if (
    !is.numeric(cluster_pad) ||
      length(cluster_pad) != 1L ||
      !is.finite(cluster_pad) ||
      cluster_pad < 0
  ) {
    cli::cli_abort(
      "{.arg cluster_pad} must be a single non-negative finite number."
    )
  }

  # Validate optimizer
  valid_optimizers <- c("auto", "lbfgsb", "multistart", "nelder_mead")
  if (!optimizer %in% valid_optimizers) {
    cli::cli_abort(
      c(
        "Unknown optimizer {.val {optimizer}}.",
        "i" = "Valid options: {.val {valid_optimizers}}"
      )
    )
  }

  .validate_peak_fit_iterations(max_iter)
  .validate_peak_fit_r_squared(quality_threshold)

  recipes::add_step(
    recipe,
    step_measure_peaks_deconvolve_new(
      model = model,
      optimizer = optimizer,
      max_iter = if (.is_peak_tune_parameter(max_iter)) {
        max_iter
      } else {
        as.integer(max_iter)
      },
      tol = tol,
      n_starts = as.integer(n_starts),
      constrain_positions = constrain_positions,
      quality_threshold = quality_threshold,
      store_components = store_components,
      smart_init = smart_init,
      cluster = cluster,
      cluster_gap = cluster_gap,
      cluster_pad = cluster_pad,
      peaks_col = peaks_col,
      measures_col = measures_col,
      role = role,
      trained = trained,
      skip = skip,
      id = id
    )
  )
}

step_measure_peaks_deconvolve_new <- function(
  model,
  optimizer,
  max_iter,
  tol,
  n_starts,
  constrain_positions,
  quality_threshold,
  store_components,
  smart_init,
  cluster = FALSE,
  cluster_gap = 0,
  cluster_pad = 0.25,
  peaks_col,
  measures_col,
  role,
  trained,
  skip,
  id
) {
  recipes::step(
    subclass = "measure_peaks_deconvolve",
    model = model,
    optimizer = optimizer,
    max_iter = max_iter,
    tol = tol,
    n_starts = n_starts,
    constrain_positions = constrain_positions,
    quality_threshold = quality_threshold,
    store_components = store_components,
    smart_init = smart_init,
    cluster = cluster,
    cluster_gap = cluster_gap,
    cluster_pad = cluster_pad,
    peaks_col = peaks_col,
    measures_col = measures_col,
    role = role,
    trained = trained,
    skip = skip,
    id = id
  )
}

#' @export
prep.step_measure_peaks_deconvolve <- function(x, training, info = NULL, ...) {
  .validate_peak_fit_iterations(x$max_iter)
  .validate_peak_fit_r_squared(x$quality_threshold)

  # Verify peaks column exists
  if (!x$peaks_col %in% names(training)) {
    cli::cli_abort(
      "Column {.val {x$peaks_col}} not found. Run step_measure_peaks_detect() first."
    )
  }
  if (!x$measures_col %in% names(training)) {
    cli::cli_abort("Column {.val {x$measures_col}} not found.")
  }

  step_measure_peaks_deconvolve_new(
    model = x$model,
    optimizer = x$optimizer,
    max_iter = as.integer(x$max_iter),
    tol = x$tol,
    n_starts = x$n_starts,
    constrain_positions = x$constrain_positions,
    quality_threshold = x$quality_threshold,
    store_components = x$store_components,
    smart_init = x$smart_init,
    cluster = x$cluster %||% FALSE,
    cluster_gap = x$cluster_gap %||% 0,
    cluster_pad = x$cluster_pad %||% 0.25,
    peaks_col = x$peaks_col,
    measures_col = x$measures_col,
    role = x$role,
    trained = TRUE,
    skip = x$skip,
    id = x$id
  )
}

#' @export
bake.step_measure_peaks_deconvolve <- function(object, new_data, ...) {
  model_spec <- object$model
  optimizer <- object$optimizer
  max_iter <- object$max_iter
  tol <- object$tol
  n_starts <- object$n_starts
  constrain_positions <- object$constrain_positions
  quality_threshold <- object$quality_threshold
  store_components <- object$store_components
  smart_init <- object$smart_init
  cluster <- object$cluster %||% FALSE
  cluster_gap <- object$cluster_gap %||% 0
  cluster_pad <- object$cluster_pad %||% 0.25
  peaks_col <- object$peaks_col
  measures_col <- object$measures_col

  # Convert to regular list to allow schema changes during modification
  # (list_of enforces strict type matching on assignment)
  peaks_list <- as.list(new_data[[peaks_col]])

  # Process each row
  for (row_idx in seq_len(nrow(new_data))) {
    peaks <- peaks_list[[row_idx]]
    measures <- new_data[[measures_col]][[row_idx]]

    if (nrow(peaks) > 0) {
      peaks <- .deconvolve_peaks_with_framework(
        x = measures$location,
        y = measures$value,
        peaks_tbl = peaks,
        model_spec = model_spec,
        optimizer = optimizer,
        max_iter = max_iter,
        tol = tol,
        n_starts = n_starts,
        constrain_positions = constrain_positions,
        quality_threshold = quality_threshold,
        store_components = store_components,
        smart_init = smart_init,
        cluster = cluster,
        cluster_gap = cluster_gap,
        cluster_pad = cluster_pad,
        row_idx = row_idx
      )

      peaks_list[[row_idx]] <- peaks
    }
  }

  # Wrap back as peaks_list with updated schema
  new_data[[peaks_col]] <- new_peaks_list(peaks_list)

  tibble::as_tibble(new_data)
}

#' Deconvolve peaks using the new framework
#' @noRd
.deconvolve_peaks_with_framework <- function(
  x,
  y,
  peaks_tbl,
  model_spec,
  optimizer,
  max_iter,
  tol,
  n_starts,
  constrain_positions,
  quality_threshold,
  store_components,
  smart_init,
  cluster = FALSE,
  cluster_gap = 0,
  cluster_pad = 0.25,
  row_idx
) {
  n_peaks <- nrow(peaks_tbl)
  if (n_peaks == 0) {
    return(peaks_tbl)
  }

  candidate_models <- if (is.character(model_spec)) {
    if (length(model_spec) == 1L && identical(model_spec, "auto")) {
      as.list(.auto_deconv_candidates)
    } else {
      as.list(unique(model_spec))
    }
  } else {
    list(model_spec)
  }

  if (isTRUE(cluster)) {
    cluster_ids <- .partition_peak_clusters(
      peaks_tbl,
      x = x,
      y = y,
      cluster_gap = cluster_gap
    )
    unique_clusters <- sort(unique(cluster_ids))

    if (!"detected_left_base" %in% names(peaks_tbl)) {
      peaks_tbl$detected_left_base <- peaks_tbl$left_base
    }
    if (!"detected_right_base" %in% names(peaks_tbl)) {
      peaks_tbl$detected_right_base <- peaks_tbl$right_base
    }

    integration_range <- range(x[is.finite(x)])
    fit_models_all <- vector("list", n_peaks)
    fit_params_all <- vector("list", n_peaks)
    fit_model_names <- rep(NA_character_, n_peaks)
    fit_areas <- peaks_tbl$area
    area_basis <- if ("area_basis" %in% names(peaks_tbl)) {
      peaks_tbl$area_basis
    } else {
      rep("observed_signal", n_peaks)
    }
    fit_r2_all <- rep(NA_real_, n_peaks)
    fit_qual_all <- rep(NA_character_, n_peaks)
    purity_all <- rep(NA_real_, n_peaks)
    overlap_all <- rep(NA_real_, n_peaks)
    components_all <- if (store_components) vector("list", n_peaks) else NULL
    fitted_total <- numeric(length(x))

    # Precompute ordered cluster extents so padding stays strictly clear of
    # neighboring clusters and never absorbs an adjacent cluster's peak.
    n_clusters <- length(unique_clusters)
    cluster_bounds <- lapply(unique_clusters, function(cid) {
      idx_c <- which(cluster_ids == cid)
      sub_p <- peaks_tbl[idx_c, , drop = FALSE]
      c(
        lo = min(
          pmin(sub_p$detected_left_base, sub_p$detected_right_base),
          na.rm = TRUE
        ),
        hi = max(
          pmax(sub_p$detected_left_base, sub_p$detected_right_base),
          na.rm = TRUE
        )
      )
    })
    c_lo_all <- vapply(cluster_bounds, function(b) b[["lo"]], numeric(1))
    c_hi_all <- vapply(cluster_bounds, function(b) b[["hi"]], numeric(1))
    c_ord <- order(c_lo_all)
    unique_clusters <- unique_clusters[c_ord]
    c_lo_all <- c_lo_all[c_ord]
    c_hi_all <- c_hi_all[c_ord]

    for (ci in seq_len(n_clusters)) {
      cid <- unique_clusters[[ci]]
      idx_c <- which(cluster_ids == cid)
      sub_peaks <- peaks_tbl[idx_c, , drop = FALSE]
      c_lo <- c_lo_all[[ci]]
      c_hi <- c_hi_all[[ci]]
      c_span <- max(c_hi - c_lo, diff(integration_range) / 50)
      left_limit <- if (ci > 1L) {
        max(integration_range[1], min(c_lo, c_hi_all[[ci - 1L]]))
      } else {
        integration_range[1]
      }
      right_limit <- if (ci < n_clusters) {
        min(integration_range[2], max(c_hi, c_lo_all[[ci + 1L]]))
      } else {
        integration_range[2]
      }
      win_lo <- max(left_limit, c_lo - cluster_pad * c_span)
      win_hi <- min(right_limit, c_hi + cluster_pad * c_span)

      in_win <- which(x >= win_lo & x <= win_hi)
      if (length(in_win) < 4L) {
        in_win <- which(x >= left_limit & x <= right_limit)
      }
      if (length(in_win) < 4L) {
        cli::cli_warn(
          "Skipping sparse cluster {cid} in row {row_idx}: fewer than 4 samples within neighboring-cluster bounds."
        )
        next
      }
      xc <- x[in_win]
      yc <- y[in_win]

      best <- .fit_peak_group(
        x = xc,
        y = yc,
        peaks_tbl = sub_peaks,
        candidate_models = candidate_models,
        optimizer = optimizer,
        max_iter = max_iter,
        tol = tol,
        n_starts = n_starts,
        constrain_positions = constrain_positions,
        smart_init = smart_init,
        row_idx = row_idx
      )
      if (is.null(best)) {
        cli::cli_warn(
          "Deconvolution failed for row {row_idx}, cluster {cid}."
        )
        next
      }

      qual_c <- assess_deconv_quality(xc, yc, best$opt_result, best$models)
      r2_c <- qual_c$goodness_of_fit$r_squared
      if (!is.na(r2_c) && r2_c < quality_threshold) {
        cli::cli_warn(
          c(
            "Deconvolution quality below threshold for row {row_idx}, cluster {cid}.",
            "i" = "R-squared = {round(r2_c, 3)}, threshold = {quality_threshold}"
          )
        )
      }

      for (j in seq_along(idx_c)) {
        g_idx <- idx_c[j]
        mdl <- best$models[[j]]
        prm <- best$opt_result$parameters[[j]]
        apex <- .fitted_component_apex(mdl, prm, x)
        win_p <- .fitted_component_window(
          peaks_tbl$detected_left_base[g_idx],
          peaks_tbl$detected_right_base[g_idx],
          apex$location,
          integration_range
        )
        peaks_tbl$location[g_idx] <- apex$location
        peaks_tbl$height[g_idx] <- apex$height
        peaks_tbl$left_base[g_idx] <- win_p[1]
        peaks_tbl$right_base[g_idx] <- win_p[2]

        fit_models_all[[g_idx]] <- mdl
        fit_params_all[[g_idx]] <- prm
        fit_model_names[g_idx] <- best$model_name
        fit_areas[g_idx] <- peak_model_area(mdl, prm, x_range = win_p)
        area_basis[g_idx] <- "fitted_component"
        fit_r2_all[g_idx] <- r2_c
        fit_qual_all[g_idx] <- qual_c$overall_grade
        if (
          !is.null(qual_c$peak_quality) &&
            nrow(qual_c$peak_quality) == length(idx_c)
        ) {
          purity_all[g_idx] <- qual_c$peak_quality$purity[j]
          overlap_all[g_idx] <- qual_c$peak_quality$overlap_degree[j]
        }
        if (store_components) {
          comp_vals <- peak_model_value(mdl, x, prm)
          components_all[[g_idx]] <- comp_vals
          fitted_total <- fitted_total + comp_vals
        }
      }
    }

    peaks_tbl$cluster_id <- cluster_ids
    peaks_tbl$fit_model_name <- fit_model_names
    peaks_tbl$fit_model <- fit_models_all
    peaks_tbl$fit_params <- fit_params_all
    peaks_tbl$area <- fit_areas
    peaks_tbl$area_basis <- area_basis
    peaks_tbl$fit_r_squared <- fit_r2_all
    peaks_tbl$fit_quality <- fit_qual_all
    peaks_tbl$purity <- purity_all
    peaks_tbl$overlap_degree <- overlap_all

    if (store_components) {
      attr(peaks_tbl, "fitted_components") <- components_all
      attr(peaks_tbl, "fitted_total") <- fitted_total
      attr(peaks_tbl, "residuals") <- y - fitted_total
    }

    class(peaks_tbl) <- c("peaks_tbl", class(tibble::tibble()))
    return(peaks_tbl)
  }

  # Global fitting (single model or AICc candidate selection across full chromatogram)
  best <- .fit_peak_group(
    x = x,
    y = y,
    peaks_tbl = peaks_tbl,
    candidate_models = candidate_models,
    optimizer = optimizer,
    max_iter = max_iter,
    tol = tol,
    n_starts = n_starts,
    constrain_positions = constrain_positions,
    smart_init = smart_init,
    row_idx = row_idx
  )

  if (is.null(best)) {
    cli::cli_warn("Deconvolution failed for row {row_idx}.")
    return(peaks_tbl)
  }

  models <- best$models
  opt_result <- best$opt_result

  # Assess quality
  quality <- assess_deconv_quality(x, y, opt_result, models)

  # Check quality threshold
  r_squared <- quality$goodness_of_fit$r_squared
  if (!is.na(r_squared) && r_squared < quality_threshold) {
    cli::cli_warn(
      c(
        "Deconvolution quality below threshold for row {row_idx}.",
        "i" = "R-squared = {round(r_squared, 3)}, threshold = {quality_threshold}"
      )
    )
  }

  # Preserve detected minima before fitting replaces the integration bounds.
  if (!"detected_left_base" %in% names(peaks_tbl)) {
    peaks_tbl$detected_left_base <- peaks_tbl$left_base
  }
  if (!"detected_right_base" %in% names(peaks_tbl)) {
    peaks_tbl$detected_right_base <- peaks_tbl$right_base
  }

  # Fit areas use finite windows within the measured axis.
  integration_range <- range(x[is.finite(x)])
  fit_areas <- numeric(n_peaks)
  for (i in seq_len(n_peaks)) {
    params <- opt_result$parameters[[i]]
    apex <- .fitted_component_apex(models[[i]], params, x)
    window <- .fitted_component_window(
      peaks_tbl$detected_left_base[i],
      peaks_tbl$detected_right_base[i],
      apex$location,
      integration_range
    )

    peaks_tbl$location[i] <- apex$location
    peaks_tbl$height[i] <- apex$height
    peaks_tbl$left_base[i] <- window[1]
    peaks_tbl$right_base[i] <- window[2]
    fit_areas[i] <- peak_model_area(
      models[[i]],
      params,
      x_range = window
    )
  }

  peaks_tbl$fit_model <- models
  peaks_tbl$fit_params <- opt_result$parameters
  if (length(candidate_models) > 1L) {
    peaks_tbl$fit_model_name <- rep(best$model_name, n_peaks)
  }
  peaks_tbl$area <- fit_areas
  peaks_tbl$area_basis <- rep("fitted_component", n_peaks)

  # Add quality columns
  peaks_tbl$fit_r_squared <- rep(r_squared, n_peaks)
  peaks_tbl$fit_quality <- rep(quality$overall_grade, n_peaks)

  # Add per-peak quality metrics
  if (!is.null(quality$peak_quality) && nrow(quality$peak_quality) == n_peaks) {
    peaks_tbl$purity <- quality$peak_quality$purity
    peaks_tbl$overlap_degree <- quality$peak_quality$overlap_degree
  }

  # Store components if requested
  if (store_components) {
    components <- lapply(seq_len(n_peaks), function(i) {
      peak_model_value(models[[i]], x, opt_result$parameters[[i]])
    })
    attr(peaks_tbl, "fitted_components") <- components
    attr(peaks_tbl, "fitted_total") <- opt_result$fitted_values
    attr(peaks_tbl, "residuals") <- opt_result$residuals
  }

  class(peaks_tbl) <- c("peaks_tbl", class(tibble::tibble()))
  peaks_tbl
}

.fitted_component_apex <- function(model, params, x) {
  if (inherits(model, "emg_peak_model")) {
    return(.fitted_emg_apex(model, params, x))
  }
  if (inherits(model, "bemg_peak_model")) {
    location <- min(max(.bemg_peak_mode(params), min(x)), max(x))
    return(list(
      location = location,
      height = peak_model_value(model, location, params)
    ))
  }

  if (all(c("center", "height") %in% names(params))) {
    axis_range <- range(x[is.finite(x)])
    location <- min(max(params$center, axis_range[1]), axis_range[2])
    if (
      model$name %in%
        c("gaussian", "bigaussian", "lorentzian", "fraser_suzuki")
    ) {
      height <- peak_model_value(model, location, params)
    } else {
      height <- params$height
    }
    return(list(location = location, height = height))
  }

  cli::cli_abort(
    "Fitted model {.val {model$name}} must provide center and height parameters."
  )
}

.fitted_component_window <- function(
  detected_left_base,
  detected_right_base,
  apex_location,
  observed_range
) {
  observed_range <- sort(observed_range)
  apex_location <- min(
    max(apex_location, observed_range[1]),
    observed_range[2]
  )
  detected_bounds <- c(detected_left_base, detected_right_base)
  detected_bounds <- detected_bounds[is.finite(detected_bounds)]
  candidates <- c(detected_bounds, apex_location)
  c(
    max(observed_range[1], min(candidates)),
    min(observed_range[2], max(candidates))
  )
}

.fitted_emg_apex <- function(model, params, x) {
  location <- min(max(.emg_peak_mode(params), min(x)), max(x))
  list(
    location = location,
    height = peak_model_value(model, location, params)
  )
}

#' @export
print.step_measure_peaks_deconvolve <- function(
  x,
  width = max(20, options()$width - 30),
  ...
) {
  model_name <- if (is.character(x$model)) {
    paste(x$model, collapse = "/")
  } else {
    x$model$name
  }
  title <- paste0("Deconvolve peaks (", model_name, ", ", x$optimizer, ")")
  peaks_col <- x$peaks_col %||% ".peaks"
  print_measure_step(
    title,
    x,
    width,
    tr_obj = peaks_col,
    untr_obj = list(rlang::sym(peaks_col))
  )
}

#' @rdname tidy.recipe
#' @export
#' @keywords internal
tidy.step_measure_peaks_deconvolve <- function(x, ...) {
  model_name <- if (is.character(x$model)) {
    paste(x$model, collapse = ",")
  } else {
    x$model$name
  }
  tibble::tibble(
    model = model_name,
    optimizer = x$optimizer,
    max_iter = .tidy_step_parameter(x$max_iter),
    quality_threshold = .tidy_step_parameter(x$quality_threshold),
    id = x$id
  )
}
