# ==============================================================================
# Peak picking on a DAD run: one trace, filters with reasons, and windows
# ==============================================================================

#' Find peak windows in a DAD run
#'
#' `measure_dad_peaks()` turns a prepared run into one trace, finds its maxima,
#' and groups them into time windows for [measure_dad_deconvolve()]. Maxima that
#' a filter removes stay in the table with the reason.
#'
#' @param data A result of [measure_dad_prepare()]. Correct the baseline first:
#'   borders and splitting assume the trace returns to zero.
#' @param contraction How to combine the wavelengths: `"mean"`, `"max"`, or
#'   `"weighted_mean"`, which gives noisy wavelengths less weight.
#' @param damping For `"weighted_mean"`, a number from 0 (weight by noise alone)
#'   to 1 (equal weights).
#' @param wavelength_range Optional increasing pair used for the trace.
#' @param time_range Optional increasing pair. Maxima outside it are dropped.
#' @param min_rel_height,min_height Smallest prominence, as a fraction of the
#'   largest one and in signal units.
#' @param min_snr Smallest prominence divided by the noise.
#' @param fwhm_range Optional increasing pair of allowed widths at half
#'   prominence, in time units.
#' @param width_at Fraction of the prominence at which the first borders are set.
#' @param expand_borders Move each border outward until the trace is down to the
#'   noise and no longer falling?
#' @param merge_overlapping Put peaks with overlapping borders in one window?
#' @param split_threshold Split a window at a valley lower than this fraction of
#'   the smaller neighbor. `NULL` never splits.
#' @param noise_time_range Optional time pair without peaks for the noise
#'   estimate. Otherwise the noise is the scaled median absolute deviation of
#'   fourth differences.
#' @param engine `"native"`, or `"mocca2"` to let MOCCA2's `find_peaks()` choose
#'   the maxima and borders. `min_snr` and `fwhm_range` are then applied
#'   afterward, because MOCCA2 has neither.
#'
#' @details
#' The `"max"` trace is always above zero where there is noise, so borders can run
#' far into the baseline, above all with MOCCA2. Prefer a mean.
#'
#' Overlapping peaks belong in one window. Splitting them at a valley gives each
#' side part of the other's area; [measure_dad_deconvolve()] separates them
#' instead. Keep `split_threshold` low for that reason.
#'
#' MOCCA2 0.1.18 can lose the leftmost peak when it merges. Such a maximum stays
#' in `peaks` with the reason `"lost when MOCCA2 merged peaks"`, and a warning is
#' given.
#'
#' @return A `measure_dad_peaks`, a list with
#'
#'   * `peaks`: one row per maximum with a prominence of at least five times the
#'     noise. It has `peak_id`, `window_id`, `apex_time`, `height`,
#'     `prominence`, `snr`, `fwhm`, `raw_row`, `kept` and `reason`.
#'   * `windows`: `window_id`, `start`, `end`, `n_maxima`, and the first and last
#'     raw rows.
#'   * `trace`, `noise`, `n_noise_maxima`, `units`, `settings`.
#' @family dad-analysis
#' @examples
#' times <- seq(0, 10, by = 0.02)
#' wavelengths <- seq(220, 320, by = 4)
#' set.seed(1)
#' run <- measure_dad_prepare(
#'   outer(
#'     100 * dnorm(times, 3, 0.1) + 40 * dnorm(times, 3.3, 0.1) +
#'       20 * dnorm(times, 7, 0.12),
#'     dnorm(wavelengths, 260, 15)
#'   ) + rnorm(length(times) * length(wavelengths), sd = 0.005),
#'   times, wavelengths
#' )
#' measure_dad_peaks(run)
#' @export
measure_dad_peaks <- function(
  data,
  contraction = c("mean", "max", "weighted_mean"),
  damping = 0.2,
  wavelength_range = NULL,
  time_range = NULL,
  min_rel_height = 0.01,
  min_height = 0,
  min_snr = 10,
  fwhm_range = NULL,
  width_at = 0.1,
  expand_borders = TRUE,
  merge_overlapping = TRUE,
  split_threshold = 0.05,
  noise_time_range = NULL,
  engine = c("native", "mocca2")
) {
  .dad_check_signal(data, "data")
  contraction <- rlang::arg_match(contraction)
  engine <- rlang::arg_match(engine)
  rlang::check_number_decimal(damping, min = 0, max = 1)
  rlang::check_number_decimal(min_rel_height, min = 0, max = 1)
  rlang::check_number_decimal(min_height, min = 0)
  rlang::check_number_decimal(min_snr, min = 0)
  rlang::check_number_decimal(width_at, min = 0, max = 1)
  rlang::check_bool(expand_borders)
  rlang::check_bool(merge_overlapping)
  rlang::check_number_decimal(
    split_threshold,
    min = 0,
    max = 1,
    allow_null = TRUE
  )
  if (!is.null(fwhm_range)) {
    .dad_check_range(fwhm_range, "fwhm_range")
  }
  if (!is.null(split_threshold) && !merge_overlapping) {
    # Without merging every window has one maximum, so nothing can be split.
    split_threshold <- NULL
  }

  keep <- .dad_in_range(data$wavelengths, wavelength_range, "wavelength_range")
  if (!any(keep)) {
    cli::cli_abort("No wavelengths fall in {.arg wavelength_range}.")
  }
  times <- data$times
  in_time <- .dad_in_range(times, time_range, "time_range")
  y <- .dad_contract(
    data$matrix[, keep, drop = FALSE],
    times,
    contraction,
    damping,
    noise_time_range
  )
  noise <- .dad_wavelength_noise(matrix(y), times, noise_time_range)
  floor <- .dad_noise_floor(noise, matrix(y))
  settings <- list(
    contraction = contraction,
    damping = if (contraction == "weighted_mean") damping,
    wavelength_range = wavelength_range,
    time_range = time_range,
    min_rel_height = min_rel_height,
    min_height = min_height,
    min_snr = min_snr,
    fwhm_range = fwhm_range,
    width_at = width_at,
    expand_borders = expand_borders,
    merge_overlapping = merge_overlapping,
    split_threshold = split_threshold,
    noise_time_range = noise_time_range,
    engine = engine,
    engine_version = as.character(utils::packageVersion("measure"))
  )

  found <- .dad_find_maxima(times, y, 5 * floor)
  maxima <- found$maxima
  reason <- rep(NA_character_, nrow(maxima))
  reject <- function(reason, bad, why) {
    reason[is.na(reason) & bad] <- why
    reason
  }
  reason <- reject(reason, !in_time[maxima$at], "outside time_range")
  largest <- max(c(0, maxima$prominence))
  reason <- reject(
    reason,
    maxima$prominence < min_rel_height * largest,
    "below min_rel_height"
  )
  reason <- reject(reason, maxima$prominence < min_height, "below min_height")
  reason <- reject(reason, maxima$prominence / floor < min_snr, "below min_snr")
  if (!is.null(fwhm_range)) {
    reason <- reject(
      reason,
      is.na(maxima$fwhm) |
        maxima$fwhm < fwhm_range[1] |
        maxima$fwhm > fwhm_range[2],
      "outside fwhm_range"
    )
  }

  if (engine == "native") {
    windows <- .dad_windows(
      y,
      maxima$at[is.na(reason)],
      maxima$prominence[is.na(reason)],
      floor,
      width_at,
      expand_borders,
      merge_overlapping,
      split_threshold
    )
  } else {
    span <- range(which(in_time))
    picked <- .mocca2_peaks(
      y,
      list(
        min_rel_height = min_rel_height,
        min_height = min_height,
        width_at = width_at,
        expand_borders = expand_borders,
        merge_overlapping = merge_overlapping,
        split_threshold = split_threshold,
        min_elution_time = span[1L] - 1L,
        max_elution_time = span[2L] - 1L
      )
    )
    settings$engine_version <- picked$version
    in_window <- unlist(picked$maxima)
    lost <- setdiff(picked$detected, in_window)
    # MOCCA2 reports the left sample of a plateau and measure the middle one.
    matches <- function(at, set) {
      vapply(at, function(i) any(abs(set - i) <= 1L), logical(1))
    }
    gone <- is.na(reason) & matches(maxima$at, lost)
    reason <- reject(reason, gone, "lost when MOCCA2 merged peaks")
    reason <- reject(
      reason,
      !matches(maxima$at, in_window),
      "not picked by MOCCA2"
    )
    if (any(gone)) {
      cli::cli_warn(
        c(
          "MOCCA2 dropped {sum(gone)} detected {cli::qty(sum(gone))}peak{?s} while merging, at time {.val {signif(times[maxima$at[gone]], 5)}}.",
          i = "Use {.code engine = \"native\"} or {.code merge_overlapping = FALSE}."
        ),
        class = "measure_dad_peak_lost"
      )
    }
    good <- maxima$at[is.na(reason)]
    windows <- tibble::tibble(
      left = picked$left,
      right = picked$right,
      maxima = lapply(picked$maxima, function(m) good[matches(good, m)])
    )
    windows <- windows[lengths(windows$maxima) > 0L, ]
  }
  windows <- windows[order(windows$left), ]
  ids <- sprintf("W%d", seq_len(nrow(windows)))
  owner <- rep(NA_character_, nrow(maxima))
  for (i in seq_along(ids)) {
    owner[is.na(reason) & maxima$at %in% windows$maxima[[i]]] <- ids[i]
  }

  structure(
    list(
      peaks = tibble::tibble(
        peak_id = sprintf("P%d", seq_len(nrow(maxima))),
        window_id = owner,
        apex_time = times[maxima$at],
        height = y[maxima$at],
        prominence = maxima$prominence,
        snr = maxima$prominence / floor,
        fwhm = maxima$fwhm,
        raw_row = data$time_index[maxima$at],
        kept = is.na(reason),
        reason = reason
      ),
      windows = tibble::tibble(
        window_id = ids,
        start = times[windows$left],
        end = times[windows$right],
        n_maxima = lengths(windows$maxima),
        raw_first_row = data$time_index[windows$left],
        raw_last_row = data$time_index[windows$right]
      ),
      trace = new_measure_tbl(location = times, value = y),
      noise = noise,
      n_noise_maxima = found$n_noise,
      units = data$units,
      settings = settings
    ),
    class = "measure_dad_peaks"
  )
}

.dad_contract <- function(mat, times, contraction, damping, noise_time_range) {
  if (contraction != "weighted_mean") {
    return(.dad_row_summary(mat, contraction))
  }
  noise <- .dad_noise_floor(
    .dad_wavelength_noise(mat, times, noise_time_range),
    mat
  )
  weight <- 1 / ((1 - damping) * noise + damping * sqrt(mean(noise^2)))
  drop(mat %*% (weight / sum(weight)))
}

#' Local maxima with prominence and width; small ones are only counted
#' @noRd
.dad_find_maxima <- function(times, y, smallest) {
  n <- length(y)
  runs <- rle(y)
  last <- cumsum(runs$lengths)
  first <- last - runs$lengths + 1L
  m <- length(runs$values)
  top <- if (m >= 3L) {
    step <- diff(runs$values)
    which(step[-(m - 1L)] > 0 & step[-1L] < 0) + 1L
  } else {
    integer()
  }
  at <- (first[top] + last[top]) %/% 2L
  prominence <- vapply(
    at,
    function(i) {
      higher <- which(y > y[i])
      left <- max(c(0L, higher[higher < i])) + 1L
      right <- min(c(n + 1L, higher[higher > i])) - 1L
      y[i] - max(min(y[left:i]), min(y[i:right]))
    },
    numeric(1)
  )
  big <- prominence >= smallest
  at_big <- at[big]
  size <- prominence[big]
  fwhm <- vapply(
    seq_along(at_big),
    function(j) {
      i <- at_big[j]
      level <- y[i] - size[j] / 2
      .find_crossing(times[i:n], y[i:n], level, "right") -
        .find_crossing(times[1:i], y[1:i], level, "left")
    },
    numeric(1)
  )
  list(
    maxima = tibble::tibble(at = at_big, prominence = size, fwhm = fwhm),
    n_noise = sum(!big)
  )
}

#' Borders around the kept maxima, then merged and split
#' @noRd
.dad_windows <- function(
  y,
  at,
  prominence,
  noise,
  width_at,
  expand,
  merge,
  split_threshold
) {
  n <- length(y)
  smooth <- stats::filter(y, c(1, 2, 3, 2, 1) / 9)
  smooth <- ifelse(is.na(smooth), y, smooth)
  left <- right <- integer(length(at))
  for (j in seq_along(at)) {
    level <- y[at[j]] - (1 - width_at) * prominence[j]
    below <- which(y <= level)
    l <- max(c(1L, below[below < at[j]]))
    r <- min(c(n, below[below > at[j]]))
    if (expand) {
      while (l > 1L && (smooth[l] > 2 * noise && smooth[l - 1L] <= smooth[l])) {
        l <- l - 1L
      }
      while (r < n && (smooth[r] > 2 * noise && smooth[r + 1L] <= smooth[r])) {
        r <- r + 1L
      }
    }
    left[j] <- l
    right[j] <- r
  }
  windows <- tibble::tibble(left = left, right = right, maxima = as.list(at))
  if (merge && length(at) > 1L) {
    windows <- windows[order(windows$left), ]
    # A window that starts at or before the furthest earlier end joins it.
    reach <- cummax(windows$right)
    group <- cumsum(c(TRUE, windows$left[-1L] >= reach[-length(reach)]))
    windows <- dplyr::bind_rows(lapply(split(windows, group), function(w) {
      tibble::tibble(
        left = min(w$left),
        right = max(w$right),
        maxima = list(sort(unlist(w$maxima)))
      )
    }))
  }
  if (is.null(split_threshold) || nrow(windows) == 0L) {
    return(windows)
  }
  dplyr::bind_rows(lapply(seq_len(nrow(windows)), function(i) {
    .dad_split_window(
      y,
      windows$left[i],
      windows$right[i],
      windows$maxima[[i]],
      split_threshold
    )
  }))
}

.dad_split_window <- function(y, left, right, maxima, threshold) {
  base <- max(0, min(y[left:right]))
  cuts <- integer()
  for (j in seq_len(length(maxima) - 1L)) {
    between <- seq.int(maxima[j], maxima[j + 1L])
    valley <- between[which.min(y[between])]
    smaller <- min(y[maxima[c(j, j + 1L)]]) - base
    if (y[valley] - base <= threshold * smaller) {
      cuts <- c(cuts, valley)
    }
  }
  starts <- c(left, cuts)
  ends <- c(cuts, right)
  tibble::tibble(
    left = starts,
    right = ends,
    maxima = lapply(seq_along(starts), function(i) {
      maxima[maxima >= starts[i] & maxima <= ends[i]]
    })
  )
}

#' @export
print.measure_dad_peaks <- function(x, ...) {
  cat("<measure_dad_peaks>\n")
  cat(
    "  Engine:   ",
    x$settings$engine,
    " ",
    x$settings$engine_version,
    ", ",
    x$settings$contraction,
    " over wavelength\n",
    sep = ""
  )
  cat(
    "  Maxima:   ",
    sum(x$peaks$kept),
    " kept, ",
    sum(!x$peaks$kept),
    " filtered out, ",
    x$n_noise_maxima,
    " below 5 times the noise\n",
    sep = ""
  )
  cat("  Noise:    ", signif(x$noise, 3), "\n", sep = "")
  print(x$windows)
  invisible(x)
}

#' @export
tidy.measure_dad_peaks <- function(x, type = c("peaks", "windows"), ...) {
  x[[rlang::arg_match(type)]]
}
