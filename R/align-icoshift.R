# ==============================================================================
# icoshift: Fast FFT Interval-Correlated Shifting Alignment
#
# Savorani, Tomasi, & Engelsen (2010). icoshift: A versatile tool for the rapid
# alignment of 1D NMR and chromatographic data. J. Magn. Reson. 202, 190-202.
# ==============================================================================

#' Interval-Correlated Shifting (icoshift) Alignment
#'
#' `step_measure_align_icoshift()` creates a *specification* of a recipe step
#' that aligns chromatograms or spectra using FFT-based interval-correlated
#' shifting (*icoshift*). Each signal is optionally globally co-shifted first,
#' then divided into contiguous intervals whose local shifts relative to a
#' training reference are found via \eqn{O(N \log N)} FFT cross-correlation.
#'
#' @param recipe A recipe object.
#' @param measures An optional character vector of measure column names.
#' @param intervals Either a positive integer giving the number of equal-length
#'   intervals (default `10L`, or `1L` for global co-shift only), or a list of
#'   length-2 numeric vectors `c(start, end)` specifying explicit intervals in
#'   axis units.
#' @param max_shift Maximum shift per interval in sample points: either a
#'   non-negative integer or `"auto"` (default, uses `floor(interval_length / 3)`).
#' @param co_shift Logical. Apply a preliminary whole-trace global FFT co-shift
#'   before local interval alignment? Default is `TRUE`.
#' @param reference How to compute the reference trace from training data:
#'   `"median"` (default), `"mean"`, `"first"`, or `"max_corr"` (trace with
#'   highest average correlation to all other training traces).
#' @param fill Boundary fill strategy for shifted segments: `"edge"` (default,
#'   constant extension from segment boundary), `"zero"`, or `"na"`.
#' @param role Not used.
#' @param trained Logical indicating if the step has been trained.
#' @param skip Logical. Should the step be skipped when baking?
#' @param id Unique step identifier.
#'
#' @return An updated recipe with the new step added.
#'
#' @details
#' Unlike dynamic or correlation-optimized warping (DTW/COW), *icoshift*
#' applies rigid integer-point shifts per interval rather than non-uniform
#' interpolation stretching. As a result it runs in \eqn{O(N \log N)} time via
#' [stats::fft()] and preserves integrated peak areas inside each shifted
#' interval.
#'
#' All selected columns must share a common coordinate grid between training
#' and baking; resample upstream with [step_measure_resample()] if grids differ.
#'
#' @references
#' Savorani, F., Tomasi, G., & Engelsen, S. B. (2010). icoshift: A versatile
#' tool for the rapid alignment of 1D NMR spectra. *Journal of Magnetic
#' Resonance*, 202(2), 190-202.
#'
#' @family measure-align
#' @seealso [step_measure_align_shift()], [step_measure_align_cow()]
#' @export
#'
#' @examples
#' library(recipes)
#'
#' # Measure before-and-after alignment on the measured NIR transmittance data
#' raw_rec <- recipe(water + fat + protein ~ ., data = meats_long) |>
#'   update_role(id, new_role = "id") |>
#'   step_measure_input_long(transmittance, location = vars(channel)) |>
#'   prep()
#'
#' aligned_rec <- raw_rec |>
#'   step_measure_align_icoshift(intervals = 5L, max_shift = 5L) |>
#'   prep()
#'
#' raw_sample <- bake(raw_rec, new_data = NULL)$.measures[[1]]
#' aligned_sample <- bake(aligned_rec, new_data = NULL)$.measures[[1]]
#'
#' # Compare the same measured spectrum before and after interval alignment on
#' # common axes; inspect how band positions shift without distorting peak height.
#' y_lim <- range(c(raw_sample$value, aligned_sample$value), na.rm = TRUE)
#' plot(
#'   raw_sample$location,
#'   raw_sample$value,
#'   type = "l",
#'   col = "grey55",
#'   ylim = y_lim,
#'   xlab = "Spectral channel (index)",
#'   ylab = "Measured NIR transmittance (AU)",
#'   main = "Measured NIR spectrum before vs. after icoshift alignment"
#' )
#' lines(aligned_sample$location, aligned_sample$value, col = "steelblue", lwd = 1.5)
#' legend(
#'   "topright",
#'   legend = c("Raw measured spectrum", "icoshift-aligned spectrum"),
#'   col = c("grey55", "steelblue"),
#'   lty = 1,
#'   bty = "n"
#' )
step_measure_align_icoshift <- function(
  recipe,
  measures = NULL,
  intervals = 10L,
  max_shift = "auto",
  co_shift = TRUE,
  reference = c("median", "mean", "first", "max_corr"),
  fill = c("edge", "zero", "na"),
  role = NA,
  trained = FALSE,
  skip = FALSE,
  id = recipes::rand_id("measure_align_icoshift")
) {
  reference <- rlang::arg_match(reference)
  fill <- rlang::arg_match(fill)

  if (is.numeric(intervals)) {
    if (
      length(intervals) != 1L ||
        !is.finite(intervals) ||
        intervals < 1 ||
        intervals != floor(intervals)
    ) {
      cli::cli_abort(
        "{.arg intervals} must be a single positive integer or a list of `c(start, end)` bounds."
      )
    }
    intervals <- as.integer(intervals)
  } else if (is.list(intervals) && length(intervals) > 0L) {
    for (iv in intervals) {
      if (
        !is.numeric(iv) ||
          length(iv) != 2L ||
          !all(is.finite(iv)) ||
          iv[1] >= iv[2]
      ) {
        cli::cli_abort(
          "Each explicit interval must be an increasing finite numeric pair `c(start, end)`."
        )
      }
    }
    starts <- vapply(intervals, function(iv) iv[1], numeric(1))
    ends <- vapply(intervals, function(iv) iv[2], numeric(1))
    iv_ord <- order(starts, ends)
    if (length(intervals) > 1L) {
      for (k in seq.int(2L, length(intervals))) {
        if (starts[iv_ord[k]] < ends[iv_ord[k - 1L]]) {
          cli::cli_abort(
            "Explicit {.arg intervals} must be disjoint (overlapping interiors are not allowed)."
          )
        }
      }
    }
  } else {
    cli::cli_abort(
      "{.arg intervals} must be a positive integer or a non-empty list of numeric pairs."
    )
  }

  if (!identical(max_shift, "auto")) {
    if (
      !is.numeric(max_shift) ||
        length(max_shift) != 1L ||
        !is.finite(max_shift) ||
        max_shift < 0 ||
        max_shift != floor(max_shift)
    ) {
      cli::cli_abort(
        "{.arg max_shift} must be {.val auto} or a single non-negative integer."
      )
    }
    max_shift <- as.integer(max_shift)
  }

  if (!is.logical(co_shift) || length(co_shift) != 1L || is.na(co_shift)) {
    cli::cli_abort("{.arg co_shift} must be a single `TRUE` or `FALSE` value.")
  }

  recipes::add_step(
    recipe,
    step_measure_align_icoshift_new(
      measures = measures,
      intervals = intervals,
      max_shift = max_shift,
      co_shift = co_shift,
      reference = reference,
      fill = fill,
      ref_spectrum = NULL,
      interval_indices = NULL,
      locations = NULL,
      role = role,
      trained = trained,
      skip = skip,
      id = id
    )
  )
}

step_measure_align_icoshift_new <- function(
  measures,
  intervals,
  max_shift,
  co_shift,
  reference,
  fill,
  ref_spectrum,
  interval_indices,
  locations,
  role,
  trained,
  skip,
  id
) {
  recipes::step(
    subclass = "measure_align_icoshift",
    measures = measures,
    intervals = intervals,
    max_shift = max_shift,
    co_shift = co_shift,
    reference = reference,
    fill = fill,
    ref_spectrum = ref_spectrum,
    interval_indices = interval_indices,
    locations = locations,
    role = role,
    trained = trained,
    skip = skip,
    id = id
  )
}

#' FFT cross-correlation lag maximizing inner product between x and ref
#' Returns integer shift s such that shifting x right by s (or left if s < 0)
#' aligns x to ref.
#' @noRd
.fft_best_shift <- function(x, ref, max_shift) {
  n <- length(x)
  if (n < 3L || max_shift <= 0L) {
    return(0L)
  }
  max_lag <- min(as.integer(max_shift), n - 1L)

  xc <- x - mean(x, na.rm = TRUE)
  rc <- ref - mean(ref, na.rm = TRUE)
  xc[!is.finite(xc)] <- 0
  rc[!is.finite(rc)] <- 0
  if (sum(xc^2) <= 1e-30 || sum(rc^2) <= 1e-30) {
    return(0L)
  }

  # Zero-pad to next power of 2 >= 2 * n for linear (non-circular) cross-correlation
  m <- 2L^ceiling(log2(2L * n))
  x_pad <- c(xc, numeric(m - n))
  r_pad <- c(rc, numeric(m - n))

  # cc[k] corresponds to sum_t r[t] * x[t - lag]
  # lag = 0 at index 1, lag = +1..max_lag at indices 2..(max_lag+1),
  # lag = -1..-max_lag at indices m..(m - max_lag + 1).
  cc <- Re(stats::fft(
    stats::fft(r_pad) * Conj(stats::fft(x_pad)),
    inverse = TRUE
  ))

  pos_idx <- seq_len(max_lag + 1L)
  neg_idx <- seq.int(m - max_lag + 1L, m)
  lags <- c(seq.int(-max_lag, -1L), seq.int(0L, max_lag))
  scores <- c(cc[neg_idx], cc[pos_idx])

  # Tie-break toward smallest absolute shift
  best <- which(scores == max(scores))
  if (length(best) > 1L) {
    best <- best[which.min(abs(lags[best]))]
  }
  lags[best]
}

#' Shift a numeric vector by integer `shift` points with chosen fill mode
#' Positive shift moves features to higher indices (right); negative moves left.
#' @noRd
.icoshift_apply_shift <- function(v, shift, fill = "edge") {
  n <- length(v)
  shift <- as.integer(shift)
  if (shift == 0L || n == 0L) {
    return(v)
  }
  if (abs(shift) >= n) {
    if (identical(fill, "zero")) {
      return(numeric(n))
    }
    if (identical(fill, "na")) {
      return(rep(NA_real_, n))
    }
    return(rep(if (shift > 0L) v[1L] else v[n], n))
  }

  out <- numeric(n)
  if (shift > 0L) {
    fill_val <- switch(fill, edge = v[1L], zero = 0, na = NA_real_)
    out[seq_len(shift)] <- fill_val
    out[seq.int(shift + 1L, n)] <- v[seq_len(n - shift)]
  } else {
    k <- -shift
    fill_val <- switch(fill, edge = v[n], zero = 0, na = NA_real_)
    out[seq_len(n - k)] <- v[seq.int(k + 1L, n)]
    out[seq.int(n - k + 1L, n)] <- fill_val
  }
  out
}

#' Resolve intervals into list of (start_idx, end_idx) pairs
#' @noRd
.icoshift_resolve_intervals <- function(locations, intervals) {
  n <- length(locations)
  if (is.numeric(intervals)) {
    k <- min(as.integer(intervals), max(1L, floor(n / 3L)))
    edges <- round(seq(1, n + 1, length.out = k + 1L))
    out <- vector("list", k)
    for (j in seq_len(k)) {
      out[[j]] <- c(as.integer(edges[j]), as.integer(edges[j + 1L] - 1L))
    }
    return(out)
  }
  starts <- vapply(intervals, function(iv) iv[1], numeric(1))
  ends <- vapply(intervals, function(iv) iv[2], numeric(1))
  iv_ord <- order(starts, ends)
  if (length(intervals) > 1L) {
    for (k in seq.int(2L, length(intervals))) {
      if (starts[iv_ord[k]] < ends[iv_ord[k - 1L]]) {
        cli::cli_abort(
          "Explicit {.arg intervals} must be disjoint (overlapping interiors are not allowed)."
        )
      }
    }
  }

  out <- list()
  used <- logical(n)
  for (iv in intervals[iv_ord]) {
    idx <- which(locations >= iv[1] & locations <= iv[2] & !used)
    if (length(idx) >= 3L) {
      used[idx] <- TRUE
      out[[length(out) + 1L]] <- c(min(idx), max(idx))
    }
  }
  if (length(out) == 0L) {
    cli::cli_abort(
      "None of the supplied {.arg intervals} contain at least 3 grid points."
    )
  }
  out
}

#' Align one measure_tbl using precomputed icoshift reference and intervals
#' @noRd
.icoshift_align_single <- function(
  m,
  ref_spectrum,
  interval_indices,
  max_shift,
  co_shift,
  fill
) {
  y <- m$value
  n <- length(y)

  if (isTRUE(co_shift)) {
    g_max <- if (identical(max_shift, "auto")) {
      max(1L, as.integer(floor(n / 4)))
    } else {
      as.integer(max_shift)
    }
    g_shift <- .fft_best_shift(y, ref_spectrum, g_max)
    y <- .icoshift_apply_shift(y, g_shift, fill = fill)
  }

  out <- y
  for (iv in interval_indices) {
    idx <- seq.int(iv[1L], iv[2L])
    seg_len <- length(idx)
    if (seg_len < 3L) {
      next
    }
    lim <- if (identical(max_shift, "auto")) {
      max(1L, as.integer(floor(seg_len / 3)))
    } else {
      min(as.integer(max_shift), seg_len - 1L)
    }
    seg_shift <- .fft_best_shift(y[idx], ref_spectrum[idx], lim)
    out[idx] <- .icoshift_apply_shift(y[idx], seg_shift, fill = fill)
  }

  new_measure_tbl(location = m$location, value = out)
}

#' @export
prep.step_measure_align_icoshift <- function(x, training, info = NULL, ...) {
  check_for_measure(training)

  measure_cols <- x$measures %||% find_measure_cols(training)

  locations <- .alignment_training_grids(training, measure_cols)
  if (length(locations) >= 3L) {
    diffs <- diff(locations)
    med_diff <- stats::median(diffs)
    irregular <- !all(is.finite(diffs)) ||
      !is.finite(med_diff) ||
      abs(med_diff) < .Machine$double.eps ||
      any(abs(diffs - med_diff) / abs(med_diff) > 1e-6)
    if (isTRUE(irregular)) {
      cli::cli_abort(c(
        "{.fn step_measure_align_icoshift} requires a regularly spaced coordinate grid.",
        "i" = "Resample irregular measurements onto a uniform grid first with {.fn step_measure_resample}."
      ))
    }
  }
  col <- measure_cols[1L]
  mat <- measure_to_matrix(training[[col]])

  ref_spectrum <- switch(
    x$reference,
    median = apply(mat, 2L, stats::median, na.rm = TRUE),
    mean = colMeans(mat, na.rm = TRUE),
    first = mat[1L, ],
    max_corr = {
      if (nrow(mat) == 1L) {
        mat[1L, ]
      } else {
        cm <- suppressWarnings(stats::cor(
          t(mat),
          use = "pairwise.complete.obs"
        ))
        cm[!is.finite(cm)] <- 0
        mat[which.max(rowMeans(cm)), ]
      }
    }
  )

  iv_indices <- .icoshift_resolve_intervals(locations, x$intervals)

  step_measure_align_icoshift_new(
    measures = measure_cols,
    intervals = x$intervals,
    max_shift = x$max_shift,
    co_shift = x$co_shift,
    reference = x$reference,
    fill = x$fill,
    ref_spectrum = ref_spectrum,
    interval_indices = iv_indices,
    locations = locations,
    role = x$role,
    trained = TRUE,
    skip = x$skip,
    id = x$id
  )
}

#' @export
bake.step_measure_align_icoshift <- function(object, new_data, ...) {
  for (col in object$measures) {
    .check_alignment_grid(object, new_data[[col]])
    aligned <- purrr::map(
      new_data[[col]],
      .icoshift_align_single,
      ref_spectrum = object$ref_spectrum,
      interval_indices = object$interval_indices,
      max_shift = object$max_shift,
      co_shift = object$co_shift,
      fill = object$fill
    )
    new_data[[col]] <- .measure_operation_result(new_data[[col]], aligned)
  }
  tibble::as_tibble(new_data)
}

#' @export
print.step_measure_align_icoshift <- function(
  x,
  width = max(20, options()$width - 30),
  ...
) {
  iv_label <- if (is.list(x$intervals)) {
    paste0(length(x$intervals), " custom intervals")
  } else {
    paste0(x$intervals, " intervals")
  }
  title <- paste0("icoshift alignment (", iv_label, ") on ")
  print_measure_step(title, x, width)
}

#' @rdname tidy.recipe
#' @export
#' @keywords internal
tidy.step_measure_align_icoshift <- function(x, ...) {
  tibble::tibble(
    terms = if (is_trained(x)) x$measures else "<all measure columns>",
    n_intervals = if (is.list(x$intervals)) {
      length(x$intervals)
    } else {
      as.integer(x$intervals)
    },
    co_shift = x$co_shift,
    reference = x$reference,
    fill = x$fill,
    id = x$id
  )
}
