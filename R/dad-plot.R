# ==============================================================================
# Plots of DAD evidence
# ==============================================================================

.dad_colors <- c(
  "#0072B2",
  "#D55E00",
  "#009E73",
  "#CC79A7",
  "#E69F00",
  "#56B4E9"
)

.dad_axis_label <- function(name, unit) {
  if (is.na(unit)) {
    paste(name, "(unit not declared)")
  } else {
    paste0(name, " (", unit, ")")
  }
}

#' Plane of values as tiles, whatever the grid
#' @noRd
.dad_plane <- function(mat, times, wavelengths, panel = NULL) {
  edges <- function(v) {
    if (length(v) == 1L) {
      return(c(v - 0.5, v + 0.5))
    }
    mid <- (v[-1L] + v[-length(v)]) / 2
    c(2 * v[1L] - mid[1L], mid, 2 * v[length(v)] - mid[length(mid)])
  }
  # A screen shows no more than a few hundred columns, so thin long runs.
  step <- max(1L, length(times) %/% 400L)
  keep <- seq(1L, length(times), by = step)
  t_edge <- edges(times[keep])
  w_edge <- edges(wavelengths)
  out <- tibble::tibble(
    xmin = rep(t_edge[-length(t_edge)], times = length(wavelengths)),
    xmax = rep(t_edge[-1L], times = length(wavelengths)),
    ymin = rep(w_edge[-length(w_edge)], each = length(keep)),
    ymax = rep(w_edge[-1L], each = length(keep)),
    value = as.vector(mat[keep, , drop = FALSE])
  )
  out$panel <- panel
  out
}

.dad_plane_plot <- function(data, units, name = "Signal") {
  ggplot2::ggplot(data) +
    ggplot2::geom_rect(ggplot2::aes(
      xmin = .data$xmin,
      xmax = .data$xmax,
      ymin = .data$ymin,
      ymax = .data$ymax,
      fill = .data$value
    )) +
    ggplot2::scale_fill_viridis_c() +
    ggplot2::coord_cartesian(expand = FALSE) +
    ggplot2::labs(
      x = .dad_axis_label("Time", units[["time"]]),
      y = .dad_axis_label("Wavelength", units[["wavelength"]]),
      fill = .dad_axis_label(name, units[["value"]])
    ) +
    ggplot2::theme_minimal()
}

#' Plot a prepared DAD run
#'
#' @param object A result of [measure_dad_prepare()].
#' @param type `"prepared"` shows the array after every operation, `"raw"` the
#'   array as supplied. Saturated readings are red.
#' @param ... Not used.
#' @return A ggplot object.
#' @family dad-analysis
#' @examples
#' run <- measure_dad_prepare(
#'   outer(dnorm(1:60, 30, 4), dnorm(1:8, 4, 2)),
#'   time_range = c(10, 50)
#' )
#' ggplot2::autoplot(run)
#' ggplot2::autoplot(run, type = "raw")
#' @export
autoplot.measure_dad_signal <- function(
  object,
  type = c("prepared", "raw"),
  ...
) {
  type <- rlang::arg_match(type)
  source <- object
  if (type == "raw") {
    source <- object$raw
    if (is.null(source$matrix)) {
      cli::cli_abort(
        "The raw array was not kept; prepare with {.code keep_raw = TRUE}."
      )
    }
    rows <- order(source$times)
    cols <- order(source$wavelengths)
    source$matrix <- source$matrix[rows, cols, drop = FALSE]
    source$saturated <- source$saturated[rows, cols, drop = FALSE]
    source$times <- source$times[rows]
    source$wavelengths <- source$wavelengths[cols]
  }
  p <- .dad_plane_plot(
    .dad_plane(source$matrix, source$times, source$wavelengths),
    object$units
  ) +
    ggplot2::labs(
      title = paste(
        if (type == "raw") "Raw array" else "Prepared array",
        if (!is.na(object$source$run_id)) object$source$run_id
      ),
      subtitle = if (type == "raw") {
        "As supplied"
      } else {
        paste(object$operations$operation, collapse = ", then ")
      }
    )
  hit <- which(source$saturated, arr.ind = TRUE)
  if (nrow(hit) > 0L) {
    p <- p +
      ggplot2::geom_point(
        data = tibble::tibble(
          time = source$times[hit[, 1L]],
          wavelength = source$wavelengths[hit[, 2L]]
        ),
        ggplot2::aes(x = .data$time, y = .data$wavelength),
        color = "red",
        size = 0.4
      )
  }
  p
}

#' Plot the peak windows of a DAD run
#'
#' @param object A result of [measure_dad_peaks()].
#' @param ... Not used.
#' @return A ggplot object with the trace, the windows, the kept maxima (filled)
#'   and the maxima that were filtered out (open).
#' @family dad-analysis
#' @export
autoplot.measure_dad_peaks <- function(object, ...) {
  trace <- tibble::tibble(
    time = object$trace$location,
    value = object$trace$value
  )
  ggplot2::ggplot(trace) +
    ggplot2::geom_rect(
      data = object$windows,
      ggplot2::aes(
        xmin = .data$start,
        xmax = .data$end,
        ymin = -Inf,
        ymax = Inf
      ),
      fill = .dad_colors[1L],
      alpha = 0.12,
      color = "white"
    ) +
    ggplot2::geom_line(ggplot2::aes(x = .data$time, y = .data$value)) +
    ggplot2::geom_point(
      data = object$peaks,
      ggplot2::aes(x = .data$apex_time, y = .data$height, shape = .data$kept),
      color = .dad_colors[2L],
      size = 2
    ) +
    ggplot2::scale_shape_manual(
      values = c(`TRUE` = 16, `FALSE` = 1),
      labels = c(`TRUE` = "kept", `FALSE` = "filtered out"),
      name = "Maximum"
    ) +
    ggplot2::labs(
      title = "Peak windows",
      subtitle = paste(
        object$settings$contraction,
        "over wavelength; shaded areas are the windows"
      ),
      x = .dad_axis_label("Time", object$units[["time"]]),
      y = .dad_axis_label("Signal", object$units[["value"]])
    ) +
    ggplot2::theme_minimal()
}

#' Plot a DAD decomposition
#'
#' Every plot carries the status. Components of a result that is not usable are
#' dashed, and the status is red.
#'
#' @param object A result of [measure_dad_deconvolve()].
#' @param type What to draw:
#'
#'   * `"profiles"`: the measured trace at one wavelength, each component and
#'     their sum.
#'   * `"spectra"`: component spectra, each scaled to unit length.
#'   * `"planes"`: the analyzed data and the reconstruction on one color scale.
#'   * `"residuals"`: data minus reconstruction, as a multiple of the noise.
#'   * `"candidates"`: the residual for every component count tried.
#'   * `"raw"`: the raw array, with the analyzed window outlined.
#' @param wavelength For `"profiles"`, the wavelength of the trace. The default
#'   is the one at which the weakest component shows best.
#' @param ... Not used.
#' @return A ggplot object.
#' @family dad-analysis
#' @examples
#' times <- seq(0, 4, by = 0.02)
#' wavelengths <- seq(220, 320, by = 4)
#' set.seed(1)
#' x <- measure_dad_deconvolve(
#'   outer(dnorm(times, 1.9, 0.1), dnorm(wavelengths, 250, 12)) +
#'     outer(dnorm(times, 2.2, 0.1), dnorm(wavelengths, 280, 12)) +
#'     rnorm(length(times) * length(wavelengths), sd = 5e-5),
#'   times = times, wavelengths = wavelengths, shape = "gaussian"
#' )
#' ggplot2::autoplot(x)
#' ggplot2::autoplot(x, type = "residuals")
#' @export
autoplot.measure_dad_deconvolution <- function(
  object,
  type = c(
    "profiles",
    "spectra",
    "planes",
    "residuals",
    "candidates",
    "raw"
  ),
  wavelength = NULL,
  ...
) {
  type <- rlang::arg_match(type)
  rlang::check_number_decimal(wavelength, allow_null = TRUE)
  p <- switch(
    type,
    profiles = .dad_plot_profiles(object, wavelength),
    spectra = .dad_plot_spectra(object),
    planes = .dad_plot_planes(object),
    residuals = .dad_plot_residuals(object),
    candidates = .dad_plot_candidates(object),
    raw = .dad_plot_raw(object)
  )
  p +
    ggplot2::labs(
      subtitle = paste0(
        object$status,
        "\n",
        .dad_statuses[[object$status]],
        "\n",
        .dad_engine_text(object$engine)
      )
    ) +
    ggplot2::theme(
      plot.subtitle = ggplot2::element_text(
        color = if (object$usable) "grey30" else "#B2182B"
      )
    )
}

.dad_line_type <- function(x) {
  if (x$usable) "solid" else "22"
}

.dad_component_colors <- function(x) {
  ids <- x$components$component_id
  stats::setNames(rep_len(.dad_colors, length(ids)), ids)
}

.dad_component_scale <- function(x) {
  if (x$n_components > 0L) {
    ggplot2::scale_color_manual(values = .dad_component_colors(x))
  }
}

.dad_plot_profiles <- function(x, wavelength) {
  D <- x$signal$matrix
  at <- if (is.null(wavelength)) {
    # The wavelength at which the weakest component shows best.
    tall <- x$spectra * apply(x$profiles, 2L, max)
    which.max(if (x$n_components > 0L) apply(tall, 2L, min) else colSums(D))
  } else {
    which.min(abs(x$wavelengths - wavelength))
  }
  ids <- x$components$component_id
  parts <- tibble::tibble(
    time = rep(x$times, times = length(ids)),
    value = as.vector(sweep(x$profiles, 2L, x$spectra[, at], `*`)),
    component = rep(ids, each = length(x$times))
  )
  whole <- tibble::tibble(
    time = x$times,
    measured = D[, at],
    fitted = x$reconstruction[, at]
  )
  p <- ggplot2::ggplot(whole, ggplot2::aes(x = .data$time)) +
    ggplot2::geom_point(
      ggplot2::aes(y = .data$measured),
      color = "grey55",
      size = 0.9
    )
  if (length(ids) > 0L) {
    p <- p +
      ggplot2::geom_line(ggplot2::aes(y = .data$fitted), linewidth = 0.4) +
      ggplot2::geom_line(
        data = parts,
        ggplot2::aes(y = .data$value, color = .data$component),
        linetype = .dad_line_type(x),
        linewidth = 0.9
      )
  }
  p +
    .dad_component_scale(x) +
    ggplot2::labs(
      title = paste0(
        "Components at ",
        signif(x$wavelengths[at], 6),
        if (!is.na(x$units[["wavelength"]])) {
          paste0(" ", x$units[["wavelength"]])
        }
      ),
      caption = "Points: data. Black line: sum of the components.",
      x = .dad_axis_label("Time", x$units[["time"]]),
      y = .dad_axis_label("Signal", x$units[["value"]]),
      color = if (x$n_components > 0L) "Component"
    ) +
    ggplot2::theme_minimal()
}

.dad_plot_spectra <- function(x) {
  ggplot2::ggplot(
    tidy(x, "spectra"),
    ggplot2::aes(
      x = .data$wavelength,
      y = .data$absorbance,
      color = .data$component_id
    )
  ) +
    ggplot2::geom_line(linetype = .dad_line_type(x), linewidth = 0.9) +
    .dad_component_scale(x) +
    ggplot2::labs(
      title = "Component spectra",
      x = .dad_axis_label("Wavelength", x$units[["wavelength"]]),
      y = "Relative signal (unit length)",
      color = if (x$n_components > 0L) "Component"
    ) +
    ggplot2::theme_minimal()
}

.dad_plot_planes <- function(x) {
  data <- dplyr::bind_rows(
    .dad_plane(x$signal$matrix, x$times, x$wavelengths, "Data"),
    .dad_plane(x$reconstruction, x$times, x$wavelengths, "Reconstruction")
  )
  .dad_plane_plot(data, x$units) +
    ggplot2::facet_wrap(ggplot2::vars(.data$panel)) +
    ggplot2::labs(title = "Data and reconstruction")
}

.dad_plot_residuals <- function(x) {
  noise <- .dad_noise_floor(unname(x$purity$noise_sd), x$signal$matrix)
  data <- .dad_plane(
    sweep(x$residuals, 2L, noise, `/`),
    x$times,
    x$wavelengths
  )
  reach <- max(4, abs(data$value))
  p <- .dad_plane_plot(data, x$units)
  p$scales$scales <- list()
  p +
    ggplot2::scale_fill_gradient2(
      low = "#2166AC",
      mid = "white",
      high = "#B2182B",
      limits = c(-reach, reach)
    ) +
    ggplot2::labs(
      title = "Residuals",
      fill = "Residual / noise",
      caption = "Random speckle within about 3 is noise. Bands or lobes are misfit."
    )
}

.dad_plot_candidates <- function(x) {
  data <- x$candidates[x$candidates$fitted, ]
  ggplot2::ggplot(
    data,
    ggplot2::aes(x = .data$n_components, y = .data$noise_ratio)
  ) +
    ggplot2::geom_hline(yintercept = 1, color = "grey60", linetype = "dotted") +
    ggplot2::geom_line(color = "grey60") +
    ggplot2::geom_point(
      ggplot2::aes(shape = .data$supported),
      color = .dad_colors[1L],
      size = 3.5
    ) +
    ggplot2::scale_shape_manual(
      values = c(`TRUE` = 16, `FALSE` = 1),
      labels = c(`TRUE` = "yes", `FALSE` = "no"),
      limits = if (nrow(data) > 0L) c("TRUE", "FALSE") else character(),
      name = "Supported"
    ) +
    ggplot2::scale_x_continuous(breaks = data$n_components) +
    ggplot2::scale_y_log10() +
    ggplot2::labs(
      title = "Component counts compared",
      x = "Components",
      y = "Residual / noise (log scale)",
      caption = "More than one filled point means the count is ambiguous."
    ) +
    ggplot2::theme_minimal()
}

.dad_plot_raw <- function(x) {
  signal <- x$signal
  p <- autoplot(signal, type = "raw")
  rows <- range(signal$raw$times[signal$time_index])
  cols <- range(signal$raw$wavelengths[unlist(signal$wavelength_index)])
  p +
    ggplot2::annotate(
      "rect",
      xmin = rows[1L],
      xmax = rows[2L],
      ymin = cols[1L],
      ymax = cols[2L],
      fill = NA,
      color = "white",
      linewidth = 0.8
    )
}

#' Plot a processed DAD run or batch
#'
#' @param object A result of [measure_dad_process()] or [measure_dad_batch()].
#' @param ... Not used.
#' @return A ggplot object: for a run, the components of every window over the
#'   measured trace; for a batch, the status of every run and window.
#' @family dad-analysis
#' @export
autoplot.measure_dad_run <- function(object, ...) {
  signal <- object$signal
  at <- which.max(apply(signal$matrix, 2L, max))
  wave <- signal$wavelengths[at]
  parts <- dplyr::bind_rows(lapply(names(object$results), function(id) {
    fit <- object$results[[id]]
    j <- which.min(abs(fit$wavelengths - wave))
    ids <- fit$components$component_id
    tibble::tibble(
      time = rep(fit$times, times = length(ids)),
      value = as.vector(sweep(fit$profiles, 2L, fit$spectra[, j], `*`)),
      group = rep(sprintf("%s %s", id, ids), each = length(fit$times)),
      usable = rep(
        if (fit$usable) "usable" else "not usable",
        length(time)
      )
    )
  }))
  p <- ggplot2::ggplot(
    tibble::tibble(time = signal$times, value = signal$matrix[, at]),
    ggplot2::aes(x = .data$time, y = .data$value)
  ) +
    ggplot2::geom_line(color = "grey60")
  if (nrow(parts) > 0L) {
    p <- p +
      ggplot2::geom_line(
        data = parts,
        ggplot2::aes(
          group = .data$group,
          color = .data$usable,
          linetype = .data$usable
        ),
        linewidth = 0.8
      ) +
      ggplot2::scale_color_manual(
        values = c(usable = .dad_colors[1L], `not usable` = "#B2182B"),
        name = "Components"
      ) +
      ggplot2::scale_linetype_manual(
        values = c(usable = "solid", `not usable` = "22"),
        name = "Components"
      )
  }
  p +
    ggplot2::labs(
      title = paste("DAD run", object$run_id %|NA|% ""),
      subtitle = paste0("Gray: prepared trace at wavelength ", signif(wave, 6)),
      x = .dad_axis_label("Time", signal$units[["time"]]),
      y = .dad_axis_label("Signal", signal$units[["value"]])
    ) +
    ggplot2::theme_minimal()
}

#' @rdname autoplot.measure_dad_run
#' @export
autoplot.measure_dad_batch <- function(object, ...) {
  data <- object$summary
  data$window_id[is.na(data$window_id)] <- "whole run"
  data$run_id <- factor(data$run_id, levels = rev(unique(data$run_id)))
  ggplot2::ggplot(
    data,
    ggplot2::aes(x = .data$window_id, y = .data$run_id, fill = .data$usable)
  ) +
    ggplot2::geom_tile(color = "white") +
    ggplot2::geom_text(ggplot2::aes(label = .data$status), size = 3) +
    ggplot2::scale_fill_manual(
      values = c(`TRUE` = "#A6D5C6", `FALSE` = "#F4B6A6"),
      labels = c(`TRUE` = "yes", `FALSE` = "no"),
      name = "Usable"
    ) +
    ggplot2::labs(title = "Status of each window", x = "Window", y = "Run") +
    ggplot2::theme_minimal()
}
