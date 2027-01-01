# ==============================================================================
# Compare peak shapes, so that an answer does not rest on one of them
# ==============================================================================

# From the simplest to the most flexible. "auto" tries those the engine has; the
# native engine fits the others when it checks a result.
.dad_compared_shapes <- c("bemg", "fraser_suzuki", "ghvl")

# A residual above this multiple of the noise means the shape misses the data.
.dad_complete_fit <- 1.5

# Two fits are equally good when their squared residuals differ by this share.
.dad_same_fit <- 0.1

# No peak shape can mend these.
.dad_data_problems <- c(
  "low_signal",
  "too_few_points",
  "saturated",
  "possible_saturation",
  "too_many_components",
  "fit_failed",
  "peak_cut_off"
)

#' Decompose with the requested shape, or find one that fits
#'
#' A shape that fits the data to the noise is accepted as before. When it does
#' not, `"auto"` tries the others, and every usable answer is compared with them.
#' @noRd
.dad_decompose_shapes <- function(
  signal,
  noise_sd,
  settings,
  call = rlang::caller_env()
) {
  automatic <- settings$shape %in% "auto"
  free <- settings$method == "mcr_als" ||
    settings$profile_refinement == "nonnegative"
  shapes <- if (automatic) {
    intersect(.dad_compared_shapes, .dad_engine_shapes(settings$engine))
  } else {
    settings$shape
  }
  decompose <- function(shape) {
    settings$shape <- shape
    .dad_decompose(signal, noise_sd, settings, call)
  }
  results <- list(decompose(shapes[1L]))
  first <- results[[1L]]
  blocked <- first$conditions$condition[first$conditions$blocks]
  complete <- isTRUE(first$noise_ratio <= .dad_complete_fit) &&
    !"count_not_settled" %in% blocked
  if (free || complete || any(blocked %in% .dad_data_problems)) {
    return(first)
  }

  results <- c(results, lapply(shapes[-1L], decompose))
  chosen <- .dad_choose_shape(results)
  x <- results[[chosen]]
  extra <- list()
  if (chosen > 1L) {
    extra$used <- tibble::tibble(
      condition = "shape_replaced",
      blocks = FALSE,
      detail = paste0(
        "The residual with the ",
        shapes[1L],
        " shape is ",
        signif(first$noise_ratio, 3),
        " times the noise, so ",
        shapes[chosen],
        " was used."
      )
    )
  }
  fits <- .dad_rival_fits(results, x, signal, noise_sd, settings)
  x$shape_comparison <- .dad_shape_table(fits, x, shapes[chosen])
  if (x$usable) {
    extra$checks <- .dad_shape_conflicts(x, if (chosen > 1L) shapes[1L])
  }
  .dad_add_conditions(x, dplyr::bind_rows(extra))
}

.dad_engine_shapes <- function(engine) {
  table <- measure_dad_engines(check = FALSE)
  table$shape[table$engine == engine & !is.na(table$shape)]
}

#' The best fit, or a simpler one that is as good
#' @noRd
.dad_choose_shape <- function(results) {
  miss <- vapply(results, `[[`, numeric(1), "noise_ratio")^2
  miss[is.na(miss)] <- Inf
  count <- vapply(results, `[[`, integer(1), "n_components")
  tied <- which(miss <= min(miss) * (1 + .dad_same_fit))
  tied[order(count[tied], tied)[1L]]
}

#' Fits of every compared shape at the count shown and one more
#' @noRd
.dad_rival_fits <- function(results, x, signal, noise_sd, settings) {
  k <- x$n_components
  limit <- min(dim(signal$matrix) - c(1L, 0L))
  counts <- seq.int(k, min(k + 1L, limit))
  native <- utils::modifyList(
    settings,
    list(engine = "native", max_iter = 300L, tol = 1e-6)
  )
  done <- vapply(results, function(r) r$settings$shape, "")
  shapes <- union(done, .dad_compared_shapes)
  dplyr::bind_rows(lapply(shapes, function(shape) {
    at <- match(shape, done)
    dplyr::bind_rows(lapply(counts, function(count) {
      fits <- if (!is.na(at)) results[[at]]$candidate_fits
      hit <- match(count, vapply(fits, `[[`, integer(1), "k"))
      fit <- if (is.na(hit)) {
        if (!shape %in% .dad_native_shapes) {
          return(NULL)
        }
        native$shape <- shape
        .dad_fit_count(signal, count, native)
      } else {
        fits[[hit]]
      }
      if (!is.null(fit$error)) {
        return(NULL)
      }
      row <- .dad_candidate_row(fit, signal, noise_sd, settings)
      weights <- .trapezoid_weights(signal$times)
      tibble::tibble(
        shape = shape,
        n_components = count,
        noise_ratio = row$noise_ratio,
        areas = list(drop(crossprod(weights, fit$C)) * rowSums(fit$S))
      )
    }))
  }))
}

.dad_shape_table <- function(fits, x, used) {
  own <- x$components$total_area
  fits$max_area_difference <- vapply(
    fits$areas,
    function(a) {
      if (length(a) == length(own)) {
        max(abs(a / pmax(own, 1e-300) - 1))
      } else {
        NA_real_
      }
    },
    numeric(1)
  )
  fits$shown <- fits$shape == used & fits$n_components == x$n_components
  fits$areas <- NULL
  fits
}

#' Other shapes that fit about as well and give another answer
#'
#' `replaced` is the shape that missed the data. One odd peak can imitate two
#' ordinary ones, so the new shape settles the count only if one more peak of the
#' replaced shape does not fit as well.
#' @noRd
.dad_shape_conflicts <- function(x, replaced = NULL) {
  table <- x$shape_comparison
  own <- x$noise_ratio
  out <- list()
  more <- table[table$n_components > x$n_components, ]
  # Measured from the best fit with the same count, because another engine can
  # fit better without needing another component.
  same <- min(table$noise_ratio[table$n_components == x$n_components])
  gain <- 1 - more$noise_ratio^2 / same^2
  # As in the search for the count, a component must remove a large share.
  settles <- ifelse(
    more$shape %in% replaced,
    -.dad_same_fit,
    x$settings$min_improvement
  )
  more <- more[which(gain > settles), ]
  if (nrow(more) > 0L) {
    more <- more[which.min(more$noise_ratio), ]
    out$count <- tibble::tibble(
      condition = "count_not_settled",
      blocks = TRUE,
      detail = paste0(
        more$n_components,
        " components of the ",
        more$shape,
        " shape leave a residual of ",
        signif(more$noise_ratio, 3),
        " times the noise, against ",
        signif(same, 3),
        " for the best shape with ",
        x$n_components,
        "."
      )
    )
  }
  rivals <- table[
    !table$shown &
      table$n_components == x$n_components &
      table$noise_ratio <= max(own, .dad_complete_fit) &
      table$max_area_difference > x$settings$max_area_shift,
  ]
  if (nrow(rivals) > 0L) {
    worst <- rivals[which.max(rivals$max_area_difference), ]
    out$areas <- tibble::tibble(
      condition = "shapes_disagree",
      blocks = TRUE,
      detail = paste0(
        "The ",
        worst$shape,
        " shape also fits (residual ",
        signif(worst$noise_ratio, 3),
        " times the noise, against ",
        signif(own, 3),
        "), but changes an area by ",
        signif(100 * worst$max_area_difference, 2),
        "%."
      )
    )
  }
  dplyr::bind_rows(out)
}

#' Add conditions to a finished result and judge it again
#' @noRd
.dad_add_conditions <- function(x, extra) {
  if (nrow(extra) == 0L) {
    return(x)
  }
  x$conditions <- dplyr::bind_rows(x$conditions, extra)
  if ("count_not_settled" %in% extra$condition) {
    k <- x$n_components
    x$supported_counts <- sort(unique(c(x$supported_counts, k, k + 1L)))
    x$candidates$supported <- x$candidates$n_components %in% x$supported_counts
  }
  x$status <- .dad_status(x$conditions, x$n_components)
  x$usable <- x$status %in% .dad_usable_statuses
  x$components$usable <- rep(x$usable, x$n_components)
  x
}
