#' Savitzky-Golay Pre-Processing
#'
#' `step_measure_savitzky_golay` creates a *specification* of a recipe
#'  step that smooths and filters the measurement sequence.
#'
#' @param recipe A recipe object. The step will be added to the
#'  sequence of operations for this recipe.
#' @param measures An optional character vector of measure column names to
#'   process. If `NULL` (the default), all measure columns (columns with class
#'   `measure_list`) will be processed. Use this to limit processing to specific
#'   measure columns when working with multiple measurement types.
#' @param role Not used by this step since no new variables are
#'  created.
#' @param trained A logical to indicate if the quantities for
#'  preprocessing have been estimated.
#' @param degree An integer for the polynomial degree to use for smoothing.
#' @param window_side An integer for how many measurement points there are on
#' each side of the center point. This means that `window_side = 1` has a total
#' window width of 3 (e.g., width is `2 * window_side + 1`).
#' @param differentiation_order An integer for the degree of filtering (zero
#' indicates no differentiation).
#' @param skip A logical. Should the step be skipped when the
#'  recipe is baked by [bake()]? While all operations are baked
#'  when [prep()] is run, some operations may not be able to be
#'  conducted on new data (e.g. processing the outcome variable(s)).
#'  Care should be taken when using `skip = TRUE` as it may affect
#'  the computations for subsequent operations
#' @param id A character string that is unique to this step to identify it.
#' @return An updated version of `recipe` with the new step added to the
#' sequence of any existing operations.
#'
#' @export
#' @family measure-smoothing
#' @family measure-differencing
#' @details
#' This method can both smooth out random noise and reduce between-predictor
#' correlation. It fits a polynomial to a window of measurements and this results
#' in fewer measurements than the input. Measurements are assumed to be equally
#' spaced,
#' and all measurements processed together must have identical locations. The
#' output retains the original location labels at the centers of each window.
#' Calculations use unit spacing between measurement indices. Differentiation
#' therefore follows `prospectr::savitzkyGolay()` with `delta.wav = 1` and is
#' scaled per index step, without adjustment for the numeric spacing between
#' location labels. Smoothing preserves the declared quantity and unit. A
#' positive order records `signal_derivative` and leaves its unit unspecified.
#'
#' The polynomial degree should be less than the window size. Also, window
#' size must be greater than polynomial degree. If either case is true, the
#' original argument values are increased to satisfy these conditions (with a
#' warning).
#'
#' **No selectors should be supplied to this step function**. The data should be in
#' a special internal format produced by [step_measure_input_wide()] or
#' [step_measure_input_long()].
#'
#' # Tidying
#'
#' When you [`tidy()`][recipes::tidy.recipe()] this step, a tibble with columns
#' <describe tidying> is returned.
#'
#' @examples
#' if (rlang::is_installed("prospectr")) {
#'   rec <-
#'     recipe(water + fat + protein ~ ., data = meats_long) |>
#'     update_role(id, new_role = "id") |>
#'     step_measure_input_long(transmittance, location = vars(channel)) |>
#'     step_measure_savitzky_golay(
#'       differentiation_order = 1,
#'       degree = 3,
#'       window_side = 5
#'     ) |>
#'     prep()
#' }
step_measure_savitzky_golay <-
  function(
    recipe,
    measures = NULL,
    role = NA,
    trained = FALSE,
    degree = 3,
    window_side = 11,
    differentiation_order = 0,
    skip = FALSE,
    id = rand_id("measure_savitzky_golay")
  ) {
    recipes::add_step(
      recipe,
      step_measure_savitzky_golay_new(
        measures = measures,
        trained = trained,
        role = role,
        degree = degree,
        window_side = window_side,
        differentiation_order = differentiation_order,
        skip = skip,
        id = id
      )
    )
  }

step_measure_savitzky_golay_new <-
  function(
    measures,
    role,
    trained,
    degree,
    window_side,
    differentiation_order,
    skip,
    id
  ) {
    recipes::step(
      subclass = "measure_savitzky_golay",
      measures = measures,
      role = role,
      trained = trained,
      degree = degree,
      window_side = window_side,
      differentiation_order = differentiation_order,
      skip = skip,
      id = id
    )
  }

#' @export
prep.step_measure_savitzky_golay <- function(x, training, info = NULL, ...) {
  check_for_measure(training)
  if (!rlang::is_scalar_integerish(x$degree, finite = TRUE) || x$degree < 1) {
    cli::cli_abort(
      "The {.arg degree} argument to \\
                   {.fn  step_measure_savitzky_golay} was {x$degree} and \\
                   should be a single integer greater than zero."
    )
  }
  if (
    !rlang::is_scalar_integerish(x$differentiation_order, finite = TRUE) ||
      x$differentiation_order < 0
  ) {
    cli::cli_abort(
      "The {.arg differentiation_order} argument to \\
                    {.fn  step_measure_savitzky_golay} should be a single \\
                    integer greater than -1."
    )
  }
  if (
    !rlang::is_scalar_integerish(x$window_side, finite = TRUE) ||
      x$window_side < 1
  ) {
    cli::cli_abort(
      "The {.arg window_side} argument to \\
                    {.fn  step_measure_savitzky_golay} should be an \\
                    integer greater than 0."
    )
  }

  window_size <- 2 * x$window_side + 1

  # polynomial order p must be greater or equal to differentiation order m
  if (x$degree < x$differentiation_order) {
    old_degree <- x$degree
    x$degree <- x$differentiation_order
    cli::cli_warn(
      "The {.arg degree} argument to {.fn step_measure_savitzky_golay} should be
      greater than or equal to {.arg differentiation_order}
      ({x$differentiation_order}). The polynomial degree was increased from
      {old_degree} to {x$degree}."
    )
  }
  # filter length w must be greater than polynomial order p
  if (x$degree >= window_size) {
    old_val <- x$window_side
    old_size <- 2 * old_val + 1
    new_size <- x$degree + 1
    if (new_size %% 2 == 0) {
      new_size <- new_size + 1
    }
    x$window_side <- (new_size - 1) / 2
    cli::cli_warn(
      "The window size ({old_size}) should be greater than {.arg degree}
      ({x$degree}). {.arg window_side} was increased from {old_val} to
      {x$window_side}."
    )
  }

  # Resolve which columns to process
  if (is.null(x$measures)) {
    measure_cols <- find_measure_cols(training)
  } else {
    measure_cols <- x$measures
  }

  step_measure_savitzky_golay_new(
    measures = measure_cols,
    role = x$role,
    trained = TRUE,
    degree = x$degree,
    window_side = x$window_side,
    differentiation_order = x$differentiation_order,
    skip = x$skip,
    id = x$id
  )
}

#' @export
bake.step_measure_savitzky_golay <- function(object, new_data, ...) {
  for (col in object$measures) {
    input <- new_data[[col]]
    res <-
      .comp_savitzky_golay(
        input,
        diffs = object$differentiation_order,
        degree = object$degree,
        window = 2 * object$window_side + 1
      )
    quantity <- if (object$differentiation_order == 0) {
      NULL
    } else {
      "signal_derivative"
    }
    new_data[[col]] <- .measure_operation_result(
      input,
      res,
      quantity = quantity,
      unit = NULL
    )
  }
  tibble::as_tibble(new_data)
}

#' @export
print.step_measure_savitzky_golay <-
  function(x, width = max(20, options()$width - 30), ...) {
    title <- "Savitzky-Golay preprocessing on "

    if (x$trained) {
      cat(title, "<internal measurements>", sep = "")
    } else {
      cat(title)
    }
    cat("\n")

    invisible(x)
  }

#' @rdname tidy.recipe
#' @param x A step object.
#' @param ... Not used.
#' @export
tidy.step_measure_savitzky_golay <- function(x, ...) {
  if (is_trained(x)) {
    terms <- x$measures
  } else {
    terms <- "<all measure columns>"
  }
  tibble::tibble(
    terms = terms,
    id = x$id
  )
}

#' Set package dependencies
#' @param x A step object.
#' @param ... Not used.
#' @return A character vector of package names required by the step.
#' @name required_pkgs.recipe
#' @export
required_pkgs.step_measure_savitzky_golay <- function(x, ...) {
  c("measure", "prospectr")
}


# ------------------------------------------------------------------------------

.comp_savitzky_golay <- function(dat, diffs = 1, degree = 2, window = 3, ...) {
  rlang::check_installed("prospectr")
  loc <- dat[[1]]$location

  same_locations <- vapply(
    dat,
    function(measure) {
      measure_locations <- measure$location
      length(measure_locations) == length(loc) &&
        isTRUE(all(measure_locations == loc))
    },
    logical(1)
  )

  if (!all(same_locations)) {
    cli::cli_abort(
      "Savitzky-Golay processing requires all measurements to have identical locations."
    )
  }

  dat <- measure_to_matrix(dat)

  cl <-
    rlang::call2(
      "savitzkyGolay",
      .ns = "prospectr",
      X = rlang::expr(dat),
      m = diffs,
      p = degree,
      w = window,
      ...
    )
  res <- try(rlang::eval_tidy(cl), silent = TRUE)

  if (inherits(res, "try-error")) {
    msg <- as.character(res)
    msg <- strsplit(msg, " : ")[[1]][2]
    msg <- gsub("\\n", "", msg)
    cli::cli_abort("Savitzky-Golay computations failed with error: {msg}")
  }

  edge_points <- (ncol(dat) - ncol(res)) / 2
  if (edge_points < 0 || edge_points != floor(edge_points)) {
    cli::cli_abort(
      "Savitzky-Golay output cannot be centered on the input measurement locations."
    )
  }
  loc <- loc[seq_len(ncol(res)) + edge_points]

  matrix_to_measure(res, loc)
}
