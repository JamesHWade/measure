# ==============================================================================
# N-Dimensional Measurement Classes
#
# This file defines the S3 class infrastructure for n-dimensional measurement
# data:
# - measure_nd_tbl: Individual nD measurement (tibble with location_1..n, value)
# - measure_nd_list: Collection of nD measurements (list column in data frames)
#
# These extend the 1D classes (measure_tbl, measure_list) to support
# multi-dimensional analytical data like LC-DAD, 2D NMR, EEM fluorescence, etc.
# ==============================================================================

# ------------------------------------------------------------------------------
# measure_nd_tbl: Individual n-dimensional measurement tibble
# ------------------------------------------------------------------------------

#' Create a new n-dimensional measure tibble
#'
#' Constructor for creating a single n-dimensional measurement object
#' containing location coordinates (e.g., wavelength, retention time)
#' and values.
#'
#' @param ... Named location vectors. Names should follow the pattern
#'   `location_1`, `location_2`, etc. Each must be a numeric vector
#'   of the same length.
#' @param value Numeric vector of measurement values (e.g., absorbance,
#'   intensity, signal). Must have the same length as location vectors.
#' @param dim_names Optional character vector of semantic dimension names
#'   (e.g., `c("wavelength", "retention_time")`).
#' @param dim_units Optional character vector of dimension units
#'   (e.g., `c("nm", "min")`).
#'
#' @return A tibble with class `measure_nd_tbl` containing `location_1`,
#'   `location_2`, ..., `location_n`, and `value` columns. Attributes
#'   include `ndim`, `dim_names`, `dim_units`, and `dim_order`.
#'
#' @details
#' Location arguments must name every dimension exactly once, from
#' `location_1` through `location_n`. Argument order is canonicalized; point
#' order and numeric storage are retained. Coordinates and values must be
#' plain one-dimensional integer or double vectors of equal length.
#'
#' Dimension names and units are `NULL` or unclassed character vectors with
#' one entry per dimension. Use `NA_character_` for unknown metadata. Known
#' names must be unique and nonblank; known units must be nonblank and may
#' repeat. Names and units are declarations, with no inference or conversion.
#' Inspection uses exact attribute names; similarly prefixed backup attributes
#' do not supply missing dimension metadata.
#'
#' Construction checks structure, not analytical or physical validity.
#' Sparse grids, repeated coordinate tuples, missing values, and nonfinite
#' numeric payloads remain representable. In particular, construction does
#' not certify that a grid is regular or suitable for a given calculation.
#'
#' @seealso [new_measure_nd_list()] for creating collections of nD measurements,
#'   [is_measure_nd_tbl()] for checking object class, [measure_ndim()] for
#'   getting dimensionality.
#'
#' @examples
#' # Create a 2D measurement (e.g., LC-UV: retention time x wavelength)
#' meas_2d <- new_measure_nd_tbl(
#'   location_1 = rep(seq(0, 10, length.out = 5), each = 3),
#'   location_2 = rep(c(254, 280, 320), times = 5),
#'   value = rnorm(15),
#'   dim_names = c("retention_time", "wavelength"),
#'   dim_units = c("min", "nm")
#' )
#' meas_2d
#'
#' @export
new_measure_nd_tbl <- function(
  ...,
  value = double(),
  dim_names = NULL,
  dim_units = NULL
) {
  dots <- rlang::list2(...)

  # Extract location vectors from dots
  loc_names <- names(dots)
  if (is.null(loc_names) || anyNA(loc_names) || !all(nzchar(loc_names))) {
    cli::cli_abort(
      "All location arguments must be named (e.g., {.code location_1 = ...})."
    )
  }

  # Validate location naming pattern
  loc_pattern <- "^location_[0-9]+$"
  invalid_names <- loc_names[!grepl(loc_pattern, loc_names)]
  if (length(invalid_names) > 0) {
    cli::cli_abort(
      "Location arguments must be named {.code location_1}, {.code location_2}, etc.
       Invalid names: {.val {invalid_names}}."
    )
  }

  # Determine ndim and validate
  ndim <- length(dots)
  if (ndim < 2) {
    cli::cli_abort(
      "At least 2 location dimensions are required for {.fn new_measure_nd_tbl}.
       Use {.fn new_measure_tbl} for 1D data."
    )
  }

  # Names may be supplied in any order, but the suffixes must form exactly
  # the canonical sequence. Comparing strings avoids integer overflow.
  expected_loc_names <- paste0("location_", seq_len(ndim))
  if (
    anyDuplicated(loc_names) > 0L || !setequal(loc_names, expected_loc_names)
  ) {
    cli::cli_abort(
      "Location argument suffixes must be unique and exactly 1 through {ndim}."
    )
  }
  dots <- dots[match(expected_loc_names, loc_names)]
  loc_names <- expected_loc_names

  # Coordinates and values are numeric payloads, not analytical assessments.
  for (nm in loc_names) {
    .nd_check_numeric_vector(dots[[nm]], nm)
  }
  .nd_check_numeric_vector(value, "value")

  # Validate all vectors have the same length
  vector_lengths <- c(lengths(dots), length(value))
  if (length(unique(vector_lengths)) != 1) {
    len_str <- paste(
      c(loc_names, "value"),
      "=",
      vector_lengths,
      collapse = ", "
    )
    cli::cli_abort(
      "All location and value vectors must have the same length.
       Got: {len_str}."
    )
  }

  .nd_check_dim_metadata(dim_names, "dim_names", ndim, unique = TRUE)
  .nd_check_dim_metadata(dim_units, "dim_units", ndim)

  # Build the tibble
  data <- c(dots, list(value = value))
  x <- tibble::new_tibble(
    data,
    nrow = length(value),
    class = c("measure_nd_tbl", "measure_tbl"),
    ndim = ndim,
    dim_names = dim_names,
    dim_units = dim_units,
    dim_order = seq_len(ndim)
  )

  .nd_validate_tbl(x)
  x
}


#' Coerce to n-dimensional measure tibble
#'
#' Converts a data frame with location_* and value columns to a measure_nd_tbl.
#'
#' @param x A data frame with `location_1`, `location_2`, ..., and `value`
#'   columns.
#' @param dim_names Optional character vector of semantic dimension names.
#' @param dim_units Optional character vector of dimension units.
#'
#' @return A tibble with class `measure_nd_tbl`.
#' @noRd
as_measure_nd_tbl <- function(x, dim_names = NULL, dim_units = NULL) {
  if (is_measure_nd_tbl(x)) {
    return(x)
  }

  if (!is.data.frame(x)) {
    cli::cli_abort(
      "{.arg x} must be a data frame, not {.obj_type_friendly {x}}."
    )
  }

  # Find location columns
  loc_cols <- grepv("^location_[0-9]+$", names(x))
  if (length(loc_cols) < 2) {
    cli::cli_abort(
      "{.arg x} must have at least 2 location columns ({.code location_1}, {.code location_2}, ...).
       Found: {.val {loc_cols}}."
    )
  }

  if (!"value" %in% names(x)) {
    cli::cli_abort("{.arg x} must have a {.code value} column.")
  }

  # Extract data in correct order
  dim_nums <- as.integer(sub("location_", "", loc_cols, fixed = TRUE))
  sorted_idx <- order(dim_nums)
  loc_cols <- loc_cols[sorted_idx]

  # Build args for new_measure_nd_tbl
  args <- stats::setNames(lapply(loc_cols, function(col) x[[col]]), loc_cols)
  args$value <- x[["value"]]
  args$dim_names <- dim_names %||% attr(x, "dim_names", exact = TRUE)
  args$dim_units <- dim_units %||% attr(x, "dim_units", exact = TRUE)

  do.call(new_measure_nd_tbl, args)
}


#' Test if object is an n-dimensional measure tibble
#'
#' @param x Object to test.
#'
#' @return Logical indicating if `x` inherits from `measure_nd_tbl`.
#'
#' @examples
#' # Create a 2D measure tibble
#' mt <- new_measure_nd_tbl(
#'   location_1 = 1:10,
#'   location_2 = rep(1:2, each = 5),
#'   value = rnorm(10)
#' )
#' is_measure_nd_tbl(mt)  # TRUE
#'
#' # Regular tibbles are not measure_nd_tbl
#' is_measure_nd_tbl(tibble::tibble(x = 1:5))  # FALSE
#'
#' @export
is_measure_nd_tbl <- function(x) {
  inherits(x, "measure_nd_tbl")
}


#' @rdname vctrs-methods
#' @export
print.measure_nd_tbl <- function(x, ..., n = NULL, width = NULL) {
  NextMethod()
}


#' @exportS3Method pillar::tbl_sum
tbl_sum.measure_nd_tbl <- function(x, ...) {
  ndim <- attr(x, "ndim", exact = TRUE) %||% 2L
  dim_names <- attr(x, "dim_names", exact = TRUE)
  dim_str <- if (!is.null(dim_names)) {
    paste(dim_names, collapse = " x ")
  } else {
    paste0(ndim, "D")
  }
  c(
    "A measure_nd_tbl" = paste0(nrow(x), " x ", ncol(x)),
    "Dimensions" = dim_str
  )
}


#' @rdname vctrs-methods
#' @exportS3Method vctrs::vec_ptype_abbr
vec_ptype_abbr.measure_nd_tbl <- function(x, ...) {
  ndim <- attr(x, "ndim", exact = TRUE) %||% 2L
  paste0("msr", ndim, "d")
}


.is_valid_measure_nd_tbl_df <- function(x, ndim) {
  if (
    !is.data.frame(x) ||
      !is.numeric(ndim) ||
      length(ndim) != 1L ||
      !is.finite(ndim) ||
      ndim < 2L ||
      ndim != trunc(ndim) ||
      ndim >= ncol(x)
  ) {
    return(FALSE)
  }
  expected_cols <- c(paste0("location_", seq_len(as.integer(ndim))), "value")
  if (!all(expected_cols %in% names(x))) {
    return(FALSE)
  }
  all(vapply(expected_cols, function(col) is.numeric(x[[col]]), logical(1)))
}

.same_nd_tbl_attrs <- function(x, y) {
  identical(attr(x, "ndim", exact = TRUE), attr(y, "ndim", exact = TRUE)) &&
    identical(
      attr(x, "dim_names", exact = TRUE),
      attr(y, "dim_names", exact = TRUE)
    ) &&
    identical(
      attr(x, "dim_units", exact = TRUE),
      attr(y, "dim_units", exact = TRUE)
    ) &&
    identical(
      attr(x, "dim_order", exact = TRUE),
      attr(y, "dim_order", exact = TRUE)
    )
}

#' @exportS3Method vctrs::vec_restore
vec_restore.measure_nd_tbl <- function(x, to, ...) {
  ndim <- attr(to, "ndim", exact = TRUE)
  same_schema <- identical(names(x), names(to)) &&
    identical(
      vapply(x, typeof, character(1)),
      vapply(to, typeof, character(1))
    )
  if (same_schema || .is_valid_measure_nd_tbl_df(x, ndim)) {
    out <- tibble::new_tibble(
      x,
      nrow = nrow(x),
      class = c("measure_nd_tbl", "measure_tbl"),
      ndim = ndim,
      dim_names = attr(to, "dim_names", exact = TRUE),
      dim_units = attr(to, "dim_units", exact = TRUE),
      dim_order = attr(to, "dim_order", exact = TRUE)
    )
    .measure_preserve_annotations(out, to)
  } else {
    tibble::new_tibble(x, nrow = nrow(x))
  }
}

#' @exportS3Method dplyr::dplyr_reconstruct
dplyr_reconstruct.measure_nd_tbl <- function(data, template) {
  ndim <- attr(template, "ndim", exact = TRUE)
  if (.is_valid_measure_nd_tbl_df(data, ndim)) {
    out <- tibble::new_tibble(
      data,
      nrow = nrow(data),
      class = c("measure_nd_tbl", "measure_tbl"),
      ndim = ndim,
      dim_names = attr(template, "dim_names", exact = TRUE),
      dim_units = attr(template, "dim_units", exact = TRUE),
      dim_order = attr(template, "dim_order", exact = TRUE)
    )
    .measure_preserve_annotations(out, template)
  } else {
    tibble::new_tibble(data, nrow = nrow(data))
  }
}

#' @export
`[.measure_nd_tbl` <- function(x, i, j, drop = FALSE) {
  out <- NextMethod()
  if (is.data.frame(out)) {
    dplyr_reconstruct.measure_nd_tbl(out, x)
  } else {
    out
  }
}

#' @exportS3Method vctrs::vec_ptype2
vec_ptype2.measure_nd_tbl.measure_nd_tbl <- function(
  x,
  y,
  ...,
  x_arg = "",
  y_arg = ""
) {
  if (!.same_nd_tbl_attrs(x, y)) {
    vctrs::stop_incompatible_type(
      x,
      y,
      x_arg = x_arg,
      y_arg = y_arg,
      details = "n-dimensional measurements have incompatible dimension metadata."
    )
  }
  vctrs::vec_restore(vctrs::df_ptype2(x, y, ...), x)
}

#' @exportS3Method vctrs::vec_ptype2
vec_ptype2.measure_nd_tbl.tbl_df <- function(x, y, ...) {
  vctrs::tib_ptype2(x, y, ...)
}

#' @exportS3Method vctrs::vec_ptype2
vec_ptype2.tbl_df.measure_nd_tbl <- function(x, y, ...) {
  vctrs::tib_ptype2(x, y, ...)
}

#' @exportS3Method vctrs::vec_ptype2
vec_ptype2.measure_nd_tbl.data.frame <- function(x, y, ...) {
  vctrs::tib_ptype2(x, y, ...)
}

#' @exportS3Method vctrs::vec_ptype2
vec_ptype2.data.frame.measure_nd_tbl <- function(x, y, ...) {
  vctrs::tib_ptype2(x, y, ...)
}

#' @exportS3Method vctrs::vec_cast
vec_cast.measure_nd_tbl.measure_nd_tbl <- function(
  x,
  to,
  ...,
  x_arg = "",
  to_arg = ""
) {
  if (!.same_nd_tbl_attrs(x, to)) {
    vctrs::stop_incompatible_cast(
      x,
      to,
      x_arg = x_arg,
      to_arg = to_arg,
      details = "n-dimensional measurements have incompatible dimension metadata."
    )
  }
  vctrs::vec_restore(vctrs::df_cast(x, to, ...), to)
}

#' @exportS3Method vctrs::vec_cast
vec_cast.measure_nd_tbl.tbl_df <- function(
  x,
  to,
  ...,
  x_arg = "",
  to_arg = ""
) {
  ndim <- attr(to, "ndim", exact = TRUE)
  if (!.is_valid_measure_nd_tbl_df(x, ndim)) {
    vctrs::stop_incompatible_cast(
      x,
      to,
      x_arg = x_arg,
      to_arg = to_arg,
      details = paste0(
        "Input must have numeric `location_1`..`location_",
        ndim,
        "` and `value` columns."
      )
    )
  }
  vctrs::vec_restore(vctrs::df_cast(x, to, ...), to)
}

#' @exportS3Method vctrs::vec_cast
vec_cast.measure_nd_tbl.data.frame <- function(
  x,
  to,
  ...,
  x_arg = "",
  to_arg = ""
) {
  vec_cast.measure_nd_tbl.tbl_df(x, to, ..., x_arg = x_arg, to_arg = to_arg)
}

#' @exportS3Method vctrs::vec_cast
vec_cast.tbl_df.measure_nd_tbl <- function(x, to, ...) {
  vctrs::tib_cast(x, to, ...)
}

#' @exportS3Method vctrs::vec_cast
vec_cast.data.frame.measure_nd_tbl <- function(x, to, ...) {
  vctrs::df_cast(x, to, ...)
}


# ------------------------------------------------------------------------------
# measure_nd_list: List of n-dimensional measurements (column type)
# ------------------------------------------------------------------------------

#' Create a new n-dimensional measure list
#'
#' Constructor for creating a collection of n-dimensional measurements
#' suitable for use as a list column in a data frame. Each element should be
#' a `measure_nd_tbl` or tibble with `location_*` and `value` columns.
#'
#' @param x A list of `measure_nd_tbl` objects or tibbles with `location_*`
#'   and `value` columns.
#'
#' @return A list with class `measure_nd_list`.
#'
#' @seealso [new_measure_nd_tbl()] for creating individual nD measurements,
#'   [is_measure_nd_list()] for checking object class.
#'
#' @examples
#' # Create individual 2D measurements
#' meas1 <- new_measure_nd_tbl(
#'   location_1 = rep(1:5, each = 3),
#'   location_2 = rep(1:3, times = 5),
#'   value = rnorm(15)
#' )
#' meas2 <- new_measure_nd_tbl(
#'   location_1 = rep(1:5, each = 3),
#'   location_2 = rep(1:3, times = 5),
#'   value = rnorm(15)
#' )
#'
#' # Combine into a measure_nd_list
#' meas_list <- new_measure_nd_list(list(meas1, meas2))
#' meas_list
#'
#' @export
new_measure_nd_list <- function(x = list()) {
  if (!is.list(x)) {
    cli::cli_abort("{.arg x} must be a list, not {.obj_type_friendly {x}}.")
  }

  if (length(x) == 0) {
    # Empty list - create with default 2D prototype
    return(vctrs::new_list_of(
      list(),
      ptype = new_measure_nd_tbl(
        location_1 = double(),
        location_2 = double(),
        value = double()
      ),
      class = c("measure_nd_list", "measure_list")
    ))
  }

  # Coerce each element to measure_nd_tbl if it isn't already
  x <- lapply(x, function(el) {
    if (is_measure_nd_tbl(el)) {
      el
    } else if (is.data.frame(el)) {
      as_measure_nd_tbl(el)
    } else {
      cli::cli_abort(
        "Each element of measure_nd_list must be a data frame,
        not {.obj_type_friendly {el}}."
      )
    }
  })

  .nd_validate_list(x)

  # All elements now have validated, consistent dimensionality.
  ndims <- vapply(x, function(el) attr(el, "ndim", exact = TRUE), integer(1))

  # Use a canonical nD prototype for vctrs list-column behavior
  prototype_args <- stats::setNames(
    rep(list(double()), ndims[1]),
    paste0("location_", seq_len(ndims[1]))
  )
  prototype_args$value <- double()
  ptype <- do.call(new_measure_nd_tbl, prototype_args)

  # Use vctrs for proper list-column behavior
  x <- vctrs::new_list_of(
    x,
    ptype = ptype,
    class = c("measure_nd_list", "measure_list")
  )

  x
}

.measure_nd_list_ptype <- function(x) {
  ptype <- attr(x, "ptype", exact = TRUE)
  if (is.null(ptype)) {
    cli::cli_abort(
      "An empty {.cls measure_nd_list} must have a valid {.field ptype}."
    )
  }

  .nd_validate_tbl(ptype, arg = "x ptype")
  if (nrow(ptype) != 0L) {
    cli::cli_abort("The {.field ptype} of {.arg x} must have zero rows.")
  }

  if (length(x) > 0L) {
    .nd_validate_list(x)
    ndims <- vapply(x, function(el) attr(el, "ndim", exact = TRUE), integer(1))
    if (any(ndims != attr(ptype, "ndim", exact = TRUE))) {
      cli::cli_abort(
        "The {.field ptype} of {.arg x} must match its element dimensionality."
      )
    }
  }

  ptype
}


#' Test if object is an n-dimensional measure list
#'
#' @param x Object to test.
#'
#' @return Logical indicating if `x` inherits from `measure_nd_list`.
#'
#' @examples
#' # Create and test a measure_nd_list
#' meas1 <- new_measure_nd_tbl(
#'   location_1 = 1:5,
#'   location_2 = rep(1, 5),
#'   value = rnorm(5)
#' )
#' ml <- new_measure_nd_list(list(meas1))
#' is_measure_nd_list(ml)  # TRUE
#'
#' @export
is_measure_nd_list <- function(x) {
  inherits(x, "measure_nd_list")
}


#' @rdname vctrs-methods
#' @export
print.measure_nd_list <- function(x, ...) {
  n <- length(x)
  ndim <- measure_ndim(x)

  cat(
    "A measure_nd_list with",
    n,
    if (n == 1) "measurement" else "measurements",
    paste0("(", ndim, "D)\n")
  )

  if (n > 0) {
    sizes <- vapply(x, nrow, integer(1))
    cat("Sizes: ")
    if (n <= 6) {
      cat(paste(sizes, collapse = ", "))
    } else {
      cat(
        paste(utils::head(sizes, 3), collapse = ", "),
        ", ... ,",
        paste(utils::tail(sizes, 2), collapse = ", ")
      )
    }
    cat(" (", min(sizes), "-", max(sizes), " points)\n", sep = "")
  }

  invisible(x)
}


#' @rdname vctrs-methods
#' @exportS3Method vctrs::vec_ptype_abbr
vec_ptype_abbr.measure_nd_list <- function(x, ...) {
  if (length(x) > 0) {
    ndim <- attr(x[[1]], "ndim", exact = TRUE) %||% 2L
    paste0("meas", ndim, "d")
  } else {
    "measnd"
  }
}


#' @rdname vctrs-methods
#' @exportS3Method vctrs::vec_ptype_full
vec_ptype_full.measure_nd_list <- function(x, ...) {
  "measure_nd_list"
}


#' @rdname vctrs-methods
#' @export
format.measure_nd_list <- function(x, ...) {
  if (length(x) == 0) {
    return(character())
  }
  sizes <- vapply(x, nrow, integer(1))
  ndim <- if (length(x) > 0) attr(x[[1]], "ndim", exact = TRUE) %||% 2L else 2L
  paste0("<meas", ndim, "d [", sizes, "]>")
}


#' @rdname vctrs-methods
#' @exportS3Method pillar::obj_print_data
obj_print_data.measure_nd_list <- function(x, ...) {
  if (length(x) == 0) {
    return()
  }
  cat(format(x), sep = "\n")
  invisible(x)
}


#' @exportS3Method vctrs::vec_restore
vec_restore.measure_nd_list <- function(x, to, ...) {
  out <- vctrs::new_list_of(
    unclass(x),
    ptype = .measure_nd_list_ptype(to),
    class = c("measure_nd_list", "measure_list")
  )
  .measure_preserve_annotations(out, to)
}

#' @exportS3Method vctrs::vec_ptype2
vec_ptype2.measure_nd_list.measure_nd_list <- function(
  x,
  y,
  ...,
  x_arg = "",
  y_arg = ""
) {
  px <- .measure_nd_list_ptype(x)
  py <- .measure_nd_list_ptype(y)
  if (!.same_nd_tbl_attrs(px, py)) {
    vctrs::stop_incompatible_type(
      x,
      y,
      x_arg = x_arg,
      y_arg = y_arg,
      details = "n-dimensional measure columns have incompatible dimension metadata."
    )
  }
  vctrs::new_list_of(
    list(),
    ptype = px,
    class = c("measure_nd_list", "measure_list")
  )
}

#' @exportS3Method vctrs::vec_cast
vec_cast.measure_nd_list.measure_nd_list <- function(
  x,
  to,
  ...,
  x_arg = "",
  to_arg = ""
) {
  px <- .measure_nd_list_ptype(x)
  pt <- .measure_nd_list_ptype(to)
  if (!.same_nd_tbl_attrs(px, pt)) {
    vctrs::stop_incompatible_cast(
      x,
      to,
      x_arg = x_arg,
      to_arg = to_arg,
      details = "n-dimensional measure columns have incompatible dimension metadata."
    )
  }
  x
}

#' @exportS3Method vctrs::vec_cast
vec_cast.measure_nd_list.list <- function(
  x,
  to,
  ...,
  x_arg = "",
  to_arg = ""
) {
  pt <- .measure_nd_list_ptype(to)
  if (length(x) == 0L) {
    return(vctrs::new_list_of(
      list(),
      ptype = pt,
      class = c("measure_nd_list", "measure_list")
    ))
  }

  out <- tryCatch(
    new_measure_nd_list(x),
    error = function(cnd) {
      vctrs::stop_incompatible_cast(
        x,
        to,
        x_arg = x_arg,
        to_arg = to_arg,
        details = conditionMessage(cnd)
      )
    }
  )

  if (!.same_nd_tbl_attrs(.measure_nd_list_ptype(out), pt)) {
    vctrs::stop_incompatible_cast(
      x,
      to,
      x_arg = x_arg,
      to_arg = to_arg,
      details = "List elements do not match target n-dimensional measurement metadata."
    )
  }

  out
}

#' @exportS3Method vctrs::vec_cast
vec_cast.list.measure_nd_list <- function(x, to, ...) {
  vctrs::vec_data(x)
}


# Subsetting should preserve class
#' @rdname vctrs-methods
#' @param i Locations of elements to keep, using [vctrs::vec_slice()] index
#'   semantics.
#' @param drop Ignored because `measure_nd_list` is always one-dimensional.
#' @export
`[.measure_nd_list` <- function(x, i, ..., drop = FALSE) {
  rlang::check_dots_empty()
  if (...length() > 0L) {
    cli::cli_abort(
      "Additional or missing subscripts are not supported for {.cls measure_nd_list}."
    )
  }

  elements <- unclass(x)
  out <- if (missing(i)) elements[] else vctrs::vec_slice(elements, i)

  if (length(out) == 0L) {
    return(.measure_preserve_annotations(
      vctrs::new_list_of(
        out,
        ptype = .measure_nd_list_ptype(x),
        class = c("measure_nd_list", "measure_list")
      ),
      x
    ))
  }

  .measure_preserve_annotations(new_measure_nd_list(out), x)
}


#' @rdname vctrs-methods
#' @export
`[[.measure_nd_list` <- function(x, i, ...) {
  # Single element extraction returns the measure_nd_tbl
  NextMethod()
}


# Concatenation should preserve class
#' @rdname vctrs-methods
#' @export
c.measure_nd_list <- function(...) {
  dots <- list(...)
  all_elements <- unlist(lapply(dots, unclass), recursive = FALSE)
  new_measure_nd_list(all_elements)
}


# ------------------------------------------------------------------------------
# Dimension metadata accessors
# ------------------------------------------------------------------------------

#' Get the number of dimensions of a measurement
#'
#' Returns the dimensionality of a measurement object. For 1D measurements
#' (`measure_tbl`), returns 1. For n-dimensional measurements
#' (`measure_nd_tbl`), returns the number of location dimensions.
#'
#' @param x A `measure_tbl`, `measure_nd_tbl`, `measure_list`, or
#'   `measure_nd_list` object.
#'
#' @return Integer indicating the number of dimensions.
#'
#' @examples
#' # 1D measurement
#' m1d <- new_measure_tbl(location = 1:10, value = rnorm(10))
#' measure_ndim(m1d)  # 1
#'
#' # 2D measurement
#' m2d <- new_measure_nd_tbl(
#'   location_1 = rep(1:5, each = 3),
#'   location_2 = rep(1:3, times = 5),
#'   value = rnorm(15)
#' )
#' measure_ndim(m2d)  # 2
#'
#' @export
measure_ndim <- function(x) {
  UseMethod("measure_ndim")
}


#' @export
measure_ndim.measure_nd_tbl <- function(x) {
  attr(x, "ndim", exact = TRUE) %||% 2L
}


#' @export
measure_ndim.measure_nd_list <- function(x) {
  if (length(x) == 0) {
    return(attr(.measure_nd_list_ptype(x), "ndim", exact = TRUE))
  }
  attr(x[[1]], "ndim", exact = TRUE) %||% 2L
}


#' @export
measure_ndim.measure_tbl <- function(x) {
  1L
}


#' @export
measure_ndim.measure_list <- function(x) {
  # Check if it's actually an nD list
  if (is_measure_nd_list(x)) {
    return(measure_ndim.measure_nd_list(x))
  }
  1L
}


#' @export
measure_ndim.default <- function(x) {
  cli::cli_abort(
    "{.arg x} must be a measure object, not {.obj_type_friendly {x}}."
  )
}


#' Get dimension names of an n-dimensional measurement
#'
#' Returns the semantic names for each dimension (e.g., "wavelength",
#' "retention_time").
#'
#' @param x A `measure_nd_tbl` or `measure_nd_list` object.
#'
#' @return Character vector of dimension names, or `NULL` if not set.
#'
#' @examples
#' m2d <- new_measure_nd_tbl(
#'   location_1 = 1:10,
#'   location_2 = rep(1:2, each = 5),
#'   value = rnorm(10),
#'   dim_names = c("retention_time", "wavelength")
#' )
#' measure_dim_names(m2d)
#'
#' @export
measure_dim_names <- function(x) {
  UseMethod("measure_dim_names")
}


#' @export
measure_dim_names.measure_nd_tbl <- function(x) {
  attr(x, "dim_names", exact = TRUE)
}


#' @export
measure_dim_names.measure_nd_list <- function(x) {
  if (length(x) == 0) {
    return(NULL)
  }
  attr(x[[1]], "dim_names", exact = TRUE)
}


#' @export
measure_dim_names.default <- function(x) {
  NULL
}


#' Get dimension units of an n-dimensional measurement
#'
#' Returns the units for each dimension (e.g., "nm", "min").
#'
#' @param x A `measure_nd_tbl` or `measure_nd_list` object.
#'
#' @return Character vector of dimension units, or `NULL` if not set.
#'
#' @examples
#' m2d <- new_measure_nd_tbl(
#'   location_1 = 1:10,
#'   location_2 = rep(1:2, each = 5),
#'   value = rnorm(10),
#'   dim_units = c("min", "nm")
#' )
#' measure_dim_units(m2d)
#'
#' @export
measure_dim_units <- function(x) {
  UseMethod("measure_dim_units")
}


#' @export
measure_dim_units.measure_nd_tbl <- function(x) {
  attr(x, "dim_units", exact = TRUE)
}


#' @export
measure_dim_units.measure_nd_list <- function(x) {
  if (length(x) == 0) {
    return(NULL)
  }
  attr(x[[1]], "dim_units", exact = TRUE)
}


#' @export
measure_dim_units.default <- function(x) {
  NULL
}
