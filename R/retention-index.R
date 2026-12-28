# ==============================================================================
# Gas Chromatography Retention Index (Kovats & Van den Dool-Kratz)
#
# - measure_retention_index(): computes isothermal (Kovats, logarithmic) or
#   temperature-programmed (Van den Dool-Kratz, linear) retention indices from
#   a homologous standard ladder (typically n-alkanes C_n)
# - step_measure_retention_index(): recipe step annotating `.peaks` with
#   retention_index, bracketed status, and flanking standard indices
# ==============================================================================

#' Calculate Chromatographic Retention Indices (Kovats & Van den Dool-Kratz)
#'
#' Converts retention times to retention indices using a homologous standard
#' ladder (most commonly n-alkanes). Supports both isothermal logarithmic
#' **Kovats** retention indices and temperature-programmed linear **Van den
#' Dool-Kratz** retention indices.
#'
#' @param retention Numeric vector of analyte retention times.
#' @param standards A data frame of reference standards with required column
#'   `location` (strictly increasing finite retention times) and either
#'   `carbon` (carbon number \eqn{n}, converted to index \eqn{100 n}) or
#'   `index` (explicit retention index values, strictly increasing).
#' @param method Retention index law:
#'   - `"linear"` (default): Van den Dool-Kratz linear temperature-programmed
#'     retention index:
#'     \deqn{I = I_n + (I_N - I_n) \frac{t_R - t_{R,n}}{t_{R,N} - t_{R,n}}}
#'   - `"kovats"`: Isothermal Kovats logarithmic retention index using adjusted
#'     retention times \eqn{t'_R = t_R - t_0}:
#'     \deqn{I = I_n + (I_N - I_n) \frac{\ln(t_R - t_0) - \ln(t_{R,n} - t_0)}{\ln(t_{R,N} - t_0) - \ln(t_{R,n} - t_0)}}
#' @param dead_time Non-negative column dead time (\eqn{t_0}) in the same units
#'   as `retention` and `standards$location`. Used when `method = "kovats"`
#'   (default `0`, assuming pre-adjusted retention times if not supplied). All
#'   standard and analyte retention times must exceed `dead_time` for Kovats
#'   indices.
#' @param extrapolate How to handle retention times outside the standard ladder:
#'   - `"none"` (default): return `NA_real_` outside the ladder range.
#'   - `"warn"`: extrapolate linearly from the nearest standard pair and warn.
#'   - `"linear"`: extrapolate silently from the nearest standard pair.
#'
#' @return An S3 tibble of class `measure_retention_index` with columns:
#' - `location`: input retention time
#' - `retention_index`: computed retention index (`NA_real_` if unbracketed and
#'   `extrapolate = "none"` or invalid for Kovats)
#' - `bracketed`: logical indicating whether `location` lies within the range
#'   of `standards$location`
#' - `lower_index`, `upper_index`: flanking standard retention indices used
#'
#' @references
#' Kovats, E. (1958). Gas-chromatographische Charakterisierung organischer
#' Verbindungen. *Helvetica Chimica Acta*, 41(7), 1915-1932.
#'
#' Van den Dool, H., & Kratz, P. D. (1963). A generalization of the retention
#' index system including linear temperature programmed gas-liquid partition
#' chromatography. *Journal of Chromatography A*, 11, 463-471.
#'
#' @family chromatography-method
#' @seealso [step_measure_retention_index()]
#' @export
#'
#' @examples
#' # Illustrative temperature-programmed n-alkane ladder (C8-C16) and three
#' # analyte retention times (min); the last analyte (16.0 min) elutes past C16
#' # and is therefore flagged as unbracketed (NA) unless extrapolation is enabled.
#' alkanes <- data.frame(
#'   carbon = c(8, 10, 12, 14, 16),
#'   location = c(3.2, 5.8, 8.9, 12.1, 15.0)
#' )
#' analyte_rt <- c(4.5, 10.5, 16.0)
#' ri <- measure_retention_index(analyte_rt, standards = alkanes, method = "linear")
#'
#' # Inspect the alkane calibration ladder and where each analyte falls
#' plot(
#'   alkanes$location,
#'   alkanes$carbon * 100,
#'   type = "b",
#'   pch = 16,
#'   xlim = c(2.5, 16.5),
#'   ylim = c(750, 1700),
#'   xlab = "Retention time (min)",
#'   ylab = "Retention index (IU)",
#'   main = "Illustrative n-alkane ladder and Van den Dool-Kratz indices"
#' )
#' points(
#'   ri$location[ri$bracketed],
#'   ri$retention_index[ri$bracketed],
#'   pch = 17,
#'   col = "steelblue",
#'   cex = 1.3
#' )
#' abline(v = ri$location[!ri$bracketed], col = "firebrick", lty = 2)
#' legend(
#'   "topleft",
#'   legend = c("Illustrative n-alkane ladder", "Bracketed analytes", "Unbracketed analyte (NA)"),
#'   pch = c(16, 17, NA),
#'   lty = c(1, NA, 2),
#'   col = c("black", "steelblue", "firebrick"),
#'   cex = 0.85,
#'   y.intersp = 1.5,
#'   bty = "n"
#' )
measure_retention_index <- function(
  retention,
  standards,
  method = c("linear", "kovats"),
  dead_time = 0,
  extrapolate = c("none", "warn", "linear")
) {
  method <- rlang::arg_match(method)
  extrapolate <- rlang::arg_match(extrapolate)

  if (!is.numeric(retention)) {
    cli::cli_abort("{.arg retention} must be a numeric vector.")
  }
  std <- .validate_ri_standards(
    standards,
    method = method,
    dead_time = dead_time
  )

  std_loc <- std$location
  std_idx <- std$index
  n_std <- length(std_loc)

  transform_t <- function(t_val) {
    if (identical(method, "linear")) {
      t_val
    } else {
      ifelse(t_val > dead_time, log(t_val - dead_time), NA_real_)
    }
  }

  std_x <- transform_t(std_loc)
  n_ret <- length(retention)
  ri <- rep(NA_real_, n_ret)
  bracketed <- rep(FALSE, n_ret)
  lower_idx <- rep(NA_real_, n_ret)
  upper_idx <- rep(NA_real_, n_ret)

  extrapolated_count <- 0L
  for (i in seq_len(n_ret)) {
    ti <- retention[i]
    if (!is.finite(ti)) {
      next
    }
    xi <- transform_t(ti)
    if (!is.finite(xi)) {
      next
    }

    in_range <- ti >= std_loc[1L] && ti <= std_loc[n_std]
    bracketed[i] <- in_range

    if (!in_range && identical(extrapolate, "none")) {
      next
    }

    if (in_range) {
      # Exact match to a standard
      exact <- which(std_loc == ti)
      if (length(exact) > 0L) {
        j <- exact[1L]
        ri[i] <- std_idx[j]
        lower_idx[i] <- std_idx[j]
        upper_idx[i] <- std_idx[j]
        next
      }
      j <- findInterval(ti, std_loc, all.inside = TRUE)
    } else {
      extrapolated_count <- extrapolated_count + 1L
      j <- if (ti < std_loc[1L]) 1L else n_std - 1L
    }

    frac <- (xi - std_x[j]) / (std_x[j + 1L] - std_x[j])
    ri[i] <- std_idx[j] + frac * (std_idx[j + 1L] - std_idx[j])
    lower_idx[i] <- std_idx[j]
    upper_idx[i] <- std_idx[j + 1L]
  }

  if (extrapolated_count > 0L && identical(extrapolate, "warn")) {
    cli::cli_warn(
      "{extrapolated_count} retention time{?s} lie{?s/} outside the standard ladder [{std_loc[1L]}, {std_loc[n_std]}] and {?was/were} extrapolated."
    )
  }

  out <- tibble::tibble(
    location = as.numeric(retention),
    retention_index = ri,
    bracketed = bracketed,
    lower_index = lower_idx,
    upper_index = upper_idx
  )
  attr(out, "ri_method") <- method
  attr(out, "dead_time") <- dead_time
  class(out) <- c("measure_retention_index", class(out))
  out
}

#' @noRd
.validate_ri_standards <- function(standards, method, dead_time) {
  if (!is.data.frame(standards) || nrow(standards) < 2L) {
    cli::cli_abort(
      "{.arg standards} must be a data frame with at least 2 reference standards."
    )
  }
  if (!"location" %in% names(standards)) {
    cli::cli_abort("{.arg standards} must contain a {.field location} column.")
  }
  has_carbon <- "carbon" %in% names(standards)
  has_index <- "index" %in% names(standards)
  if (!has_carbon && !has_index) {
    cli::cli_abort(
      "{.arg standards} must contain either a {.field carbon} or {.field index} column."
    )
  }
  idx_col <- if (has_index) "index" else "carbon"
  raw_idx <- standards[[idx_col]]
  raw_loc <- standards$location
  if (is.factor(raw_idx) || !is.numeric(raw_idx)) {
    cli::cli_abort(
      "Standard column {.field {idx_col}} must be numeric (factors are not allowed)."
    )
  }
  if (is.factor(raw_loc) || !is.numeric(raw_loc)) {
    cli::cli_abort(
      "Standard column {.field location} must be numeric (factors are not allowed)."
    )
  }
  idx_vals <- if (has_index) {
    as.numeric(raw_idx)
  } else {
    100 * as.numeric(raw_idx)
  }
  loc_vals <- as.numeric(raw_loc)
  if (!all(is.finite(loc_vals)) || !all(is.finite(idx_vals))) {
    cli::cli_abort("All standard locations and indices must be finite numbers.")
  }
  ord <- order(loc_vals)
  loc_vals <- loc_vals[ord]
  idx_vals <- idx_vals[ord]
  if (any(diff(loc_vals) <= 0)) {
    cli::cli_abort("Standard locations must be strictly distinct.")
  }
  if (any(diff(idx_vals) <= 0)) {
    cli::cli_abort(
      "Standard retention indices must increase strictly with retention time."
    )
  }
  if (
    !is.numeric(dead_time) ||
      length(dead_time) != 1L ||
      !is.finite(dead_time) ||
      dead_time < 0
  ) {
    cli::cli_abort(
      "{.arg dead_time} must be a single non-negative finite number."
    )
  }
  if (identical(method, "kovats") && any(loc_vals <= dead_time)) {
    cli::cli_abort(
      "All standard retention times must strictly exceed {.arg dead_time} for Kovats indices."
    )
  }
  list(location = loc_vals, index = idx_vals)
}

#' Annotate Detected Peaks with Retention Indices
#'
#' `step_measure_retention_index()` creates a *specification* of a recipe step
#' that computes Kovats or Van den Dool-Kratz retention indices for every peak
#' in `.peaks` using a supplied standard ladder.
#'
#' @param recipe A recipe object.
#' @inheritParams measure_retention_index
#' @param peaks_col Name of the peaks list column. Default is `".peaks"`.
#' @param role Not used.
#' @param trained Logical indicating if the step has been trained.
#' @param skip Logical. Should the step be skipped when baking?
#' @param id Unique step identifier.
#'
#' @return An updated recipe with `retention_index` and `ri_bracketed` columns
#'   added to each peak table in `peaks_col`.
#'
#' @family peak-operations
#' @seealso [measure_retention_index()]
#' @export
step_measure_retention_index <- function(
  recipe,
  standards,
  method = c("linear", "kovats"),
  dead_time = 0,
  extrapolate = c("none", "warn", "linear"),
  peaks_col = ".peaks",
  role = NA,
  trained = FALSE,
  skip = FALSE,
  id = recipes::rand_id("measure_retention_index")
) {
  method <- rlang::arg_match(method)
  extrapolate <- rlang::arg_match(extrapolate)
  .validate_ri_standards(standards, method = method, dead_time = dead_time)

  recipes::add_step(
    recipe,
    step_measure_retention_index_new(
      standards = standards,
      method = method,
      dead_time = dead_time,
      extrapolate = extrapolate,
      peaks_col = peaks_col,
      role = role,
      trained = trained,
      skip = skip,
      id = id
    )
  )
}

step_measure_retention_index_new <- function(
  standards,
  method,
  dead_time,
  extrapolate,
  peaks_col,
  role,
  trained,
  skip,
  id
) {
  recipes::step(
    subclass = "measure_retention_index",
    standards = standards,
    method = method,
    dead_time = dead_time,
    extrapolate = extrapolate,
    peaks_col = peaks_col,
    role = role,
    trained = trained,
    skip = skip,
    id = id
  )
}

#' @export
prep.step_measure_retention_index <- function(x, training, info = NULL, ...) {
  if (!x$peaks_col %in% names(training)) {
    cli::cli_abort(
      "Column {.val {x$peaks_col}} not found. Run {.fn step_measure_peaks_detect} first."
    )
  }
  step_measure_retention_index_new(
    standards = x$standards,
    method = x$method,
    dead_time = x$dead_time,
    extrapolate = x$extrapolate,
    peaks_col = x$peaks_col,
    role = x$role,
    trained = TRUE,
    skip = x$skip,
    id = x$id
  )
}

#' @export
bake.step_measure_retention_index <- function(object, new_data, ...) {
  peaks_list <- lapply(new_data[[object$peaks_col]], function(pk) {
    if (nrow(pk) == 0L) {
      pk$retention_index <- numeric()
      pk$ri_bracketed <- logical()
      return(pk)
    }
    res <- measure_retention_index(
      retention = pk$location,
      standards = object$standards,
      method = object$method,
      dead_time = object$dead_time,
      extrapolate = object$extrapolate
    )
    pk$retention_index <- res$retention_index
    pk$ri_bracketed <- res$bracketed
    pk
  })
  new_data[[object$peaks_col]] <- new_peaks_list(peaks_list)
  tibble::as_tibble(new_data)
}

#' @export
print.step_measure_retention_index <- function(
  x,
  width = max(20, options()$width - 30),
  ...
) {
  title <- paste0("Retention index (", x$method, ") on ")
  print_measure_step(
    title,
    x,
    width,
    tr_obj = x$peaks_col,
    untr_obj = list(rlang::sym(x$peaks_col))
  )
}

#' @rdname tidy.recipe
#' @export
#' @keywords internal
tidy.step_measure_retention_index <- function(x, ...) {
  tibble::tibble(
    method = x$method,
    dead_time = x$dead_time,
    extrapolate = x$extrapolate,
    n_standards = nrow(x$standards),
    id = x$id
  )
}
