# ==============================================================================
# Chromatography Method Programs, Search Spaces & Feasibility Evaluation (#92)
#
# Represents isocratic and general piecewise-linear gradient programs in
# equivalent absolute-time and segment-duration forms, tracks pre/post/equilibration
# overheads and exact piecewise solvent consumption separately from analytical
# gradient runtime, validates programs against bounded method spaces with full
# violation diagnostics, and reproducibly samples feasible initial designs.
# ==============================================================================

#' Define an isocratic or piecewise-linear chromatography gradient program
#'
#' `measure_gradient_program()` constructs a validated chromatography method
#' program from either absolute-time knots (`time`) or segment durations
#' (`duration`), supporting general increasing, decreasing, hold, or
#' multi-solvent programs without imposing monotonic composition rules.
#'
#' Analytical gradient runtime, pre/post flush and equilibration overheads,
#' detector delay, total instrument occupancy time, and exact piecewise solvent
#' consumption per solvent channel are computed and stored separately.
#'
#' @param program A data frame specifying the analytical gradient table with:
#'   - Either a `time` column (absolute times starting at `0`, strictly
#'     increasing for linear ramps or non-decreasing when `allow_step = TRUE`)
#'     OR a `duration` column (with row 1 equal to `0` for the initial state
#'     and subsequent rows `> 0`, or `>= 0` when `allow_step = TRUE`). Supply
#'     exactly one of `time` or `duration`.
#'   - One or more solvent fraction columns (`solvent_cols`, defaulting to all
#'     columns other than `time`, `duration`, and `flow_rate`), each in `[0, 1]`
#'     and summing to `1` per row within `sum_tol`.
#'   - Optional per-knot `flow_rate` column (overrides scalar `flow_rate`).
#' @param flow_rate Positive finite scalar flow rate (in `flow_unit`) when
#'   `program` does not include a `flow_rate` column. Default `1.0`.
#' @param solvent_cols Optional character vector naming the solvent fraction
#'   columns in `program`. Defaults to all columns except `time`, `duration`,
#'   and `flow_rate`.
#' @param time_unit Single non-empty string declaring time units. Default `"min"`.
#' @param flow_unit Single non-empty string declaring flow-rate units. Default
#'   `"mL/min"`.
#' @param temperature Optional finite scalar column temperature.
#' @param temp_unit Single non-empty string declaring temperature units. Default
#'   `"C"`.
#' @param pre_flush_time Non-negative finite pre-acquisition flush/conditioning
#'   duration (in `time_unit`). Default `0`.
#' @param pre_flush_composition Optional named numeric solvent composition vector
#'   for pre-flush (defaults to initial gradient composition).
#' @param pre_flush_flow Optional positive flow rate for pre-flush (defaults to
#'   initial gradient flow rate).
#' @param post_flush_time Non-negative finite post-acquisition flush duration.
#'   Default `0`.
#' @param post_flush_composition Optional named numeric solvent composition
#'   vector for post-flush (defaults to final gradient composition).
#' @param post_flush_flow Optional positive flow rate for post-flush (defaults
#'   to final gradient flow rate).
#' @param equilibration_time Non-negative finite re-equilibration duration.
#'   Default `0`.
#' @param equilibration_composition Optional named numeric solvent composition
#'   vector for equilibration (defaults to initial gradient composition).
#' @param equilibration_flow Optional positive flow rate for equilibration
#'   (defaults to initial gradient flow rate).
#' @param detector_delay Non-negative finite detector/dwell delay time (in
#'   `time_unit`). Default `0`.
#' @param column_id Optional character column identifier.
#' @param detector_id Optional character detector identifier.
#' @param instrument_id Optional character instrument identifier.
#' @param method_id Optional character method identifier.
#' @param method_revision Non-empty string declaring the method revision.
#'   Default `"method-v1"`.
#' @param allow_step Logical; allow zero-duration instantaneous step transitions
#'   (repeated timestamps)? Default `FALSE`.
#' @param sum_tol Tolerance for checking solvent fraction row sums equal 1.
#'   Default `1e-6`.
#'
#' @return A `measure_gradient_program` S3 object with components:
#'   - `schedule`: Canonical tibble with `knot_id`, `time`, `duration`,
#'     `flow_rate`, and solvent fraction columns.
#'   - `overheads`: Tibble of `phase` (`"pre_flush"`, `"post_flush"`,
#'     `"equilibration"`), `duration`, `flow_rate`, and solvent fractions.
#'   - `resources`: Named list of exact `analytical_runtime`, `overhead_time`,
#'     `total_instrument_time`, `detector_delay`, `analytical_solvent`,
#'     `overhead_solvent`, `total_solvent`, `total_solvent_volume`,
#'     `max_gradient_slope`, and `is_isocratic`.
#'   - `metadata`: Declared units, `representation` (`"time"` or `"duration"`),
#'     `solvent_cols`, `temperature`, `column_id`, `detector_id`,
#'     `instrument_id`, `method_id`, and `method_revision`.
#'
#' @seealso [as_gradient_durations()], [as_gradient_times()],
#'   [measure_method_space()], [measure_method_feasibility()],
#'   [measure_separation_objectives()]
#'
#' @examples
#' grad <- measure_gradient_program(
#'   tibble::tibble(
#'     time = c(0, 2, 10, 12),
#'     A = c(0.95, 0.95, 0.20, 0.20),
#'     B = c(0.05, 0.05, 0.80, 0.80)
#'   ),
#'   flow_rate = 0.5,
#'   post_flush_time = 2,
#'   equilibration_time = 3
#' )
#' grad
#'
#' @export
measure_gradient_program <- function(
  program,
  flow_rate = 1.0,
  solvent_cols = NULL,
  time_unit = "min",
  flow_unit = "mL/min",
  temperature = NULL,
  temp_unit = "C",
  pre_flush_time = 0,
  pre_flush_composition = NULL,
  pre_flush_flow = NULL,
  post_flush_time = 0,
  post_flush_composition = NULL,
  post_flush_flow = NULL,
  equilibration_time = 0,
  equilibration_composition = NULL,
  equilibration_flow = NULL,
  detector_delay = 0,
  column_id = NULL,
  detector_id = NULL,
  instrument_id = NULL,
  method_id = NULL,
  method_revision = "method-v1",
  allow_step = FALSE,
  sum_tol = 1e-6
) {
  rlang::check_data_frame(program)
  if (nrow(program) < 2L) {
    cli::cli_abort(
      "{.arg program} must contain at least 2 rows (start and end points)."
    )
  }

  has_time <- "time" %in% names(program)
  has_dur <- "duration" %in% names(program)
  if (has_time && has_dur) {
    cli::cli_abort(
      "Supply either {.field time} or {.field duration} in {.arg program}, not both."
    )
  }
  if (!has_time && !has_dur) {
    cli::cli_abort(
      "{.arg program} must contain either a {.field time} or {.field duration} column."
    )
  }

  rlang::check_string(time_unit, allow_empty = FALSE)
  rlang::check_string(flow_unit, allow_empty = FALSE)
  rlang::check_string(temp_unit, allow_empty = FALSE)
  rlang::check_string(method_revision, allow_empty = FALSE)
  rlang::check_bool(allow_step)
  rlang::check_number_decimal(sum_tol, min = 0, allow_infinite = FALSE)
  rlang::check_number_decimal(
    temperature,
    allow_null = TRUE,
    allow_infinite = FALSE
  )
  rlang::check_number_decimal(
    pre_flush_time,
    min = 0,
    allow_infinite = FALSE
  )
  rlang::check_number_decimal(
    post_flush_time,
    min = 0,
    allow_infinite = FALSE
  )
  rlang::check_number_decimal(
    equilibration_time,
    min = 0,
    allow_infinite = FALSE
  )
  rlang::check_number_decimal(
    detector_delay,
    min = 0,
    allow_infinite = FALSE
  )

  # Resolve times and durations identically
  if (has_time) {
    representation <- "time"
    times <- program$time
    if (!is.numeric(times) || !all(is.finite(times))) {
      cli::cli_abort("{.field program$time} must contain finite numbers.")
    }
    times <- as.numeric(times)
    if (abs(times[[1L]]) > 1e-12) {
      cli::cli_abort(
        "{.field program$time} must start at 0 (got {times[[1L]]})."
      )
    }
    times[[1L]] <- 0
    durations <- c(0, diff(times))
  } else {
    representation <- "duration"
    durations <- program$duration
    if (!is.numeric(durations) || !all(is.finite(durations))) {
      cli::cli_abort("{.field program$duration} must contain finite numbers.")
    }
    durations <- as.numeric(durations)
    if (abs(durations[[1L]]) > 1e-12) {
      cli::cli_abort(
        "Row 1 of {.field program$duration} must be 0 (initial state; got {durations[[1L]]})."
      )
    }
    durations[[1L]] <- 0
    times <- cumsum(durations)
  }

  seg_durs <- durations[-1L]
  if (allow_step) {
    if (any(seg_durs < 0)) {
      cli::cli_abort("Segment durations must be non-negative.")
    }
  } else {
    if (any(seg_durs <= 0)) {
      cli::cli_abort(
        "Time points must be strictly increasing (segment durations > 0) unless {.code allow_step = TRUE}."
      )
    }
  }
  if (max(times) <= 0) {
    cli::cli_abort("Analytical gradient runtime must be strictly positive.")
  }

  # Resolve flow rate per knot
  if ("flow_rate" %in% names(program)) {
    flows <- program$flow_rate
    if (!is.numeric(flows) || !all(is.finite(flows)) || any(flows <= 0)) {
      cli::cli_abort(
        "{.field program$flow_rate} must contain finite positive numbers."
      )
    }
    flows <- as.numeric(flows)
  } else {
    rlang::check_number_decimal(flow_rate, allow_infinite = FALSE)
    if (flow_rate <= 0) {
      cli::cli_abort("{.arg flow_rate} must be positive and finite.")
    }
    flows <- rep(as.numeric(flow_rate), nrow(program))
  }

  # Resolve and validate solvent fraction columns
  reserved_cols <- c("time", "duration", "flow_rate")
  if (is.null(solvent_cols)) {
    solvent_cols <- setdiff(names(program), reserved_cols)
  }
  if (
    !is.character(solvent_cols) ||
      length(solvent_cols) == 0L ||
      anyNA(solvent_cols) ||
      !all(nzchar(trimws(solvent_cols)))
  ) {
    cli::cli_abort(
      "{.arg solvent_cols} must name at least one solvent fraction column."
    )
  }
  missing_solv <- setdiff(solvent_cols, names(program))
  if (length(missing_solv) > 0L) {
    cli::cli_abort(
      "Solvent column{?s} not found in {.arg program}: {.field {missing_solv}}."
    )
  }

  solv_mat <- matrix(0, nrow = nrow(program), ncol = length(solvent_cols))
  colnames(solv_mat) <- solvent_cols
  for (j in seq_along(solvent_cols)) {
    col_j <- program[[solvent_cols[[j]]]]
    if (!is.numeric(col_j) || !all(is.finite(col_j))) {
      cli::cli_abort(
        "Solvent column {.field {solvent_cols[[j]]}} must contain finite numbers."
      )
    }
    if (any(col_j < -sum_tol) || any(col_j > 1 + sum_tol)) {
      cli::cli_abort(
        "Solvent fractions in {.field {solvent_cols[[j]]}} must lie in [0, 1]."
      )
    }
    solv_mat[, j] <- as.numeric(col_j)
  }
  row_sums <- rowSums(solv_mat)
  bad_rows <- which(abs(row_sums - 1) > sum_tol)
  if (length(bad_rows) > 0L) {
    cli::cli_abort(
      "Solvent fractions must sum to 1 (tolerance {sum_tol}); failed at row{?s} {.val {bad_rows}}."
    )
  }

  # Canonical schedule tibble
  sched <- tibble::tibble(
    knot_id = seq_len(nrow(program)),
    time = times,
    duration = durations,
    flow_rate = flows
  )
  for (nm in solvent_cols) {
    sched[[nm]] <- solv_mat[, nm]
  }

  # Resolve overhead phases (pre_flush, post_flush, equilibration)
  init_comp <- stats::setNames(as.numeric(solv_mat[1L, ]), solvent_cols)
  final_comp <- stats::setNames(
    as.numeric(solv_mat[nrow(solv_mat), ]),
    solvent_cols
  )

  pre_comp <- .validate_overhead_composition(
    pre_flush_composition,
    default = init_comp,
    solvent_cols = solvent_cols,
    sum_tol = sum_tol,
    arg_name = "pre_flush_composition"
  )
  post_comp <- .validate_overhead_composition(
    post_flush_composition,
    default = final_comp,
    solvent_cols = solvent_cols,
    sum_tol = sum_tol,
    arg_name = "post_flush_composition"
  )
  eq_comp <- .validate_overhead_composition(
    equilibration_composition,
    default = init_comp,
    solvent_cols = solvent_cols,
    sum_tol = sum_tol,
    arg_name = "equilibration_composition"
  )

  pre_flow <- .validate_overhead_flow(
    pre_flush_flow,
    flows[[1L]],
    "pre_flush_flow"
  )
  post_flow <- .validate_overhead_flow(
    post_flush_flow,
    flows[[length(flows)]],
    "post_flush_flow"
  )
  eq_flow <- .validate_overhead_flow(
    equilibration_flow,
    flows[[1L]],
    "equilibration_flow"
  )

  overheads_tbl <- tibble::tibble(
    phase = c("pre_flush", "post_flush", "equilibration"),
    duration = c(
      as.numeric(pre_flush_time),
      as.numeric(post_flush_time),
      as.numeric(equilibration_time)
    ),
    flow_rate = c(pre_flow, post_flow, eq_flow)
  )
  for (nm in solvent_cols) {
    overheads_tbl[[nm]] <- c(pre_comp[[nm]], post_comp[[nm]], eq_comp[[nm]])
  }

  # Reconcile time_unit with flow_unit time denominator before integrating solvent use
  unit_conv <- .resolve_time_to_flow_scale(time_unit, flow_unit)
  time_to_flow_scale <- unit_conv$scale

  # Exact piecewise quadratic integral of f(t)*c(t) over each segment [t_k, t_{k+1}]
  n_seg <- nrow(sched) - 1L
  analytical_solvent <- stats::setNames(
    rep(0, length(solvent_cols)),
    solvent_cols
  )
  max_slope <- 0
  for (k in seq_len(n_seg)) {
    dt <- sched$duration[[k + 1L]]
    if (dt <= 0) {
      # Instantaneous step transition: zero solvent volume, but nonzero
      # composition jump represents an unbounded gradient slope.
      for (nm in solvent_cols) {
        c0 <- sched[[nm]][[k]]
        c1 <- sched[[nm]][[k + 1L]]
        if (abs(c1 - c0) > sum_tol) {
          max_slope <- Inf
        }
      }
      next
    }
    dt_flow <- dt * time_to_flow_scale
    f0 <- sched$flow_rate[[k]]
    f1 <- sched$flow_rate[[k + 1L]]
    for (nm in solvent_cols) {
      c0 <- sched[[nm]][[k]]
      c1 <- sched[[nm]][[k + 1L]]
      analytical_solvent[[nm]] <- analytical_solvent[[nm]] +
        (dt_flow / 6) * (2 * f0 * c0 + f0 * c1 + f1 * c0 + 2 * f1 * c1)
      slope <- abs(c1 - c0) / dt
      if (slope > max_slope) {
        max_slope <- slope
      }
    }
  }

  overhead_solvent <- stats::setNames(
    rep(0, length(solvent_cols)),
    solvent_cols
  )
  for (p_i in seq_len(nrow(overheads_tbl))) {
    dt <- overheads_tbl$duration[[p_i]]
    fl <- overheads_tbl$flow_rate[[p_i]]
    if (dt > 0) {
      dt_flow <- dt * time_to_flow_scale
      for (nm in solvent_cols) {
        overhead_solvent[[nm]] <- overhead_solvent[[nm]] +
          dt_flow * fl * overheads_tbl[[nm]][[p_i]]
      }
    }
  }

  total_solvent <- analytical_solvent + overhead_solvent
  analytical_runtime <- max(times)
  overhead_time <- sum(overheads_tbl$duration)
  total_instrument_time <- analytical_runtime + overhead_time

  is_isocratic <- all(vapply(
    solvent_cols,
    function(nm) max(abs(solv_mat[, nm] - solv_mat[1L, nm])) <= sum_tol,
    logical(1)
  ))

  resources <- list(
    analytical_runtime = analytical_runtime,
    overhead_time = overhead_time,
    total_instrument_time = total_instrument_time,
    detector_delay = as.numeric(detector_delay),
    analytical_solvent = analytical_solvent,
    overhead_solvent = overhead_solvent,
    total_solvent = total_solvent,
    total_solvent_volume = sum(total_solvent),
    max_gradient_slope = max_slope,
    is_isocratic = is_isocratic
  )

  metadata <- list(
    representation = representation,
    solvent_cols = solvent_cols,
    time_unit = time_unit,
    flow_unit = flow_unit,
    temperature = if (!is.null(temperature)) as.numeric(temperature) else NULL,
    temp_unit = temp_unit,
    column_id = column_id,
    detector_id = detector_id,
    instrument_id = instrument_id,
    method_id = method_id,
    method_revision = method_revision,
    allow_step = allow_step,
    sum_tol = sum_tol
  )

  structure(
    list(
      schedule = sched,
      overheads = overheads_tbl,
      resources = resources,
      metadata = metadata
    ),
    class = c("measure_gradient_program", "list")
  )
}

#' Convert a gradient program between absolute-time and segment-duration tables
#'
#' @param program A `measure_gradient_program` object from
#'   [measure_gradient_program()].
#'
#' @return A tibble in duration form (`as_gradient_durations()`) or absolute-time
#'   form (`as_gradient_times()`), suitable for lossless round-tripping back
#'   into [measure_gradient_program()].
#'
#' @seealso [measure_gradient_program()]
#' @export
as_gradient_durations <- function(program) {
  if (!is_measure_gradient_program(program)) {
    cli::cli_abort(
      "{.arg program} must be a {.cls measure_gradient_program} object."
    )
  }
  cols <- c("duration", "flow_rate", program$metadata$solvent_cols)
  program$schedule[cols]
}

#' @rdname as_gradient_durations
#' @export
as_gradient_times <- function(program) {
  if (!is_measure_gradient_program(program)) {
    cli::cli_abort(
      "{.arg program} must be a {.cls measure_gradient_program} object."
    )
  }
  cols <- c("time", "flow_rate", program$metadata$solvent_cols)
  program$schedule[cols]
}

#' Test whether an object is a gradient program
#'
#' @param x Object to test.
#'
#' @return `TRUE` if `x` inherits from `measure_gradient_program`; otherwise
#'   `FALSE`.
#'
#' @export
is_measure_gradient_program <- function(x) {
  inherits(x, "measure_gradient_program")
}

#' @rdname measure_gradient_program
#' @param x A `measure_gradient_program` object.
#' @param ... Additional arguments (unused).
#' @export
print.measure_gradient_program <- function(x, ...) {
  r <- x$resources
  m <- x$metadata
  kind <- if (isTRUE(r$is_isocratic)) "isocratic" else "piecewise_linear"
  cat("<measure_gradient_program>\n")
  cat(
    "  Kind: ",
    kind,
    " (revision: ",
    m$method_revision,
    if (!is.null(m$method_id)) paste0(", id: ", m$method_id) else "",
    ")\n",
    sep = ""
  )
  cat(
    "  Timeline: analytical = ",
    format(r$analytical_runtime, digits = 5),
    " ",
    m$time_unit,
    ", overheads = ",
    format(r$overhead_time, digits = 5),
    " ",
    m$time_unit,
    ", total = ",
    format(r$total_instrument_time, digits = 5),
    " ",
    m$time_unit,
    "\n",
    sep = ""
  )
  solv_parts <- paste0(
    names(r$total_solvent),
    "=",
    format(r$total_solvent, digits = 4)
  )
  cat(
    "  Solvent use: total = ",
    format(r$total_solvent_volume, digits = 5),
    " (",
    paste(solv_parts, collapse = ", "),
    ")\n",
    sep = ""
  )
  if (!is.null(m$temperature)) {
    cat("  Temperature: ", m$temperature, " ", m$temp_unit, "\n", sep = "")
  }
  invisible(x)
}

#' @rdname measure_gradient_program
#' @param type Table to return: `"schedule"` (default), `"overheads"`, or
#'   `"resources"`.
#' @importFrom generics tidy
#' @export
tidy.measure_gradient_program <- function(
  x,
  type = c("schedule", "overheads", "resources"),
  ...
) {
  type <- rlang::arg_match(type)
  if (type == "resources") {
    r <- x$resources
    return(tibble::tibble(
      analytical_runtime = r$analytical_runtime,
      overhead_time = r$overhead_time,
      total_instrument_time = r$total_instrument_time,
      detector_delay = r$detector_delay,
      total_solvent_volume = r$total_solvent_volume,
      max_gradient_slope = r$max_gradient_slope,
      is_isocratic = r$is_isocratic,
      time_unit = x$metadata$time_unit,
      flow_unit = x$metadata$flow_unit
    ))
  }
  x[[type]]
}

#' Plot a chromatography gradient program
#'
#' @param object A `measure_gradient_program` object.
#' @param ... Additional arguments (unused).
#'
#' @return A `ggplot2` object showing solvent fraction profiles over time.
#'
#' @importFrom ggplot2 autoplot
#' @export
autoplot.measure_gradient_program <- function(object, ...) {
  sched <- object$schedule
  solvs <- object$metadata$solvent_cols
  rows <- lapply(solvs, function(nm) {
    tibble::tibble(
      time = sched$time,
      solvent = nm,
      fraction = sched[[nm]]
    )
  })
  df <- purrr::list_rbind(rows)
  ggplot2::ggplot(
    df,
    ggplot2::aes(x = .data$time, y = .data$fraction, colour = .data$solvent)
  ) +
    ggplot2::geom_line(linewidth = 0.9) +
    ggplot2::geom_point(size = 2) +
    ggplot2::scale_y_continuous(limits = c(0, 1)) +
    ggplot2::labs(
      title = paste0(
        "Gradient program (",
        object$metadata$method_revision,
        ")"
      ),
      subtitle = sprintf(
        "Analytical: %g %s | Overheads: %g %s | Total solvent: %.3g",
        object$resources$analytical_runtime,
        object$metadata$time_unit,
        object$resources$overhead_time,
        object$metadata$time_unit,
        object$resources$total_solvent_volume
      ),
      x = paste0("Time (", object$metadata$time_unit, ")"),
      y = "Solvent fraction",
      colour = "Solvent"
    ) +
    ggplot2::theme_minimal(base_size = 11)
}

# ==============================================================================
# Bounded Method Search Space, Feasibility & Reproducible Initial Design
# ==============================================================================

#' Define a bounded chromatography method search space
#'
#' `measure_method_space()` declares feasible bounds on gradient runtime,
#' segment counts and durations, solvent compositions, flow rate, temperature,
#' optional gradient slope, and categorical instrument/column/detector options.
#' Impossible spaces (for example, incompatible solvent-sum bounds or minimum
#' segment duration exceeding maximum runtime) are rejected upfront.
#'
#' @param solvent_bounds Named list of length-2 numeric vectors `c(min, max)`
#'   in `[0, 1]` for each solvent channel (at least 2 solvents).
#' @param runtime_bounds Length-2 positive numeric vector `c(min, max)` for
#'   analytical gradient runtime (in `time_unit`).
#' @param segment_duration_bounds Length-2 positive numeric vector `c(min, max)`
#'   for individual segment durations.
#' @param n_segments Integer scalar or length-2 integer vector `c(min, max)` of
#'   allowed analytical segments (`>= 1`). Default `c(1L, 4L)`.
#' @param flow_bounds Length-2 positive numeric vector `c(min, max)` for flow
#'   rate (in `flow_unit`). Default `c(0.1, 2.0)`.
#' @param temperature_bounds Optional length-2 numeric vector `c(min, max)` for
#'   column temperature (in `temp_unit`).
#' @param max_gradient_slope Optional positive numeric ceiling on `|dc/dt|`
#'   (solvent fraction per `time_unit`).
#' @param columns Optional character vector of allowed `column_id` values.
#' @param detectors Optional character vector of allowed `detector_id` values.
#' @param instruments Optional character vector of allowed `instrument_id` values.
#' @param overheads Named list of default overhead timings
#'   (`pre_flush_time`, `post_flush_time`, `equilibration_time`,
#'   `detector_delay`) applied when sampling candidates.
#' @param time_unit Time unit declaration. Default `"min"`.
#' @param flow_unit Flow-rate unit declaration. Default `"mL/min"`.
#' @param temp_unit Temperature unit declaration. Default `"C"`.
#' @param space_revision Non-empty string identifying the search-space revision.
#'   Default `"space-v1"`.
#'
#' @return A `measure_method_space` S3 object.
#'
#' @seealso [measure_gradient_program()], [measure_method_feasibility()],
#'   [measure_method_sample()]
#'
#' @examples
#' space <- measure_method_space(
#'   solvent_bounds = list(A = c(0.1, 0.95), B = c(0.05, 0.9)),
#'   runtime_bounds = c(5, 20),
#'   segment_duration_bounds = c(1, 15),
#'   n_segments = c(1L, 3L),
#'   flow_bounds = c(0.3, 1.0),
#'   max_gradient_slope = 0.25
#' )
#' space
#'
#' @export
measure_method_space <- function(
  solvent_bounds,
  runtime_bounds,
  segment_duration_bounds,
  n_segments = c(1L, 4L),
  flow_bounds = c(0.1, 2.0),
  temperature_bounds = NULL,
  max_gradient_slope = NULL,
  columns = NULL,
  detectors = NULL,
  instruments = NULL,
  overheads = list(
    pre_flush_time = 0,
    post_flush_time = 0,
    equilibration_time = 0,
    detector_delay = 0
  ),
  time_unit = "min",
  flow_unit = "mL/min",
  temp_unit = "C",
  space_revision = "space-v1"
) {
  if (!is.list(solvent_bounds) || length(solvent_bounds) < 2L) {
    cli::cli_abort(
      "{.arg solvent_bounds} must be a named list of at least 2 solvents."
    )
  }
  s_names <- names(solvent_bounds)
  if (
    is.null(s_names) ||
      anyNA(s_names) ||
      !all(nzchar(trimws(s_names))) ||
      anyDuplicated(s_names)
  ) {
    cli::cli_abort("{.arg solvent_bounds} must have unique, non-empty names.")
  }

  lo_sum <- 0
  hi_sum <- 0
  clean_solv <- list()
  for (nm in s_names) {
    b <- .check_bounds_pair(solvent_bounds[[nm]], paste0("solvent_bounds$", nm))
    if (b[[1L]] < 0 || b[[2L]] > 1) {
      cli::cli_abort(
        "Solvent bounds for {.val {nm}} must lie within [0, 1]."
      )
    }
    lo_sum <- lo_sum + b[[1L]]
    hi_sum <- hi_sum + b[[2L]]
    clean_solv[[nm]] <- b
  }
  if (lo_sum > 1 + 1e-9 || hi_sum < 1 - 1e-9) {
    cli::cli_abort(
      c(
        "Impossible solvent space: solvent fraction bounds cannot sum to 1.",
        "x" = "Sum of lower bounds = {format(lo_sum, digits = 5)}; sum of upper bounds = {format(hi_sum, digits = 5)}."
      )
    )
  }

  rt_b <- .check_bounds_pair(
    runtime_bounds,
    "runtime_bounds",
    strict_pos = TRUE
  )
  seg_b <- .check_bounds_pair(
    segment_duration_bounds,
    "segment_duration_bounds",
    strict_pos = TRUE
  )
  fl_b <- .check_bounds_pair(flow_bounds, "flow_bounds", strict_pos = TRUE)

  if (!is.numeric(n_segments) || !all(is.finite(n_segments))) {
    cli::cli_abort("{.arg n_segments} must be finite positive integer(s).")
  }
  if (length(n_segments) == 1L) {
    n_seg_b <- c(as.integer(n_segments), as.integer(n_segments))
  } else if (length(n_segments) == 2L) {
    n_seg_b <- as.integer(n_segments)
  } else {
    cli::cli_abort("{.arg n_segments} must have length 1 or 2.")
  }
  if (n_seg_b[[1L]] < 1L || n_seg_b[[1L]] > n_seg_b[[2L]]) {
    cli::cli_abort(
      "{.arg n_segments} must satisfy 1 <= min <= max."
    )
  }

  # Verify at least one allowed integer segment count has an overlapping runtime interval
  cand_k <- seq.int(n_seg_b[[1L]], n_seg_b[[2L]])
  feasible_k <- cand_k[
    cand_k * seg_b[[1L]] <= rt_b[[2L]] + 1e-12 &
      cand_k * seg_b[[2L]] >= rt_b[[1L]] - 1e-12
  ]
  if (length(feasible_k) == 0L) {
    cli::cli_abort(
      "Impossible runtime space: no allowed integer segment count in [{n_seg_b[[1L]]}, {n_seg_b[[2L]]}] can achieve runtime [{rt_b[[1L]]}, {rt_b[[2L]]}] with segment durations [{seg_b[[1L]]}, {seg_b[[2L]]}]."
    )
  }

  temp_b <- if (!is.null(temperature_bounds)) {
    .check_bounds_pair(temperature_bounds, "temperature_bounds")
  } else {
    NULL
  }

  rlang::check_number_decimal(
    max_gradient_slope,
    allow_null = TRUE,
    allow_infinite = FALSE
  )
  if (!is.null(max_gradient_slope) && max_gradient_slope <= 0) {
    cli::cli_abort("{.arg max_gradient_slope} must be positive and finite.")
  }

  check_cat <- function(val, arg_nm) {
    if (is.null(val)) {
      return(NULL)
    }
    if (
      !is.character(val) ||
        length(val) == 0L ||
        anyNA(val) ||
        !all(nzchar(trimws(val)))
    ) {
      cli::cli_abort(
        "{.arg {arg_nm}} must be non-empty character strings or NULL."
      )
    }
    unique(val)
  }

  overheads_norm <- list(
    pre_flush_time = as.numeric(overheads$pre_flush_time %||% 0),
    post_flush_time = as.numeric(overheads$post_flush_time %||% 0),
    equilibration_time = as.numeric(overheads$equilibration_time %||% 0),
    detector_delay = as.numeric(overheads$detector_delay %||% 0)
  )
  if (
    !all(is.finite(unlist(overheads_norm))) || any(unlist(overheads_norm) < 0)
  ) {
    cli::cli_abort(
      "{.arg overheads} durations must be finite non-negative numbers."
    )
  }

  rlang::check_string(time_unit, allow_empty = FALSE)
  rlang::check_string(flow_unit, allow_empty = FALSE)
  rlang::check_string(temp_unit, allow_empty = FALSE)
  rlang::check_string(space_revision, allow_empty = FALSE)
  .resolve_time_to_flow_scale(time_unit, flow_unit)

  structure(
    list(
      solvent_bounds = clean_solv,
      runtime_bounds = rt_b,
      segment_duration_bounds = seg_b,
      n_segments = n_seg_b,
      flow_bounds = fl_b,
      temperature_bounds = temp_b,
      max_gradient_slope = max_gradient_slope,
      columns = check_cat(columns, "columns"),
      detectors = check_cat(detectors, "detectors"),
      instruments = check_cat(instruments, "instruments"),
      overheads = overheads_norm,
      time_unit = time_unit,
      flow_unit = flow_unit,
      temp_unit = temp_unit,
      space_revision = space_revision
    ),
    class = c("measure_method_space", "list")
  )
}

#' Test whether an object is a chromatography method search space
#'
#' @param x Object to test.
#'
#' @return `TRUE` if `x` inherits from `measure_method_space`; otherwise `FALSE`.
#'
#' @export
is_measure_method_space <- function(x) {
  inherits(x, "measure_method_space")
}

#' @rdname measure_method_space
#' @param x A `measure_method_space` object.
#' @param ... Additional arguments (unused).
#' @export
print.measure_method_space <- function(x, ...) {
  cat("<measure_method_space>\n")
  cat("  Revision: ", x$space_revision, "\n", sep = "")
  cat(
    "  Runtime: [",
    x$runtime_bounds[1],
    ", ",
    x$runtime_bounds[2],
    "] ",
    x$time_unit,
    " (segments: ",
    x$n_segments[1],
    "..",
    x$n_segments[2],
    ", seg duration: [",
    x$segment_duration_bounds[1],
    ", ",
    x$segment_duration_bounds[2],
    "] ",
    x$time_unit,
    ")\n",
    sep = ""
  )
  cat(
    "  Flow: [",
    x$flow_bounds[1],
    ", ",
    x$flow_bounds[2],
    "] ",
    x$flow_unit,
    "\n",
    sep = ""
  )
  solv_str <- vapply(
    names(x$solvent_bounds),
    function(nm) {
      b <- x$solvent_bounds[[nm]]
      sprintf("%s=[%g,%g]", nm, b[1], b[2])
    },
    character(1)
  )
  cat("  Solvents: ", paste(solv_str, collapse = ", "), "\n", sep = "")
  if (!is.null(x$max_gradient_slope)) {
    cat(
      "  Max slope: ",
      x$max_gradient_slope,
      " fraction/",
      x$time_unit,
      "\n",
      sep = ""
    )
  }
  invisible(x)
}

#' Evaluate feasibility of a gradient program against a method search space
#'
#' Checks units, solvent channels, segment count and durations, total analytical
#' runtime, solvent fraction bounds, flow rate, optional temperature and
#' gradient-slope limits, and categorical column/detector/instrument
#' compatibility. Returns every violated constraint with units and bounds
#' without mutating the program.
#'
#' @param program A `measure_gradient_program` object.
#' @param space A `measure_method_space` object.
#' @param tol Numerical boundary tolerance. Default `1e-9`.
#'
#' @return A `measure_method_feasibility` S3 object with `feasible` (logical),
#'   `n_violations` (integer), and `violations` (tibble with `constraint`,
#'   `observed`, `limit`, `unit`, `message`).
#'
#' @seealso [measure_gradient_program()], [measure_method_space()],
#'   [measure_method_sample()]
#' @export
measure_method_feasibility <- function(program, space, tol = 1e-9) {
  if (!is_measure_gradient_program(program)) {
    cli::cli_abort(
      "{.arg program} must be a {.cls measure_gradient_program} object."
    )
  }
  if (!is_measure_method_space(space)) {
    cli::cli_abort(
      "{.arg space} must be a {.cls measure_method_space} object."
    )
  }

  viols_env <- new.env(parent = emptyenv())
  viols_env$items <- list()
  record_v <- function(constraint, observed, limit, unit, msg) {
    n_v <- length(viols_env$items) + 1L
    viols_env$items[[n_v]] <- tibble::tibble(
      constraint = constraint,
      observed = as.character(observed),
      limit = as.character(limit),
      unit = as.character(unit),
      message = msg
    )
  }

  m <- program$metadata
  r <- program$resources
  sched <- program$schedule

  # Unit checks
  if (!identical(m$time_unit, space$time_unit)) {
    record_v(
      "time_unit",
      m$time_unit,
      space$time_unit,
      "unit",
      sprintf(
        "Time unit %s does not match space unit %s.",
        m$time_unit,
        space$time_unit
      )
    )
  }
  if (!identical(m$flow_unit, space$flow_unit)) {
    record_v(
      "flow_unit",
      m$flow_unit,
      space$flow_unit,
      "unit",
      sprintf(
        "Flow unit %s does not match space unit %s.",
        m$flow_unit,
        space$flow_unit
      )
    )
  }

  # Solvent channel compatibility
  space_solvs <- names(space$solvent_bounds)
  if (!setequal(m$solvent_cols, space_solvs)) {
    record_v(
      "solvent_channels",
      paste(m$solvent_cols, collapse = ","),
      paste(space_solvs, collapse = ","),
      "channel",
      "Program solvent channels do not match method space solvent_bounds."
    )
  }

  # Segment count
  n_seg <- nrow(sched) - 1L
  if (n_seg < space$n_segments[[1L]] || n_seg > space$n_segments[[2L]]) {
    record_v(
      "n_segments",
      n_seg,
      sprintf("[%d, %d]", space$n_segments[[1L]], space$n_segments[[2L]]),
      "segments",
      sprintf(
        "Program has %d segment(s), outside [%d, %d].",
        n_seg,
        space$n_segments[[1L]],
        space$n_segments[[2L]]
      )
    )
  }

  # Analytical runtime
  if (
    r$analytical_runtime < space$runtime_bounds[[1L]] - tol ||
      r$analytical_runtime > space$runtime_bounds[[2L]] + tol
  ) {
    record_v(
      "analytical_runtime",
      format(r$analytical_runtime, digits = 6),
      sprintf(
        "[%g, %g]",
        space$runtime_bounds[[1L]],
        space$runtime_bounds[[2L]]
      ),
      space$time_unit,
      sprintf(
        "Analytical runtime %g %s is outside [%g, %g] %s.",
        r$analytical_runtime,
        space$time_unit,
        space$runtime_bounds[[1L]],
        space$runtime_bounds[[2L]],
        space$time_unit
      )
    )
  }

  # Segment durations
  seg_durs <- sched$duration[-1L]
  if (
    any(seg_durs < space$segment_duration_bounds[[1L]] - tol) ||
      any(seg_durs > space$segment_duration_bounds[[2L]] + tol)
  ) {
    bad_min <- min(seg_durs)
    bad_max <- max(seg_durs)
    record_v(
      "segment_duration",
      sprintf("[%g, %g]", bad_min, bad_max),
      sprintf(
        "[%g, %g]",
        space$segment_duration_bounds[[1L]],
        space$segment_duration_bounds[[2L]]
      ),
      space$time_unit,
      sprintf(
        "Segment durations [%g, %g] %s violate bounds [%g, %g] %s.",
        bad_min,
        bad_max,
        space$time_unit,
        space$segment_duration_bounds[[1L]],
        space$segment_duration_bounds[[2L]],
        space$time_unit
      )
    )
  }

  # Flow bounds (analytical schedule plus any active overhead phases)
  active_ov <- program$overheads$duration > 0
  all_flows <- c(sched$flow_rate, program$overheads$flow_rate[active_ov])
  if (
    any(all_flows < space$flow_bounds[[1L]] - tol) ||
      any(all_flows > space$flow_bounds[[2L]] + tol)
  ) {
    record_v(
      "flow_rate",
      sprintf("[%g, %g]", min(all_flows), max(all_flows)),
      sprintf("[%g, %g]", space$flow_bounds[[1L]], space$flow_bounds[[2L]]),
      space$flow_unit,
      sprintf(
        "Flow rate [%g, %g] %s violates bounds [%g, %g] %s.",
        min(all_flows),
        max(all_flows),
        space$flow_unit,
        space$flow_bounds[[1L]],
        space$flow_bounds[[2L]],
        space$flow_unit
      )
    )
  }

  # Solvent fraction bounds (analytical schedule plus any active overhead phases)
  common_solvs <- intersect(m$solvent_cols, space_solvs)
  for (nm in common_solvs) {
    vals <- c(sched[[nm]], program$overheads[[nm]][active_ov])
    b <- space$solvent_bounds[[nm]]
    if (any(vals < b[[1L]] - tol) || any(vals > b[[2L]] + tol)) {
      record_v(
        paste0("solvent_", nm),
        sprintf("[%g, %g]", min(vals), max(vals)),
        sprintf("[%g, %g]", b[[1L]], b[[2L]]),
        "fraction",
        sprintf(
          "Solvent %s fractions [%g, %g] violate bounds [%g, %g].",
          nm,
          min(vals),
          max(vals),
          b[[1L]],
          b[[2L]]
        )
      )
    }
  }

  # Gradient slope bound
  if (
    !is.null(space$max_gradient_slope) &&
      r$max_gradient_slope > space$max_gradient_slope + tol
  ) {
    record_v(
      "max_gradient_slope",
      format(r$max_gradient_slope, digits = 5),
      sprintf("<= %g", space$max_gradient_slope),
      paste0("fraction/", space$time_unit),
      sprintf(
        "Max gradient slope %g exceeds limit %g fraction/%s.",
        r$max_gradient_slope,
        space$max_gradient_slope,
        space$time_unit
      )
    )
  }

  # Temperature bounds
  if (!is.null(space$temperature_bounds)) {
    if (is.null(m$temperature)) {
      record_v(
        "temperature",
        "NA",
        sprintf(
          "[%g, %g]",
          space$temperature_bounds[[1L]],
          space$temperature_bounds[[2L]]
        ),
        space$temp_unit,
        "Program temperature is required by method space."
      )
    } else if (!identical(m$temp_unit, space$temp_unit)) {
      record_v(
        "temp_unit",
        m$temp_unit,
        space$temp_unit,
        "unit",
        sprintf(
          "Temperature unit %s does not match space unit %s.",
          m$temp_unit,
          space$temp_unit
        )
      )
    } else if (
      m$temperature < space$temperature_bounds[[1L]] - tol ||
        m$temperature > space$temperature_bounds[[2L]] + tol
    ) {
      record_v(
        "temperature",
        m$temperature,
        sprintf(
          "[%g, %g]",
          space$temperature_bounds[[1L]],
          space$temperature_bounds[[2L]]
        ),
        space$temp_unit,
        sprintf(
          "Temperature %g %s is outside [%g, %g] %s.",
          m$temperature,
          space$temp_unit,
          space$temperature_bounds[[1L]],
          space$temperature_bounds[[2L]],
          space$temp_unit
        )
      )
    }
  }

  # Categorical instrument/column/detector compatibility
  if (!is.null(space$columns)) {
    if (is.null(m$column_id) || !(m$column_id %in% space$columns)) {
      record_v(
        "column_id",
        m$column_id %||% "NA",
        paste(space$columns, collapse = ", "),
        "categorical",
        "Program column_id is missing or not permitted by method space."
      )
    }
  }
  if (!is.null(space$detectors)) {
    if (is.null(m$detector_id) || !(m$detector_id %in% space$detectors)) {
      record_v(
        "detector_id",
        m$detector_id %||% "NA",
        paste(space$detectors, collapse = ", "),
        "categorical",
        "Program detector_id is missing or not permitted by method space."
      )
    }
  }
  if (!is.null(space$instruments)) {
    if (is.null(m$instrument_id) || !(m$instrument_id %in% space$instruments)) {
      record_v(
        "instrument_id",
        m$instrument_id %||% "NA",
        paste(space$instruments, collapse = ", "),
        "categorical",
        "Program instrument_id is missing or not permitted by method space."
      )
    }
  }

  violations_tbl <- if (length(viols_env$items) > 0L) {
    purrr::list_rbind(viols_env$items)
  } else {
    tibble::tibble(
      constraint = character(),
      observed = character(),
      limit = character(),
      unit = character(),
      message = character()
    )
  }

  structure(
    list(
      feasible = nrow(violations_tbl) == 0L,
      n_violations = nrow(violations_tbl),
      violations = violations_tbl
    ),
    class = c("measure_method_feasibility", "list")
  )
}

#' @rdname measure_method_feasibility
#' @param x A `measure_method_feasibility` object.
#' @param ... Additional arguments (unused).
#' @export
print.measure_method_feasibility <- function(x, ...) {
  cat("<measure_method_feasibility>\n")
  if (isTRUE(x$feasible)) {
    cat("  Status: FEASIBLE (0 violations)\n")
  } else {
    cat("  Status: INFEASIBLE (", x$n_violations, " violation(s))\n", sep = "")
    for (i in seq_len(nrow(x$violations))) {
      cat("  - ", x$violations$message[[i]], "\n", sep = "")
    }
  }
  invisible(x)
}

#' @rdname measure_method_feasibility
#' @importFrom generics tidy
#' @export
tidy.measure_method_feasibility <- function(x, ...) {
  x$violations
}

#' Reproducibly sample feasible chromatography methods from a search space
#'
#' Generates `n` distinct, feasibility-verified [measure_gradient_program()]
#' candidates from a [measure_method_space()] using either `"random_gradient"`
#' or `"isocratic_scouting"` initialization, retaining seed and RNG provenance.
#'
#' @param space A `measure_method_space` object.
#' @param n Positive integer number of feasible programs to generate.
#' @param strategy Sampling strategy: `"random_gradient"` (default) or
#'   `"isocratic_scouting"`.
#' @param seed Optional integer seed for deterministic reproducibility.
#' @param method_id_prefix Prefix for generated `method_id` strings. Default
#'   `"M"`.
#' @param max_attempts Maximum candidate draws before erroring if the space is
#'   too tightly constrained. Default `max(200L, 50L * n)`.
#'
#' @return A list with class `measure_method_design` containing:
#'   - `programs`: List of `n` feasible `measure_gradient_program` objects.
#'   - `summary`: Tibble summarizing each candidate's `method_id`,
#'     `n_segments`, `analytical_runtime`, `total_instrument_time`,
#'     `total_solvent_volume`, `flow_rate`, `temperature`, `column_id`,
#'     `is_isocratic`, and `feasible`.
#'   - `provenance`: Named list recording `strategy`, `seed`, `rng_kind`,
#'     `space_revision`, and `n_attempts`.
#'
#' @seealso [measure_method_space()], [measure_method_feasibility()]
#' @export
measure_method_sample <- function(
  space,
  n,
  strategy = c("random_gradient", "isocratic_scouting"),
  seed = NULL,
  method_id_prefix = "M",
  max_attempts = max(200L, 50L * n)
) {
  if (!is_measure_method_space(space)) {
    cli::cli_abort(
      "{.arg space} must be a {.cls measure_method_space} object."
    )
  }
  rlang::check_number_whole(n, min = 1)
  n <- as.integer(n)
  strategy <- rlang::arg_match(strategy)
  rlang::check_string(method_id_prefix, allow_empty = FALSE)
  rlang::check_number_whole(max_attempts, min = as.numeric(n))
  max_attempts <- as.integer(max_attempts)

  run_sampler <- function() {
    programs <- vector("list", n)
    seen_sigs <- character()
    n_found <- 0L
    attempts <- 0L

    solv_names <- names(space$solvent_bounds)
    # Candidate feasible segment counts
    valid_k <- seq.int(space$n_segments[[1L]], space$n_segments[[2L]])
    valid_k <- valid_k[
      valid_k * space$segment_duration_bounds[[1L]] <=
        space$runtime_bounds[[2L]] + 1e-12 &
        valid_k * space$segment_duration_bounds[[2L]] >=
          space$runtime_bounds[[1L]] - 1e-12
    ]

    while (n_found < n && attempts < max_attempts) {
      attempts <- attempts + 1L
      k <- if (strategy == "isocratic_scouting") {
        valid_k[[1L]]
      } else if (length(valid_k) == 1L) {
        valid_k[[1L]]
      } else {
        sample(valid_k, 1L)
      }

      # Sample feasible segment durations summing inside runtime_bounds
      lo_rt <- max(
        space$runtime_bounds[[1L]],
        k * space$segment_duration_bounds[[1L]]
      )
      hi_rt <- min(
        space$runtime_bounds[[2L]],
        k * space$segment_duration_bounds[[2L]]
      )
      target_rt <- if (lo_rt == hi_rt) {
        lo_rt
      } else {
        stats::runif(1L, lo_rt, hi_rt)
      }
      seg_durs <- .sample_bounded_sum(
        k = k,
        total = target_rt,
        lo = space$segment_duration_bounds[[1L]],
        hi = space$segment_duration_bounds[[2L]]
      )
      if (is.null(seg_durs)) {
        next
      }

      # Sample feasible solvent compositions at each knot
      n_knots <- k + 1L
      comp_mat <- matrix(0, nrow = n_knots, ncol = length(solv_names))
      colnames(comp_mat) <- solv_names

      if (strategy == "isocratic_scouting") {
        c0 <- .sample_simplex_bounded(space$solvent_bounds)
        if (is.null(c0)) {
          next
        }
        for (r_i in seq_len(n_knots)) {
          comp_mat[r_i, ] <- c0
        }
      } else {
        ok_knots <- TRUE
        for (r_i in seq_len(n_knots)) {
          cr <- .sample_simplex_bounded(space$solvent_bounds)
          if (is.null(cr)) {
            ok_knots <- FALSE
            break
          }
          comp_mat[r_i, ] <- cr
        }
        if (!ok_knots) {
          next
        }
      }

      fl <- if (space$flow_bounds[[1L]] == space$flow_bounds[[2L]]) {
        space$flow_bounds[[1L]]
      } else {
        stats::runif(1L, space$flow_bounds[[1L]], space$flow_bounds[[2L]])
      }
      temp <- if (!is.null(space$temperature_bounds)) {
        if (space$temperature_bounds[[1L]] == space$temperature_bounds[[2L]]) {
          space$temperature_bounds[[1L]]
        } else {
          stats::runif(
            1L,
            space$temperature_bounds[[1L]],
            space$temperature_bounds[[2L]]
          )
        }
      } else {
        NULL
      }
      col_id <- if (!is.null(space$columns)) sample(space$columns, 1L) else NULL
      det_id <- if (!is.null(space$detectors)) {
        sample(space$detectors, 1L)
      } else {
        NULL
      }
      inst_id <- if (!is.null(space$instruments)) {
        sample(space$instruments, 1L)
      } else {
        NULL
      }

      prog_df <- tibble::tibble(duration = c(0, seg_durs))
      for (nm in solv_names) {
        prog_df[[nm]] <- comp_mat[, nm]
      }

      cand <- measure_gradient_program(
        program = prog_df,
        flow_rate = fl,
        solvent_cols = solv_names,
        time_unit = space$time_unit,
        flow_unit = space$flow_unit,
        temperature = temp,
        temp_unit = space$temp_unit,
        pre_flush_time = space$overheads$pre_flush_time,
        post_flush_time = space$overheads$post_flush_time,
        equilibration_time = space$overheads$equilibration_time,
        detector_delay = space$overheads$detector_delay,
        column_id = col_id,
        detector_id = det_id,
        instrument_id = inst_id,
        method_id = sprintf("%s-%03d", method_id_prefix, n_found + 1L),
        method_revision = paste0(space$space_revision, "-init")
      )

      feas <- measure_method_feasibility(cand, space)
      if (!isTRUE(feas$feasible)) {
        next
      }

      sig <- rlang::hash(list(
        schedule = cand$schedule,
        temperature = cand$metadata$temperature,
        column_id = cand$metadata$column_id,
        detector_id = cand$metadata$detector_id,
        instrument_id = cand$metadata$instrument_id
      ))
      if (sig %in% seen_sigs) {
        next
      }

      n_found <- n_found + 1L
      seen_sigs <- c(seen_sigs, sig)
      programs[[n_found]] <- cand
    }

    if (n_found < n) {
      cli::cli_abort(
        "Could only sample {n_found} of {n} distinct feasible programs within {max_attempts} attempts."
      )
    }

    list(programs = programs, attempts = attempts)
  }

  rng_kind <- paste(RNGkind(), collapse = "/")
  sampled <- if (!is.null(seed)) {
    withr::with_seed(as.integer(seed), run_sampler())
  } else {
    run_sampler()
  }

  summary_tbl <- purrr::list_rbind(lapply(sampled$programs, function(p) {
    tibble::tibble(
      method_id = p$metadata$method_id,
      n_segments = nrow(p$schedule) - 1L,
      analytical_runtime = p$resources$analytical_runtime,
      overhead_time = p$resources$overhead_time,
      total_instrument_time = p$resources$total_instrument_time,
      total_solvent_volume = p$resources$total_solvent_volume,
      flow_rate = p$schedule$flow_rate[[1L]],
      temperature = p$metadata$temperature %||% NA_real_,
      column_id = p$metadata$column_id %||% NA_character_,
      is_isocratic = p$resources$is_isocratic,
      feasible = TRUE
    )
  }))

  structure(
    list(
      programs = sampled$programs,
      summary = summary_tbl,
      provenance = list(
        strategy = strategy,
        seed = if (!is.null(seed)) as.integer(seed) else NULL,
        rng_kind = rng_kind,
        space_revision = space$space_revision,
        n_attempts = sampled$attempts
      )
    ),
    class = c("measure_method_design", "list")
  )
}

#' @rdname measure_method_sample
#' @param x A `measure_method_design` object.
#' @param ... Additional arguments (unused).
#' @export
print.measure_method_design <- function(x, ...) {
  p <- x$provenance
  cat("<measure_method_design>\n")
  cat(
    "  Strategy: ",
    p$strategy,
    " (n = ",
    length(x$programs),
    ", attempts = ",
    p$n_attempts,
    ", seed = ",
    p$seed %||% "NULL",
    ")\n",
    sep = ""
  )
  cat("  Space revision: ", p$space_revision, "\n", sep = "")
  invisible(x)
}

#' @rdname measure_method_sample
#' @importFrom generics tidy
#' @export
tidy.measure_method_design <- function(x, ...) {
  x$summary
}

# ==============================================================================
# Internal helpers
# ==============================================================================

.check_bounds_pair <- function(
  x,
  arg_name,
  strict_pos = FALSE,
  call = rlang::caller_env()
) {
  if (
    !is.numeric(x) || length(x) != 2L || !all(is.finite(x)) || x[[1L]] > x[[2L]]
  ) {
    cli::cli_abort(
      "{.arg {arg_name}} must be a length-2 finite numeric vector with {.code min <= max}.",
      call = call
    )
  }
  if (strict_pos && x[[1L]] <= 0) {
    cli::cli_abort(
      "{.arg {arg_name}} bounds must be strictly positive.",
      call = call
    )
  }
  as.numeric(x)
}

.validate_overhead_composition <- function(
  comp,
  default,
  solvent_cols,
  sum_tol,
  arg_name,
  call = rlang::caller_env()
) {
  if (is.null(comp)) {
    return(default)
  }
  if (
    !is.numeric(comp) ||
      is.null(names(comp)) ||
      !setequal(names(comp), solvent_cols) ||
      !all(is.finite(comp))
  ) {
    cli::cli_abort(
      "{.arg {arg_name}} must be a finite numeric vector named with {.val {solvent_cols}}.",
      call = call
    )
  }
  comp <- as.numeric(comp[solvent_cols])
  names(comp) <- solvent_cols
  if (
    any(comp < -sum_tol) ||
      any(comp > 1 + sum_tol) ||
      abs(sum(comp) - 1) > sum_tol
  ) {
    cli::cli_abort(
      "{.arg {arg_name}} fractions must lie in [0, 1] and sum to 1.",
      call = call
    )
  }
  comp
}

.validate_overhead_flow <- function(
  fl,
  default,
  arg_name,
  call = rlang::caller_env()
) {
  if (is.null(fl)) {
    return(default)
  }
  rlang::check_number_decimal(fl, allow_infinite = FALSE, call = call)
  if (fl <= 0) {
    cli::cli_abort(
      "{.arg {arg_name}} must be positive and finite.",
      call = call
    )
  }
  as.numeric(fl)
}

.sample_bounded_sum <- function(k, total, lo, hi) {
  if (k == 1L) {
    if (total < lo - 1e-12 || total > hi + 1e-12) {
      return(NULL)
    }
    return(total)
  }
  out <- numeric(k)
  rem <- total
  for (i in seq_len(k - 1L)) {
    rem_k <- k - i
    cur_lo <- max(lo, rem - rem_k * hi)
    cur_hi <- min(hi, rem - rem_k * lo)
    if (cur_lo > cur_hi + 1e-12) {
      return(NULL)
    }
    val <- if (cur_lo >= cur_hi) cur_lo else stats::runif(1L, cur_lo, cur_hi)
    out[[i]] <- val
    rem <- rem - val
  }
  if (rem < lo - 1e-9 || rem > hi + 1e-9) {
    return(NULL)
  }
  out[[k]] <- max(lo, min(hi, rem))
  out
}

.sample_simplex_bounded <- function(solvent_bounds) {
  k <- length(solvent_bounds)
  los <- vapply(solvent_bounds, `[[`, double(1), 1L)
  his <- vapply(solvent_bounds, `[[`, double(1), 2L)
  out <- numeric(k)
  rem <- 1.0
  for (i in seq_len(k - 1L)) {
    tail_lo <- sum(los[(i + 1L):k])
    tail_hi <- sum(his[(i + 1L):k])
    cur_lo <- max(los[[i]], rem - tail_hi)
    cur_hi <- min(his[[i]], rem - tail_lo)
    if (cur_lo > cur_hi + 1e-12) {
      return(NULL)
    }
    val <- if (cur_lo >= cur_hi) cur_lo else stats::runif(1L, cur_lo, cur_hi)
    out[[i]] <- val
    rem <- rem - val
  }
  if (rem < los[[k]] - 1e-9 || rem > his[[k]] + 1e-9) {
    return(NULL)
  }
  out[[k]] <- max(los[[k]], min(his[[k]], rem))
  names(out) <- names(solvent_bounds)
  out
}

.resolve_time_to_flow_scale <- function(
  time_unit,
  flow_unit,
  call = rlang::caller_env()
) {
  parts <- strsplit(trimws(flow_unit), "/", fixed = TRUE)[[1L]]
  if (length(parts) != 2L || !all(nzchar(trimws(parts)))) {
    cli::cli_abort(
      "Incompatible {.arg flow_unit} ({.val {flow_unit}}): expected {.val <volume>/<time>} (e.g., {.val mL/min}).",
      call = call
    )
  }
  vol_unit <- trimws(parts[[1L]])
  flow_time <- tolower(trimws(parts[[2L]]))
  t_unit <- tolower(trimws(time_unit))

  if (identical(t_unit, flow_time)) {
    return(list(scale = 1.0, volume_unit = vol_unit))
  }

  time_to_sec <- c(
    ms = 1e-3,
    msec = 1e-3,
    millisecond = 1e-3,
    milliseconds = 1e-3,
    s = 1,
    sec = 1,
    second = 1,
    seconds = 1,
    min = 60,
    minute = 60,
    minutes = 60,
    h = 3600,
    hr = 3600,
    hour = 3600,
    hours = 3600
  )

  if ((t_unit %in% names(time_to_sec)) && (flow_time %in% names(time_to_sec))) {
    return(list(
      scale = unname(time_to_sec[[t_unit]] / time_to_sec[[flow_time]]),
      volume_unit = vol_unit
    ))
  }

  cli::cli_abort(
    "Cannot reconcile {.arg time_unit} ({.val {time_unit}}) with {.arg flow_unit} ({.val {flow_unit}}).",
    call = call
  )
}
