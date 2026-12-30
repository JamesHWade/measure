#' Define an isocratic or piecewise-linear chromatography gradient program
#'
#' `measure_gradient_program()` constructs a validated chromatography method
#' program from either absolute-time knots (`time`) or segment durations
#' (`duration`), supporting general increasing, decreasing, hold, or
#' multi-solvent programs without imposing monotonic composition rules.
#'
#' Analytical gradient runtime, pre/post flush, conditioning, equilibration,
#' detector delay, total instrument occupancy time, and exact piecewise solvent
#' consumption per solvent channel are computed and stored separately.
#' Use `tidy(program, type = "solvent")` to audit each phase. Volumes use
#' the numerator of `flow_unit`. Detector delay describes a timing offset
#' and adds neither occupancy nor solvent consumption.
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
#'   and `flow_rate`. Names must be unique. The fields `knot_id`, `phase`,
#'   `time`, `duration` and `flow_rate` are reserved.
#' @param time_unit Single non-empty string declaring time units. Default `"min"`.
#' @param flow_unit Single non-empty string declaring flow-rate units. Default
#'   `"mL/min"`.
#' @param temperature Optional finite scalar column temperature.
#' @param temp_unit Single non-empty string declaring temperature units. Default
#'   `"C"`.
#' @param pre_flush_time Non-negative finite pre-acquisition flush
#'   duration (in `time_unit`). Default `0`.
#' @param pre_flush_composition Optional named numeric solvent composition vector
#'   for pre-flush (defaults to initial gradient composition).
#' @param pre_flush_flow Optional positive flow rate for pre-flush (defaults to
#'   initial gradient flow rate).
#' @param conditioning_time Duration of a separate conditioning phase between
#'   pre-flush and acquisition, in `time_unit`. Zero omits this phase.
#' @param conditioning_composition,conditioning_flow Solvent fractions and
#'   flow during conditioning. Both default to the initial gradient state.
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
#'   - `overheads`: Tibble of `phase` (`"pre_flush"`, optional
#'     `"conditioning"`, `"post_flush"`,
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
#' tidy(grad, type = "solvent")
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
  sum_tol = 1e-6,
  conditioning_time = 0,
  conditioning_composition = NULL,
  conditioning_flow = NULL
) {
  rlang::check_data_frame(program)
  if (anyDuplicated(names(program))) {
    cli::cli_abort("{.arg program} must have unique column names.")
  }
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
  rlang::check_string(method_id, allow_null = TRUE, allow_empty = FALSE)
  rlang::check_string(column_id, allow_null = TRUE, allow_empty = FALSE)
  rlang::check_string(instrument_id, allow_null = TRUE, allow_empty = FALSE)
  rlang::check_string(detector_id, allow_null = TRUE, allow_empty = FALSE)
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
    conditioning_time,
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
    if (!is.numeric(times) || !is.null(dim(times)) || !all(is.finite(times))) {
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
    if (
      !is.numeric(durations) ||
        !is.null(dim(durations)) ||
        !all(is.finite(durations))
    ) {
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
    if (!all(is.finite(times)) || any(diff(times) == 0 & durations[-1L] > 0)) {
      cli::cli_abort(
        "Cumulative times must be finite and preserve positive durations."
      )
    }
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
    if (
      !is.numeric(flows) ||
        !is.null(dim(flows)) ||
        !all(is.finite(flows)) ||
        any(flows <= 0)
    ) {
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
  .check_solvent_names(solvent_cols)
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
    if (!is.numeric(col_j) || !is.null(dim(col_j)) || !all(is.finite(col_j))) {
      cli::cli_abort(
        "Solvent column {.field {solvent_cols[[j]]}} must contain finite numbers."
      )
    }
    if (any(col_j < 0) || any(col_j > 1)) {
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

  # Each overhead holds its own flow and composition constant.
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
  cond_comp <- .validate_overhead_composition(
    conditioning_composition,
    default = init_comp,
    solvent_cols = solvent_cols,
    sum_tol = sum_tol,
    arg_name = "conditioning_composition"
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
  cond_flow <- .validate_overhead_flow(
    conditioning_flow,
    flows[[1L]],
    "conditioning_flow"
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
    phase = c("pre_flush", "conditioning", "post_flush", "equilibration"),
    duration = c(
      as.numeric(pre_flush_time),
      as.numeric(conditioning_time),
      as.numeric(post_flush_time),
      as.numeric(equilibration_time)
    ),
    flow_rate = c(pre_flow, cond_flow, post_flow, eq_flow)
  )
  for (nm in solvent_cols) {
    overheads_tbl[[nm]] <- c(
      pre_comp[[nm]],
      cond_comp[[nm]],
      post_comp[[nm]],
      eq_comp[[nm]]
    )
  }
  # Seeded designs compare the complete program on replay.
  if (conditioning_time == 0) {
    overheads_tbl <- overheads_tbl[-2L, ]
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

  overhead_solvent <- colSums(.overhead_volumes(
    overheads_tbl,
    solvent_cols,
    time_to_flow_scale
  ))

  total_solvent <- analytical_solvent + overhead_solvent
  analytical_runtime <- max(times)
  overhead_time <- sum(overheads_tbl$duration)
  total_instrument_time <- analytical_runtime + overhead_time
  if (
    !is.finite(total_instrument_time) ||
      !is.finite(sum(total_solvent)) ||
      sum(total_solvent) <= 0
  ) {
    cli::cli_abort(
      "Total instrument time and solvent volume must be positive and finite."
    )
  }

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
    volume_unit = unit_conv$volume_unit,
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
    " ",
    .gradient_volume_unit(x),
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
#' @param type Table to return. Choose `"schedule"` (default), `"overheads"`,
#'   `"resources"` or `"solvent"`. The solvent table has one row for each
#'   phase and solvent, including unused phases. Phase duration repeats
#'   across solvents. Sum volumes across rows and count each duration once.
#' @importFrom generics tidy
#' @export
tidy.measure_gradient_program <- function(
  x,
  type = c("schedule", "overheads", "resources", "solvent"),
  ...
) {
  type <- rlang::arg_match(type)
  if (type == "solvent") {
    return(.gradient_solvent_table(x))
  }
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
      flow_unit = x$metadata$flow_unit,
      volume_unit = .gradient_volume_unit(x)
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

.check_solvent_names <- function(x, call = rlang::caller_env()) {
  if (
    anyDuplicated(x) ||
      any(x %in% c("time", "duration", "flow_rate", "phase", "knot_id"))
  ) {
    cli::cli_abort(
      "Solvent names must be unique and cannot use reserved schedule or phase fields.",
      call = call
    )
  }
}

.gradient_volume_unit <- function(x) {
  m <- x$metadata
  m$volume_unit %||%
    .resolve_time_to_flow_scale(m$time_unit, m$flow_unit)$volume_unit
}

.overhead_volumes <- function(overheads, solvents, scale) {
  volume <- overheads$duration * scale * overheads$flow_rate
  as.matrix(overheads[solvents]) * volume
}

.gradient_solvent_table <- function(x) {
  m <- x$metadata
  units <- .resolve_time_to_flow_scale(m$time_unit, m$flow_unit)
  overhead <- .overhead_volumes(x$overheads, m$solvent_cols, units$scale)
  volumes <- rbind(overhead, x$resources$analytical_solvent)
  rownames(volumes) <- c(x$overheads$phase, "analysis")
  phases <- append(
    x$overheads$phase,
    "analysis",
    after = match("post_flush", x$overheads$phase) - 1L
  )
  durations <- c(x$overheads$duration, x$resources$analytical_runtime)
  tibble::tibble(
    phase = rep(phases, each = ncol(volumes)),
    solvent = rep(m$solvent_cols, times = length(phases)),
    volume = as.vector(t(volumes[phases, , drop = FALSE])),
    volume_unit = units$volume_unit,
    duration = rep(
      durations[match(phases, rownames(volumes))],
      each = ncol(volumes)
    ),
    time_unit = m$time_unit
  )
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
      anyDuplicated(names(comp)) ||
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
    any(comp < 0) ||
      any(comp > 1) ||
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

# Programs are editable lists. Reconstruct from the declared representation
# before trusting the second time axis, integrated volumes or cached slope.
.check_method_program <- function(program) {
  m <- program$metadata
  overheads <- program$overheads
  fields <- c(
    "solvent_cols",
    "time_unit",
    "flow_unit",
    "temperature",
    "temp_unit",
    "column_id",
    "detector_id",
    "instrument_id",
    "method_id",
    "method_revision",
    "allow_step",
    "sum_tol"
  )
  if (
    !is.list(m) ||
      !all(fields %in% names(m)) ||
      !is.data.frame(overheads) ||
      !all(
        overheads$phase %in%
          c("pre_flush", "conditioning", "post_flush", "equilibration")
      ) ||
      anyDuplicated(overheads$phase)
  ) {
    cli::cli_abort("Rebuild the program with {.fn measure_gradient_program}.")
  }
  args <- m[fields]
  args$program <- switch(
    rlang::arg_match0(m$representation, c("time", "duration")),
    time = as_gradient_times(program),
    duration = as_gradient_durations(program)
  )
  args$detector_delay <- program$resources$detector_delay
  for (i in seq_len(nrow(overheads))) {
    phase <- overheads$phase[[i]]
    args[[paste0(phase, "_time")]] <- overheads$duration[[i]]
    args[[paste0(phase, "_flow")]] <- overheads$flow_rate[[i]]
    args[[paste0(phase, "_composition")]] <- unlist(overheads[
      i,
      m$solvent_cols
    ])
  }
  rebuilt <- rlang::exec("measure_gradient_program", !!!args)
  if (
    !identical(rebuilt$schedule, program$schedule) ||
      !identical(rebuilt$overheads, overheads) ||
      !identical(rebuilt$resources, program$resources) ||
      !identical(rebuilt$metadata$volume_unit, .gradient_volume_unit(program))
  ) {
    cli::cli_abort(
      "Inconsistent schedule or resource totals. Rebuild the program with {.fn measure_gradient_program}.",
      class = "measure_error_inconsistent_program"
    )
  }
  invisible(program)
}
