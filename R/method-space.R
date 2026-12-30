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
#' @param equipment Optional data frame of compatible setups. Supply this in
#'   place of `columns`, `detectors` and `instruments` when choices depend on
#'   one another. Each row gives a unique combination of character
#'   `instrument_id`, `column_id` and `detector_id`. Optional numeric columns
#'   `max_flow` and `max_temperature` limit each setup in `flow_unit` and
#'   `temp_unit`. Temperature limits require `temperature_bounds`.
#'
#'   For a pressure screen, supply both `max_pressure_bar` and `bar_per_flow`.
#'   The latter is a caller-supplied upper bound on pressure in bar per unit
#'   of flow over the entire declared range of solvents and temperatures.
#'   The screen multiplies this bound by the highest flow in each active
#'   phase. Use it only if you have established such a bound for that setup.
#'   It cannot verify actual pressure or qualify hardware.
#' @param overheads Named list of default overhead timings
#'   (`pre_flush_time`, `conditioning_time`, `post_flush_time`,
#'   `equilibration_time`, `detector_delay`) applied to sampled and suggested
#'   candidates. Reported programs can have different overheads.
#' @param time_unit Time unit declaration. Default `"min"`.
#' @param flow_unit Flow-rate unit declaration. Default `"mL/min"`.
#' @param temp_unit Temperature unit declaration. Default `"C"`.
#' @param space_revision Non-empty string identifying the search-space revision.
#'   Default `"space-v1"`.
#' @param max_instrument_time Optional finite non-negative ceiling on total
#'   instrument occupancy time (in `time_unit`). Detector delay is excluded.
#' @param max_solvent_volume Optional finite non-negative ceiling on total
#'   solvent volume (in the volume numerator of `flow_unit`).
#'
#' @return A `measure_method_space` S3 object.
#'
#' @seealso [measure_gradient_program()], [measure_method_feasibility()],
#'   [measure_method_sample()], [measure_method_domain()]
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
  space_revision = "space-v1",
  max_instrument_time = NULL,
  max_solvent_volume = NULL,
  equipment = NULL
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
  .check_solvent_names(s_names)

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

  if (
    !is.numeric(n_segments) ||
      !(length(n_segments) %in% c(1L, 2L)) ||
      !all(is.finite(n_segments)) ||
      any(n_segments < 1) ||
      any(n_segments != floor(n_segments)) ||
      any(n_segments > .Machine$integer.max)
  ) {
    cli::cli_abort("{.arg n_segments} must be finite positive integer(s).")
  }
  if (length(n_segments) == 1L) {
    n_seg_b <- c(as.integer(n_segments), as.integer(n_segments))
  } else if (length(n_segments) == 2L) {
    n_seg_b <- as.integer(n_segments)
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
  min_analytical_runtime <- max(
    rt_b[[1L]],
    min(feasible_k) * seg_b[[1L]]
  )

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

  overhead_names <- c(
    "pre_flush_time",
    "conditioning_time",
    "post_flush_time",
    "equilibration_time",
    "detector_delay"
  )
  if (
    !is.list(overheads) ||
      (length(overheads) > 0L && is.null(names(overheads))) ||
      anyDuplicated(names(overheads)) ||
      !all(names(overheads) %in% overhead_names)
  ) {
    cli::cli_abort(
      "{.arg overheads} must be a list with unique names drawn from {.val {overhead_names}}."
    )
  }

  overheads_norm <- list()
  for (nm in overhead_names) {
    value <- if (nm %in% names(overheads)) overheads[[nm]] else 0
    if (
      !is.numeric(value) ||
        length(value) != 1L ||
        !is.finite(value) ||
        value < 0
    ) {
      cli::cli_abort(
        "{.arg overheads}${nm} must be a finite non-negative scalar."
      )
    }
    overheads_norm[[nm]] <- as.numeric(value)
  }

  rlang::check_string(time_unit, allow_empty = FALSE)
  rlang::check_string(flow_unit, allow_empty = FALSE)
  rlang::check_string(temp_unit, allow_empty = FALSE)
  rlang::check_string(space_revision, allow_empty = FALSE)
  unit_conv <- .resolve_time_to_flow_scale(time_unit, flow_unit)

  rlang::check_number_decimal(
    max_instrument_time,
    min = 0,
    allow_null = TRUE,
    allow_infinite = FALSE
  )
  rlang::check_number_decimal(
    max_solvent_volume,
    min = 0,
    allow_null = TRUE,
    allow_infinite = FALSE
  )

  # Sampling uses the declared phase durations and excludes detector delay.
  min_instrument_time <- min_analytical_runtime +
    .method_overhead(overheads_norm)
  if (
    !is.null(max_instrument_time) &&
      max_instrument_time < min_instrument_time - 1e-12
  ) {
    cli::cli_abort(
      "Impossible instrument-time budget: {.arg max_instrument_time} ({max_instrument_time} {time_unit}) is below the minimum required occupancy ({min_instrument_time} {time_unit}); detector delay is excluded."
    )
  }

  min_solvent_volume <- fl_b[[1L]] * min_instrument_time * unit_conv$scale
  if (
    !is.null(max_solvent_volume) &&
      max_solvent_volume < min_solvent_volume - 1e-12
  ) {
    cli::cli_abort(
      "Impossible solvent-volume budget: {.arg max_solvent_volume} ({max_solvent_volume} {unit_conv$volume_unit}) is below the minimum required volume ({min_solvent_volume} {unit_conv$volume_unit})."
    )
  }

  if (!is.null(equipment)) {
    if (!is.null(columns) || !is.null(detectors) || !is.null(instruments)) {
      cli::cli_abort(
        "Supply either {.arg equipment} or independent equipment choices."
      )
    }
    equipment <- .check_method_equipment(
      equipment,
      fl_b,
      temp_b,
      flow_unit,
      temp_unit
    )
  }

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
      equipment = equipment,
      overheads = overheads_norm,
      time_unit = time_unit,
      flow_unit = flow_unit,
      volume_unit = unit_conv$volume_unit,
      temp_unit = temp_unit,
      space_revision = space_revision,
      max_instrument_time = max_instrument_time,
      max_solvent_volume = max_solvent_volume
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
  if (!is.null(x$max_instrument_time)) {
    cat(
      "  Max instrument time: ",
      x$max_instrument_time,
      " ",
      x$time_unit,
      " (detector delay excluded)\n",
      sep = ""
    )
  }
  if (!is.null(x$max_solvent_volume)) {
    cat(
      "  Max solvent volume: ",
      x$max_solvent_volume,
      " ",
      x$volume_unit,
      "\n",
      sep = ""
    )
  }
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
#' gradient-slope limits, total instrument-time and solvent-volume ceilings,
#' and categorical column/detector/instrument compatibility. Each active
#' overhead phase has its own flow, pressure and solvent checks. Returns every
#' violated constraint with units and bounds without mutating the program.
#' Rebuild an edited program with [measure_gradient_program()] first.
#' Inconsistent schedules and stale resource totals raise an error.
#'
#' @param program A `measure_gradient_program` object.
#' @param space A `measure_method_space` object.
#' @param tol Non-negative finite numerical boundary tolerance. Default `1e-9`.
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
  .check_method_program(program)
  rlang::check_number_decimal(
    tol,
    min = 0,
    allow_infinite = FALSE
  )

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

  check_range <- function(
    constraint,
    values,
    bounds,
    unit,
    phase = "analysis"
  ) {
    if (all(values >= bounds[[1L]] - tol & values <= bounds[[2L]] + tol)) {
      return(invisible(NULL))
    }
    observed <- if (length(values) == 1L) {
      format(values, digits = 12)
    } else {
      sprintf("[%.12g, %.12g]", min(values), max(values))
    }
    limit <- sprintf("[%.12g, %.12g]", bounds[[1L]], bounds[[2L]])
    record_v(
      constraint,
      observed,
      limit,
      unit,
      sprintf(
        "%s in %s is %s %s, outside %s %s.",
        constraint,
        phase,
        observed,
        unit,
        limit,
        unit
      )
    )
  }
  check_ceiling <- function(constraint, value, limit, unit) {
    if (!is.null(limit) && value > limit + tol) {
      record_v(
        constraint,
        value,
        sprintf("<= %.12g", limit),
        unit,
        sprintf(
          "%s exceeded (%.12g %s, limit %.12g %s).",
          constraint,
          value,
          unit,
          limit,
          unit
        )
      )
    }
  }

  # A unit mismatch is already a violation. Avoid labelling a value with
  # the other program's unit in a second, misleading diagnostic.
  if (identical(m$time_unit, space$time_unit)) {
    check_range(
      "analytical_runtime",
      r$analytical_runtime,
      space$runtime_bounds,
      m$time_unit
    )
    check_range(
      "segment_duration",
      sched$duration[-1L],
      space$segment_duration_bounds,
      m$time_unit
    )
    check_ceiling(
      "max_gradient_slope",
      r$max_gradient_slope,
      space$max_gradient_slope,
      paste0("fraction/", m$time_unit)
    )
    check_ceiling(
      "max_instrument_time",
      r$total_instrument_time,
      space$max_instrument_time,
      m$time_unit
    )
  }
  if (!is.null(space$max_solvent_volume)) {
    unit <- .gradient_volume_unit(program)
    if (identical(unit, space$volume_unit)) {
      check_ceiling(
        "max_solvent_volume",
        r$total_solvent_volume,
        space$max_solvent_volume,
        unit
      )
    } else {
      record_v(
        "volume_unit",
        unit,
        space$volume_unit,
        "unit",
        sprintf(
          "Cannot compare solvent use in %s with a budget in %s.",
          unit,
          space$volume_unit
        )
      )
    }
  }

  setup <- NULL
  if (!is.null(space$equipment)) {
    ids <- c("instrument_id", "column_id", "detector_id")
    matches <- rep(TRUE, nrow(space$equipment))
    for (id in ids) {
      matches <- matches & space$equipment[[id]] %in% m[[id]]
    }
    if (!any(matches)) {
      record_v(
        "equipment",
        paste(
          vapply(ids, \(id) m[[id]] %||% "NA", character(1)),
          collapse = "/"
        ),
        "listed setup",
        "categorical",
        "Choose a listed combination of instrument, column and detector."
      )
    } else {
      setup <- space$equipment[matches, ]
    }
  }

  # Check each active phase independently so a failed wash is identifiable.
  common_solvs <- intersect(m$solvent_cols, space_solvs)
  check_phase <- function(data, phase) {
    if (identical(m$flow_unit, space$flow_unit)) {
      check_range(
        "flow_rate",
        data$flow_rate,
        space$flow_bounds,
        m$flow_unit,
        phase
      )
      check_ceiling(
        paste0("max_flow_", phase),
        max(data$flow_rate),
        setup$max_flow,
        m$flow_unit
      )
      if (!is.null(setup$max_pressure_bar)) {
        check_ceiling(
          paste0("max_pressure_", phase),
          max(data$flow_rate) * setup$bar_per_flow,
          setup$max_pressure_bar,
          "bar"
        )
      }
    }
    check_range(
      "solvent_sum",
      rowSums(data[m$solvent_cols]),
      c(1, 1),
      "fraction",
      phase
    )
    for (nm in common_solvs) {
      check_range(
        paste0("solvent_", nm),
        data[[nm]],
        space$solvent_bounds[[nm]],
        "fraction",
        phase
      )
    }
  }
  check_phase(sched, "analysis")
  overheads <- program$overheads
  for (i in which(overheads$duration > 0)) {
    check_phase(overheads[i, ], overheads$phase[[i]])
  }

  # Temperature bounds
  if (!is.null(m$temperature) && identical(m$temp_unit, space$temp_unit)) {
    check_ceiling(
      "max_temperature",
      m$temperature,
      setup$max_temperature,
      m$temp_unit
    )
  }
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

.method_overhead <- function(timing) {
  timing$pre_flush_time +
    (timing$conditioning_time %||% 0) +
    timing$post_flush_time +
    timing$equilibration_time
}

.method_flow_limit <- function(space, setup) {
  pmin(
    space$flow_bounds[[2L]],
    setup$max_flow %||% Inf,
    (setup$max_pressure_bar %||% Inf) / (setup$bar_per_flow %||% 1)
  )
}

.method_max_runtime <- function(space) {
  overhead <- .method_overhead(space$overheads)
  scale <- .resolve_time_to_flow_scale(space$time_unit, space$flow_unit)$scale
  min(
    space$runtime_bounds[[2L]],
    (space$max_instrument_time %||% Inf) - overhead,
    (space$max_solvent_volume %||% Inf) /
      (scale * space$flow_bounds[[1L]]) -
      overhead
  )
}

.check_method_equipment <- function(
  equipment,
  flow,
  temp,
  flow_unit,
  temp_unit
) {
  rlang::check_data_frame(equipment)
  ids <- c("instrument_id", "column_id", "detector_id")
  pressure <- c("max_pressure_bar", "bar_per_flow")
  limits <- c("max_flow", "max_temperature", pressure)
  fields <- names(equipment)
  if (
    !nrow(equipment) ||
      anyDuplicated(fields) ||
      !all(ids %in% fields) ||
      !all(fields %in% c(ids, limits))
  ) {
    cli::cli_abort(
      "Supply at least one {.arg equipment} row with {.field {ids}} and optional limits {.field {limits}}."
    )
  }
  equipment <- as.data.frame(equipment)
  for (id in ids) {
    x <- equipment[[id]]
    if (
      !is.character(x) ||
        !is.null(dim(x)) ||
        anyNA(x) ||
        !all(nzchar(trimws(x)))
    ) {
      cli::cli_abort("Equipment {.field {id}} must contain non-empty strings.")
    }
  }
  if (anyDuplicated(equipment[ids])) {
    cli::cli_abort(
      "Each instrument, column and detector combination must be unique."
    )
  }
  for (field in intersect(limits, fields)) {
    x <- equipment[[field]]
    if (
      !is.numeric(x) ||
        !is.null(dim(x)) ||
        !all(is.finite(x)) ||
        (field != "max_temperature" && any(x <= 0))
    ) {
      cli::cli_abort(
        "Supply finite numeric limits for {.field {field}}. Flow and pressure limits must be positive."
      )
    }
  }
  if (sum(pressure %in% fields) == 1L) {
    cli::cli_abort(
      "Supply both {.field max_pressure_bar} and {.field bar_per_flow}."
    )
  }
  if (!is.null(equipment$max_temperature)) {
    if (is.null(temp)) {
      cli::cli_abort(
        "Supply {.arg temperature_bounds} for temperature-limited equipment."
      )
    }
    if (any(equipment$max_temperature < temp[[1L]])) {
      cli::cli_abort(
        "An equipment temperature limit is below the minimum {temp[[1L]]} {temp_unit}."
      )
    }
  }
  if (any(equipment$max_flow < flow[[1L]])) {
    cli::cli_abort(
      "An equipment flow limit is below the minimum {flow[[1L]]} {flow_unit}."
    )
  }
  if (
    any(equipment$max_pressure_bar < flow[[1L]] * equipment$bar_per_flow - 1e-9)
  ) {
    cli::cli_abort(
      "An equipment pressure limit (bar) excludes the minimum flow of {flow[[1L]]} {flow_unit}."
    )
  }
  equipment
}
