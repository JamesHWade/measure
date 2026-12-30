#' Map optimizer suggestions to feasible chromatography programs
#'
#' Give an optimizer the numeric bounds and categorical choices from
#' `measure_method_domain()`. Pass each suggestion to `measure_method_candidate()`
#' before using it. A point inside the individual bounds can still violate a
#' mixture, timing, slope, equipment or cycle constraint.
#'
#' @param space A [measure_method_space()]. These variables describe the
#'   analytical method. Keep reaction and formulation conditions separate.
#' @param n_segments Number of segments to optimize. If the space permits a
#'   range, select one count per domain so each suggestion has a fixed size.
#' @param isocratic If `TRUE`, optimize a single composition for all knots.
#' @param representation Use segment durations or absolute times from zero.
#' @param backend Parameter types accepted by the optimizer. `"continuous"`
#'   rejects domains with varying categorical choices. `"mixed"` accepts both
#'   numeric and character coordinates. Both require a caller that can reject
#'   infeasible suggestions and request another.
#' @param domain The complete list returned by `measure_method_domain()`.
#' @param parameters Named list of scalar values, one for each entry in
#'   `domain$bounds` and `domain$choices`. Omit fixed settings. Use the units
#'   in `domain$units`.
#' @param method_id Optional identifier for the proposed method.
#'
#' @details
#' The initial knot is at zero. `duration_1` or `time_1` describes the first
#' segment end. For a fixed runtime, the final duration follows from the
#' earlier segments. `fraction_0_A` gives the fraction of solvent A at the
#' initial knot. The last varying solvent in `space$solvent_bounds` supplies
#' the balance at each knot. Flow and column temperature stay constant.
#' Overheads use the space's durations and the program's default compositions.
#'
#' A suggestion that violates a method constraint raises
#' `measure_error_infeasible_method` with a `violations` table. Malformed
#' parameters and unsupported backends raise separate errors. No function
#' here sends commands to an instrument.
#'
#' @return `measure_method_domain()` returns a list with numeric `bounds`,
#'   categorical `choices`, `fixed` settings, `units`, `balance_solvent`,
#'   and the space. When `fixed_runtime` is set, subtract the sum of the
#'   supplied durations from it to obtain the last duration.
#'   `measure_method_candidate()` returns a validated [measure_gradient_program()].
#'   Its `metadata$optimizer` retains the
#'   original suggestion, fixed settings, solvent order, space revision and
#'   conversion settings. Save the domain with the program for replay.
#'
#' @examples
#' space <- measure_method_space(
#'   list(A = c(0.1, 0.9), B = c(0.1, 0.9)),
#'   runtime_bounds = c(3, 6), segment_duration_bounds = c(1, 4),
#'   n_segments = 2, flow_bounds = c(0.5, 0.5),
#'   columns = c("C8", "C18")
#' )
#' domain <- measure_method_domain(space)
#' domain$bounds
#' domain$choices
#' plan <- measure_method_candidate(domain, list(
#'   duration_1 = 2, duration_2 = 3,
#'   fraction_0_A = 0.8, fraction_1_A = 0.2, fraction_2_A = 0.5,
#'   column_id = "C18"
#' ))
#' as_gradient_times(plan)
#'
#' @seealso [measure_method_sample()], [measure_method_feasibility()],
#'   [measure_separation_objectives()]
#' @export
measure_method_domain <- function(
  space,
  n_segments = NULL,
  isocratic = FALSE,
  representation = c("duration", "time"),
  backend = c("mixed", "continuous")
) {
  if (!is_measure_method_space(space)) {
    cli::cli_abort("Supply a space from {.fn measure_method_space}.")
  }
  rlang::check_bool(isocratic)
  representation <- rlang::arg_match(representation)
  backend <- rlang::arg_match(backend)
  counts <- as.double(space$n_segments)
  if (is.null(n_segments)) {
    if (counts[[1L]] != counts[[2L]]) {
      cli::cli_abort(
        "A fixed-size backend requires one {.arg n_segments} value per domain.",
        class = "measure_error_method_backend"
      )
    }
    n_segments <- counts[[1L]]
  }
  rlang::check_number_whole(n_segments, min = counts[[1L]], max = counts[[2L]])
  k <- as.integer(n_segments)
  segment <- space$segment_duration_bounds
  lower <- max(space$runtime_bounds[[1L]], k * segment[[1L]])
  upper <- min(.method_max_runtime(space), k * segment[[2L]])
  if (lower > upper + 1e-12) {
    cli::cli_abort(
      "No {k}-segment program fits the runtime and resource limits in {space$time_unit}."
    )
  }

  # Marginal timing bounds also account for the other segments. Feasibility
  # of their joint values is checked after assembling the full program.
  bounds <- list()
  units <- character()
  for (i in seq_len(k)) {
    n <- if (representation == "time") i else 1L
    name <- paste0(representation, "_", i)
    lo <- max(n * segment[[1L]], lower - (k - n) * segment[[2L]])
    hi <- min(n * segment[[2L]], upper - (k - n) * segment[[1L]])
    bounds[[name]] <- c(lo, max(lo, hi))
    units[[name]] <- space$time_unit
  }
  # Don't ask a continuous optimizer to hit an exact runtime by chance.
  fixed_runtime <- NULL
  last <- paste0("duration_", k)
  if (
    representation == "duration" && lower == upper && diff(bounds[[last]]) > 0
  ) {
    fixed_runtime <- lower
    bounds[[last]] <- NULL
    units <- units[names(bounds)]
  }

  # Intersect each channel with the amount left by all other channels.
  solvents <- space$solvent_bounds
  for (solvent in names(solvents)) {
    others <- space$solvent_bounds[setdiff(names(solvents), solvent)]
    lo <- max(
      solvents[[solvent]][1],
      1 - sum(vapply(others, `[[`, numeric(1), 2L))
    )
    hi <- min(
      solvents[[solvent]][2],
      1 - sum(vapply(others, `[[`, numeric(1), 1L))
    )
    solvents[[solvent]] <- c(lo, max(lo, hi))
  }
  # Leave one free channel for the balance even if the final channel is fixed.
  varying <- which(vapply(solvents, \(x) x[[1L]] < x[[2L]], logical(1)))
  balance <- names(solvents)[
    if (length(varying)) max(varying) else length(solvents)
  ]
  indices <- if (isocratic) 0L else 0:k
  for (i in indices) {
    for (solvent in setdiff(names(solvents), balance)) {
      name <- paste0("fraction_", i, "_", solvent)
      bounds[[name]] <- solvents[[solvent]]
      units[[name]] <- "fraction"
    }
  }
  scale <- .resolve_time_to_flow_scale(space$time_unit, space$flow_unit)$scale
  volume <- space$max_solvent_volume %||% Inf
  flow <- space$flow_bounds
  flow[[2L]] <- max(
    flow[[1L]],
    min(
      max(.method_flow_limit(space, space$equipment)),
      volume / ((lower + .method_overhead(space$overheads)) * scale)
    )
  )
  bounds$flow_rate <- flow
  units[["flow_rate"]] <- space$flow_unit
  if (!is.null(space$temperature_bounds)) {
    temp <- space$temperature_bounds
    if (!is.null(space$equipment$max_temperature)) {
      temp[[2L]] <- min(temp[[2L]], max(space$equipment$max_temperature))
    }
    bounds$temperature <- temp
    units[["temperature"]] <- space$temp_unit
  }
  choices <- list(
    instrument_id = space$instruments,
    column_id = space$columns,
    detector_id = space$detectors
  )
  if (!is.null(space$equipment)) {
    choices <- lapply(space$equipment[names(choices)], unique)
  }
  choices <- choices[lengths(choices) > 0L]
  constant <- vapply(bounds, \(x) x[[1L]] == x[[2L]], logical(1))
  fixed <- c(
    lapply(bounds[constant], `[[`, 1L),
    choices[lengths(choices) == 1L]
  )
  choices <- choices[lengths(choices) > 1L]
  if (backend == "continuous" && length(choices) > 0L) {
    cli::cli_abort(
      "A continuous backend cannot represent categorical choices for {.field {names(choices)}}.",
      class = "measure_error_method_backend"
    )
  }

  list(
    bounds = bounds[!constant],
    choices = choices,
    fixed = fixed,
    units = units,
    balance_solvent = balance,
    fixed_runtime = fixed_runtime,
    space = space,
    n_segments = k,
    isocratic = isocratic,
    representation = representation,
    backend = backend
  )
}

#' @rdname measure_method_domain
#' @export
measure_method_candidate <- function(domain, parameters, method_id = NULL) {
  if (
    !rlang::is_bare_list(domain) || !is_measure_method_space(domain[["space"]])
  ) {
    cli::cli_abort("Supply a domain from {.fn measure_method_domain}.")
  }
  space <- domain$space
  settings <- domain[c("n_segments", "isocratic", "representation", "backend")]
  expected <- do.call(
    measure_method_domain,
    c(list(space = space), settings),
    quote = TRUE
  )
  if (!identical(domain, expected)) {
    cli::cli_abort("Rebuild the domain with {.fn measure_method_domain}.")
  }
  required <- c(names(domain$bounds), names(domain$choices))
  if (
    !rlang::is_bare_list(parameters) ||
      anyDuplicated(names(parameters)) ||
      length(parameters) != length(required) ||
      !setequal(names(parameters), required)
  ) {
    cli::cli_abort(
      "Supply exactly the varying method parameters in {.code domain$bounds} and {.code domain$choices}.",
      class = "measure_error_method_parameters"
    )
  }
  for (name in names(domain$bounds)) {
    value <- parameters[[name]]
    if (
      !is.numeric(value) ||
        is.object(value) ||
        !is.null(dim(value)) ||
        length(value) != 1L ||
        !is.finite(value)
    ) {
      cli::cli_abort(
        "Supply one finite number for {.field {name}} in {domain$units[[name]]}.",
        class = "measure_error_method_parameters"
      )
    }
    if (name == "flow_rate" && value <= 0) {
      cli::cli_abort(
        "Supply a positive {.field flow_rate} in {space$flow_unit}.",
        class = "measure_error_method_parameters"
      )
    }
    if (startsWith(name, "fraction_") && (value < 0 || value > 1)) {
      cli::cli_abort(
        "Supply a fraction in [0, 1] for {.field {name}}.",
        class = "measure_error_method_parameters"
      )
    }
  }
  for (name in names(domain$choices)) {
    if (
      !rlang::is_string(parameters[[name]]) ||
        !is.null(dim(parameters[[name]])) ||
        !nzchar(trimws(parameters[[name]]))
    ) {
      cli::cli_abort(
        "Supply one character value for {.field {name}}.",
        class = "measure_error_method_parameters"
      )
    }
  }

  values <- c(parameters, domain$fixed)
  k <- domain$n_segments
  axis <- domain$representation
  count <- if (is.null(domain$fixed_runtime)) k else k - 1L
  times <- unlist(values[paste0(axis, "_", seq_len(count))], use.names = FALSE)
  if (!is.null(domain$fixed_runtime)) {
    times <- c(times, domain$fixed_runtime - sum(times))
  }
  durations <- if (axis == "time") diff(c(0, times)) else times
  if (any(durations <= 0)) {
    cli::cli_abort(
      "Every segment must have positive duration in {space$time_unit}.",
      class = "measure_error_method_parameters"
    )
  }
  knots <- tibble::tibble(!!axis := c(0, times))
  solvents <- names(space$solvent_bounds)
  indices <- if (domain$isocratic) 0L else 0:k
  independent <- setdiff(solvents, domain$balance_solvent)
  for (solvent in independent) {
    keys <- paste0("fraction_", indices, "_", solvent)
    knots[[solvent]] <- unlist(values[keys], use.names = FALSE)
  }
  balance <- 1 - rowSums(knots[independent])
  if (any(balance < -1e-12 | balance > 1 + 1e-12)) {
    cli::cli_abort(
      "The remaining solvent fraction must be in [0, 1] at every knot.",
      class = "measure_error_method_parameters"
    )
  }
  knots[[domain$balance_solvent]] <- pmin(1, pmax(0, balance))
  program <- .method_from_space(
    space,
    program = knots,
    flow_rate = values$flow_rate,
    temperature = values$temperature,
    column_id = values$column_id,
    detector_id = values$detector_id,
    instrument_id = values$instrument_id,
    method_id = method_id,
    method_revision = paste0(space$space_revision, "-candidate")
  )
  result <- measure_method_feasibility(program, space)
  if (!result$feasible) {
    cli::cli_abort(
      c(
        "Infeasible method suggestion.",
        "x" = "{.val {result$violations$message}}"
      ),
      class = "measure_error_infeasible_method",
      violations = result$violations
    )
  }
  program$metadata$optimizer <- c(
    settings,
    list(
      parameters = parameters,
      fixed = domain$fixed,
      solvents = solvents,
      balance_solvent = domain$balance_solvent,
      fixed_runtime = domain$fixed_runtime,
      space_revision = space$space_revision
    )
  )
  program
}
