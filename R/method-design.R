#' Reproducibly sample feasible chromatography methods from a search space
#'
#' Generates `n` distinct, feasibility-verified [measure_gradient_program()]
#' candidates from a [measure_method_space()] using either `"random_gradient"`
#' or `"isocratic_scouting"` initialization, retaining seed and RNG provenance.
#' Sampling uses constant flow throughout the cycle. When the space lists
#' compatible setups, each draw uses one row and its limits. Occupancy and solvent
#' limits narrow the runtime and flow draws before the full feasibility
#' check. The resulting draws need not be uniform over the space.
#'
#' @param space A `measure_method_space` object.
#' @param n Positive integer number of feasible programs to generate.
#' @param strategy Sampling strategy: `"random_gradient"` (default) or
#'   `"isocratic_scouting"`.
#' @param seed Optional integer seed for deterministic reproducibility.
#' @param method_id_prefix Prefix for generated `method_id` strings. Default
#'   `"M"`.
#' @param max_attempts Maximum candidate draws before erroring if the space is
#'   too tightly constrained. Default `max(200, 50 * n)`.
#'
#' @return A list with class `measure_method_design` containing:
#'   - `programs`: List of `n` feasible `measure_gradient_program` objects.
#'   - `summary`: Tibble summarizing each candidate's `method_id`,
#'     `n_segments`, `analytical_runtime`, `total_instrument_time`,
#'     `total_solvent_volume`, `flow_rate`, declared units, `temperature`,
#'     `column_id`, `detector_id`, `instrument_id`,
#'     `is_isocratic`, and `feasible`.
#'   - `space`: The `measure_method_space` used for sampling.
#'   - `provenance`: Named list recording `strategy`, `seed`, `rng_kind`,
#'     `rng_kind_components`, `space_revision`, `method_id_prefix`, and
#'     `n_attempts`.
#'
#' @seealso [measure_method_extend()], [measure_method_space()],
#'   [measure_method_feasibility()]
#' @export
measure_method_sample <- function(
  space,
  n,
  strategy = c("random_gradient", "isocratic_scouting"),
  seed = NULL,
  method_id_prefix = "M",
  max_attempts = max(200, 50 * n)
) {
  if (!is_measure_method_space(space)) {
    cli::cli_abort(
      "{.arg space} must be a {.cls measure_method_space} object."
    )
  }
  rlang::check_number_whole(n, min = 1, max = 2147483647)
  n <- as.integer(n)
  strategy <- rlang::arg_match(strategy)
  seed <- .validate_method_seed(seed)
  rlang::check_string(method_id_prefix, allow_empty = FALSE)
  rlang::check_number_whole(max_attempts, min = as.numeric(n), max = 2147483647)
  max_attempts <- as.integer(max_attempts)

  run_sampler <- function() {
    programs <- vector("list", n)
    seen_sigs <- character()
    n_found <- 0L
    attempts <- 0L

    solv_names <- names(space$solvent_bounds)
    # The sampler uses one flow for all phases. At the minimum flow,
    # the solvent budget gives an upper bound on total occupied time.
    overhead <- .method_overhead(space$overheads)
    scale <- .resolve_time_to_flow_scale(space$time_unit, space$flow_unit)$scale
    volume <- space$max_solvent_volume %||% Inf
    max_runtime <- .method_max_runtime(space)
    valid_k <- seq.int(space$n_segments[[1L]], space$n_segments[[2L]])
    valid_k <- valid_k[
      valid_k * space$segment_duration_bounds[[1L]] <= max_runtime + 1e-12 &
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
        max_runtime,
        k * space$segment_duration_bounds[[2L]]
      )
      target_rt <- if (lo_rt >= hi_rt) {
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

      setup <- NULL
      if (!is.null(space$equipment)) {
        setup <- space$equipment[sample.int(nrow(space$equipment), 1L), ]
      }
      max_flow <- min(
        .method_flow_limit(space, setup),
        volume / ((target_rt + overhead) * scale)
      )
      fl <- if (space$flow_bounds[[1L]] >= max_flow) {
        space$flow_bounds[[1L]]
      } else {
        stats::runif(1L, space$flow_bounds[[1L]], max_flow)
      }
      temp <- if (!is.null(space$temperature_bounds)) {
        hi_temp <- min(space$temperature_bounds[[2L]], setup$max_temperature)
        if (space$temperature_bounds[[1L]] == hi_temp) {
          space$temperature_bounds[[1L]]
        } else {
          stats::runif(
            1L,
            space$temperature_bounds[[1L]],
            hi_temp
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

      cand <- .method_from_space(
        space,
        program = prog_df,
        flow_rate = fl,
        temperature = temp,
        column_id = setup$column_id %||% col_id,
        detector_id = setup$detector_id %||% det_id,
        instrument_id = setup$instrument_id %||% inst_id,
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

  rng_kind_components <- RNGkind()
  rng_kind <- paste(rng_kind_components, collapse = "/")
  sampled <- if (!is.null(seed)) {
    withr::with_seed(seed, run_sampler())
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
      time_unit = p$metadata$time_unit,
      volume_unit = .gradient_volume_unit(p),
      flow_unit = p$metadata$flow_unit,
      flow_rate = p$schedule$flow_rate[[1L]],
      temperature = p$metadata$temperature %||% NA_real_,
      column_id = p$metadata$column_id %||% NA_character_,
      detector_id = p$metadata$detector_id %||% NA_character_,
      instrument_id = p$metadata$instrument_id %||% NA_character_,
      is_isocratic = p$resources$is_isocratic,
      feasible = TRUE
    )
  }))

  structure(
    list(
      programs = sampled$programs,
      summary = summary_tbl,
      space = space,
      provenance = list(
        strategy = strategy,
        seed = seed,
        rng_kind = rng_kind,
        rng_kind_components = rng_kind_components,
        space_revision = space$space_revision,
        method_id_prefix = method_id_prefix,
        n_attempts = sampled$attempts
      )
    ),
    class = c("measure_method_design", "list")
  )
}

#' Extend a reproducible chromatography method design
#'
#' Replays a seeded [measure_method_sample()] from its beginning and verifies
#' that the replayed prefix is identical to `design` before returning the
#' requested additional programs. Replaying the full sequence means that
#' rejected candidates and duplicate checks occur in the same order after a
#' design has been saved and restored with [saveRDS()]. Unseeded designs and
#' designs made by older versions without replay metadata are rejected.
#'
#' @param design A seeded `measure_method_design` returned by
#'   [measure_method_sample()].
#' @param n Positive integer number of additional feasible programs to append.
#' @param max_attempts Maximum number of candidate draws allowed for the full
#'   replay, including the programs already present in `design`. By default,
#'   this allows the previous attempt count plus `max(200, 50 * n)` new draws.
#'
#' @return A `measure_method_design` containing the original programs followed
#'   by `n` additional programs. The original program IDs, ordering, sampling
#'   strategy, search space, deduplication decisions, and cumulative attempt
#'   count are retained.
#'
#' @seealso [measure_method_sample()], [measure_method_space()]
#' @examples
#' space <- measure_method_space(
#'   solvent_bounds = list(A = c(0.2, 0.8), B = c(0.2, 0.8)),
#'   runtime_bounds = c(5, 10),
#'   segment_duration_bounds = c(2, 6),
#'   n_segments = c(1L, 2L),
#'   flow_bounds = c(0.5, 1)
#' )
#' initial <- measure_method_sample(space, n = 2, seed = 1)
#' extended <- measure_method_extend(initial, n = 1)
#' length(extended$programs)
#'
#' @export
measure_method_extend <- function(
  design,
  n,
  max_attempts = NULL
) {
  if (!inherits(design, "measure_method_design")) {
    cli::cli_abort(
      "{.arg design} must be a {.cls measure_method_design} object."
    )
  }
  if (!is.list(design$programs) || length(design$programs) == 0L) {
    cli::cli_abort(
      "{.arg design} must contain at least one sampled program."
    )
  }

  rlang::check_number_whole(n, min = 1, max = 2147483647)
  n <- as.integer(n)
  n_existing <- length(design$programs)
  n_total <- as.double(n_existing) + n

  if (!is_measure_method_space(design$space)) {
    cli::cli_abort(
      c(
        "Can't extend this design because its search space is missing.",
        "i" = "Resample the design with {.fn measure_method_sample} before extending it."
      )
    )
  }

  provenance <- design$provenance
  if (!is.list(provenance)) {
    cli::cli_abort(
      "Can't extend this design because its replay provenance is missing."
    )
  }

  if (is.null(max_attempts)) {
    max_attempts <- provenance$n_attempts + max(200, 50 * n)
  }

  if (is.null(provenance$seed)) {
    cli::cli_abort(
      c(
        "Can't extend an unseeded method design.",
        "i" = "Use {.arg seed} with {.fn measure_method_sample} to create a replayable design."
      )
    )
  }
  seed <- .validate_method_seed(provenance$seed, arg = "design$provenance$seed")

  kinds <- provenance$rng_kind_components
  # R 4.7 added binom.kind. A three-component design can still replay on
  # newer R because scouting uses only uniform draws and sample().
  if (
    !is.character(kinds) ||
      length(kinds) < 3L ||
      length(kinds) > length(RNGkind()) ||
      anyNA(kinds) ||
      !all(nzchar(kinds)) ||
      !identical(paste(kinds, collapse = "/"), provenance$rng_kind)
  ) {
    cli::cli_abort(
      "Can't extend this design because its RNG metadata is missing or invalid."
    )
  }

  # When no seed exists yet, restoring its absence alone leaves R using
  # the design's generator. Restore the generator first, then the seed.
  replay <- function() {
    original <- RNGkind()
    if (!identical(original, kinds)) {
      on.exit(do.call(RNGkind, as.list(original)))
      do.call(RNGkind, as.list(kinds))
    }
    measure_method_sample(
      space = design$space,
      n = n_total,
      strategy = provenance$strategy,
      seed = seed,
      method_id_prefix = provenance$method_id_prefix,
      max_attempts = max_attempts
    )
  }
  replayed <- withr::with_preserve_seed(replay())

  replayed_prefix <- replayed$programs[seq_len(n_existing)]
  if (!identical(replayed_prefix, design$programs)) {
    cli::cli_abort(
      c(
        "Can't extend this design because its replayed prefix differs from the stored programs.",
        "i" = "The design may have been edited, or its original RNG metadata is unavailable."
      )
    )
  }

  replayed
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

.validate_method_seed <- function(
  seed,
  arg = rlang::caller_arg(seed)
) {
  rlang::check_number_whole(
    seed,
    min = -2147483647,
    max = as.double(.Machine$integer.max),
    allow_null = TRUE,
    arg = arg
  )
  if (is.null(seed)) {
    return(NULL)
  }
  as.integer(seed)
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

.method_from_space <- function(space, ...) {
  measure_gradient_program(
    ...,
    solvent_cols = names(space$solvent_bounds),
    time_unit = space$time_unit,
    flow_unit = space$flow_unit,
    temp_unit = space$temp_unit,
    pre_flush_time = space$overheads$pre_flush_time,
    conditioning_time = space$overheads$conditioning_time %||% 0,
    post_flush_time = space$overheads$post_flush_time,
    equilibration_time = space$overheads$equilibration_time,
    detector_delay = space$overheads$detector_delay
  )
}
