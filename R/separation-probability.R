#' How likely is a gradient to separate every peak?
#'
#' A single predicted resolution hides how uncertain it is. Draw plausible
#' retention coefficients, peak widths and run errors from your fits. Predict
#' every gradient under every draw, and count how often all neighboring peaks
#' meet your threshold.
#'
#' @param fits,expected_analytes,min_resolution As for
#'   [measure_predict_separation()].
#' @param methods One [measure_retention_method()] or a list of them, each
#'   compatible with every fit.
#' @param seed Whole number that sets the random draws. The global random
#'   number stream is left as it was.
#' @param draws Number of draws, at least 100. Every gradient uses the same
#'   draws, so a difference between two gradients is less noisy than
#'   either probability.
#' @param clock Optional [measure_retention_clock_fit()] whose `fits` you used
#'   to make `fits`. Its uncertainty, including `held_std_error`, is then drawn
#'   too. Without it, the hold-up and dwell times are treated as exact.
#' @param include_residual Add each fit's residual scatter to the time and width
#'   of every peak, independently per peak. This stands in for run-to-run
#'   error and for error in the retention law on a new gradient. With `FALSE`,
#'   the draws cover the fitted parameters only.
#'
#' @details
#' For each draw, retention coefficients come from their fitted covariance. The
#' plate count is calibrated again on the training runs with those coefficients,
#' then varied by its own standard error. If you supply `clock`, both
#' timing constants are drawn as well, and the coefficients move with them as
#' a refit would, to first order. That needs a well-known hold-up time. The
#' function stops if its standard error is more than a fifth of its value.
#'
#' A draw passes if every expected peak leaves inside the acquisition window and
#' every neighboring pair reaches `min_resolution`. A draw that loses a peak, or
#' leaves the numerical range, counts as a failure to separate. Both are
#' counted in the summary.
#'
#' **Extrapolation is reported and never changes the probability.** A peak
#' outside its calibrated range can still separate, and the draws can't tell you
#' whether the retention law holds there. Read `extrapolated_share` and
#' `increasing_k_share` next to `probability`. Decide for yourself whether to
#' run that gradient or add scouting runs first.
#'
#' **A high probability is a prediction, not a measurement.** It describes the
#' fitted models on the system you calibrated. An unexpected compound, an
#' asymmetric peak or an error shared by all your scouting runs is not in it.
#' Neither is a change after scouting. `clock` covers not knowing the hold-up
#' and dwell times, which the coefficients largely make up for. It does not
#' cover a hold-up time that has drifted since, which they can't.
#'
#' `mc_std_error` covers only the finite number of draws. If all `n` draws
#' pass, the failure rate could still be as high as about `3 / n`.
#'
#' @return A list of tables marked with `evidence = "predicted"`, and the
#'   `settings` used.
#'   * `summary` has one row per gradient. `probability` is the share of draws
#'     that `passed`. `not_eluted` and `failed` count the draws that lost a
#'     peak or left the numerical range. `nominal_resolution` is the critical
#'     resolution from [measure_predict_separation()]. The 5%, 50% and 95%
#'     quantiles of critical resolution are missing where they fall on a draw
#'     without one. `n_extrapolated` counts the peaks flagged at the fitted
#'     values, and `extrapolated_share` is the share of draws with any such
#'     peak.
#'   * `pairs` gives how often each pair of neighbors has the lowest resolution.
#'   * `peaks` gives the fitted time and width of each peak, the 5% and 95%
#'     quantiles of its time, and the share of draws in which it leaves the
#'     calibrated range.
#'   * `draws` has the critical resolution of every gradient and draw, so you can
#'     try other thresholds.
#'
#' @seealso [measure_predict_separation()] explains the resolution calculation.
#'
#' @examples
#' example_method <- function(id, fraction, end = 15) {
#'   program <- measure_gradient_program(
#'     data.frame(time = c(0, end), A = 1 - fraction, B = fraction),
#'     flow_rate = 0.5, temperature = 30,
#'     column_id = "C18", instrument_id = "LC-1", method_id = id
#'   )
#'   measure_retention_method(program, "B", "water-ACN", 0.5, 0.25)
#' }
#' fractions <- c(A = 0.2, B = 0.25, C = 0.3, D = 0.35, E = 0.4)
#' scouting <- Map(example_method, names(fractions), fractions)
#' example_fit <- function(analyte, ln_k0, error) {
#'   adjusted <- 0.5 * exp(ln_k0 - 8 * fractions)
#'   observations <- data.frame(
#'     run_id = paste0(analyte, names(fractions)), method_id = names(fractions),
#'     method_revision = "method-v1", analyte_id = analyte,
#'     source_id = "constructed", assignment_revision = "review-1",
#'     feature_id = "peak", status = "observed", time_unit = "min",
#'     location = 0.5 + adjusted + error,
#'     fwhm_min = sqrt(8 * log(2)) * (0.5 + adjusted) / 80 * (1 + error)
#'   )
#'   measure_retention_width_fit(
#'     measure_retention_fit(observations, scouting, loss = "minutes")
#'   )
#' }
#' fits <- list(
#'   example_fit("target", 4, c(0.02, -0.02, 0.01, -0.01, 0.01)),
#'   example_fit("impurity", 4.13, c(-0.01, 0.02, -0.02, 0.01, 0.01))
#' )
#' candidates <- list(example_method("weak", 0.24), example_method("strong", 0.38))
#' result <- measure_separation_probability(
#'   fits, candidates, c("target", "impurity"), seed = 1
#' )
#' result$summary[c("method_id", "nominal_resolution", "probability")]
#' @export
measure_separation_probability <- function(
  fits,
  methods,
  expected_analytes,
  seed,
  min_resolution = 1.5,
  draws = 500,
  clock = NULL,
  include_residual = TRUE
) {
  if (inherits(methods, "measure_retention_method")) {
    methods <- list(methods)
  }
  fits <- .separation_fits(fits, expected_analytes)
  rlang::check_number_whole(seed)
  rlang::check_number_whole(draws, min = 100)
  rlang::check_number_decimal(min_resolution, allow_infinite = FALSE)
  if (min_resolution <= 0) {
    cli::cli_abort("{.arg min_resolution} must be positive and finite.")
  }
  rlang::check_bool(include_residual)
  training <- lapply(fits, function(fit) {
    .retention_profiles(fit$retention$methods)
  })
  profiles <- lapply(training, function(x) .retention_profiles(methods, x))[[1]]
  timing <- c(profiles[[1]]$hold_up_time, profiles[[1]]$dwell_time)
  spread <- .separation_clock(clock, fits, timing)

  # The first row holds the fitted values. The others are draws.
  sample <- withr::with_seed(
    seed,
    .separation_draws(fits, draws, timing, spread, include_residual)
  )
  peaks <- Map(
    function(fit, profile, sample) {
      .separation_peaks(fit, profile, sample, profiles)
    },
    fits,
    training,
    sample
  )
  parts <- lapply(seq_along(profiles), function(i) {
    .separation_score(lapply(peaks, `[[`, i), profiles[[i]], min_resolution)
  })
  tables <- purrr::list_transpose(parts, simplify = FALSE)
  c(
    lapply(tables, function(x) {
      out <- purrr::list_rbind(x)
      out$evidence <- rep("predicted", nrow(out))
      out
    }),
    list(
      settings = list(
        seed = seed,
        draws = draws,
        min_resolution = min_resolution,
        include_residual = include_residual,
        clock = if (!is.null(clock)) tidy(clock),
        package_version = as.character(utils::packageVersion("measure"))
      )
    )
  )
}

.separation_fits <- function(
  fits,
  expected_analytes,
  call = rlang::caller_env()
) {
  rlang::local_error_call(call)
  expected <- unname(expected_analytes)
  if (
    !is.character(expected) ||
      !is.null(dim(expected)) ||
      length(expected) < 2L ||
      anyNA(expected) ||
      !all(nzchar(trimws(expected))) ||
      anyDuplicated(expected)
  ) {
    cli::cli_abort(
      "{.arg expected_analytes} must contain at least two distinct, non-empty character IDs."
    )
  }
  if (
    !is.list(fits) ||
      length(fits) != length(expected) ||
      !all(vapply(fits, inherits, logical(1), "measure_retention_width_fit"))
  ) {
    cli::cli_abort(
      "Supply exactly one {.cls measure_retention_width_fit} per expected analyte."
    )
  }
  ids <- vapply(fits, function(x) x$retention$analyte_id, character(1))
  if (!setequal(ids, expected)) {
    cli::cli_abort(
      "The width fits must contain exactly one fit for each {.arg expected_analytes} ID."
    )
  }
  rlang::set_names(fits[match(expected, ids)], expected)
}

.separation_clock <- function(
  clock,
  fits,
  timing,
  call = rlang::caller_env()
) {
  if (is.null(clock)) {
    return(NULL)
  }
  if (!inherits(clock, "measure_retention_clock_fit")) {
    cli::cli_abort(
      "Supply a result of {.fn measure_retention_clock_fit} in {.arg clock}.",
      call = call
    )
  }
  same <- isTRUE(all.equal(timing, clock$clock$estimate, tolerance = 1e-8)) &&
    all(names(fits) %in% names(clock$fits)) &&
    all(vapply(
      names(fits),
      function(id) {
        isTRUE(all.equal(
          fits[[id]]$retention$coefficients,
          clock$fits[[id]]$coefficients
        ))
      },
      logical(1)
    ))
  if (!same) {
    cli::cli_abort(
      "Make the width fits from {.code clock$fits} and use the fitted times in {.arg methods}.",
      call = call
    )
  }
  if (clock$clock$std_error[[1]] > clock$clock$estimate[[1]] / 5) {
    cli::cli_abort(
      c(
        "The hold-up time is too uncertain to draw from.",
        i = "Its standard error is more than a fifth of its value. Measure it and hold it fixed."
      ),
      call = call
    )
  }
  clock[c("covariance", "sensitivity")]
}

# A symmetric square root works for a covariance with no spread in some
# direction, such as a constant that was held.
.separation_normal <- function(n, covariance) {
  parts <- eigen(covariance, symmetric = TRUE)
  root <- parts$vectors %*%
    (sqrt(pmax(parts$values, 0)) * t(parts$vectors))
  matrix(stats::rnorm(n * ncol(covariance)), n) %*% root
}

.separation_draws <- function(fits, n, timing, spread, include_residual) {
  shift <- matrix(0, n + 1L, 2L)
  if (!is.null(spread)) {
    shift[-1, ] <- .separation_normal(n, spread$covariance)
    shift[, 2] <- pmax(shift[, 2], -timing[[2]])
  }
  lapply(rlang::set_names(names(fits)), function(id) {
    fit <- fits[[id]]
    retention <- fit$retention
    estimate <- retention$coefficients
    p <- length(estimate)
    theta <- matrix(0, n + 1L, 3L)
    theta[, seq_len(p)] <- rep(estimate, each = n + 1L)
    theta[-1, seq_len(p)] <- theta[-1, seq_len(p)] +
      .separation_normal(n, retention$covariance)
    if (!is.null(spread)) {
      theta[, seq_len(p)] <- theta[, seq_len(p)] +
        shift %*% t(spread$sensitivity[[id]])
    }
    floor <- fit$floor_fwhm %||% 0
    varied <- if (floor > 0) {
      .separation_normal(n, fit$covariance)
    } else {
      cbind(stats::rnorm(n, sd = fit$std_error), 0)
    }
    # Always draw the scatter, so the parameters don't depend on this choice.
    scatter <- cbind(
      stats::rnorm(n, sd = retention$sigma),
      stats::rnorm(n, sd = fit$sigma)
    )
    list(
      theta = theta,
      hold_up = timing[[1]] + shift[, 1],
      dwell = timing[[2]] + shift[, 2],
      offset = c(0, varied[, 1]),
      floor = c(0, varied[, 2]),
      scatter = rbind(0, scatter * include_residual)
    )
  })
}

# One analyte on every program, as a list of tables with one row per draw.
.separation_peaks <- function(fit, training, sample, profiles) {
  size <- nrow(sample$theta)
  run <- function(profiles, program, row, extend = 0) {
    .retention_batch(
      .retention_batch_grid(profiles, extend),
      program,
      sample$theta[row, , drop = FALSE],
      sample$hold_up[row],
      sample$dwell[row]
    )
  }
  # Changing the retention coefficients changes the nominal training widths.
  # Refit the width model so that it still matches the measured ones.
  runs <- fit$retention$runs[fit$diagnostics$width_used, ]
  index <- vctrs::vec_match(
    runs[c("method_id", "method_revision")],
    .retention_keys(training)
  )
  distinct <- unique(index)
  rows <- expand.grid(program = seq_along(distinct), row = seq_len(size))
  nominal <- matrix(
    log(run(training[distinct], rows$program, rows$row)$width),
    ncol = size
  )
  width <- .separation_width_fit(
    fit,
    nominal[match(index, distinct), , drop = FALSE],
    log(runs$fwhm_min)
  )
  offset <- width$offset + sample$offset
  floor <- pmax(0, width$floor + sample$floor)

  log_loss <- !identical(fit$retention$loss, "minutes")
  lapply(profiles, function(profile) {
    # Follow a peak past the end of the window as far as a timing error could
    # bring it back. The window applies to the time with its error.
    end <- max(profile$time)
    last <- profile$fraction[[length(profile$fraction)]]
    early <- -sample$scatter[, 1]
    if (log_loss) {
      early <- early *
        sample$hold_up *
        drop(exp(sample$theta %*% c(1, -last, last^2)))
    }
    # A draw outside the numerical range is marked by the transport itself.
    reach <- min(1e6, max(0, early[is.finite(early)]))
    peak <- run(list(profile), rep(1L, size), seq_len(size), reach)
    # A log residual acts like a change in ln_k0.
    late <- sample$scatter[, 1] *
      (if (log_loss) peak$coefficients[, "ln_k0"] else 1)
    time <- peak$time + late
    time[!is.na(time) & (time <= 0 | time > end)] <- NA_real_
    width <- sqrt((peak$width * exp(offset))^2 + floor^2) *
      exp(sample$scatter[, 2])
    lost <- is.na(time)
    support <- fit$retention$support
    outside <- peak$mean_fraction < support[[1]] - 1e-12 |
      peak$mean_fraction > support[[2]] + 1e-12 |
      peak$width < fit$support[[1]] * (1 - 1e-10) |
      peak$width > fit$support[[2]] * (1 + 1e-10)
    list(
      time = time,
      width = ifelse(lost, NA_real_, width),
      failed = peak$numerical | (!lost & !is.finite(width)),
      extrapolated = !lost & outside %in% TRUE,
      increasing_k = !lost &
        (2 * sample$theta[, 3] * peak$highest > sample$theta[, 2]) %in% TRUE
    )
  })
}

# Width parameters for each draw. `nominal` has one row per measured width and
# one column per draw, on a log scale. The first column is the fit itself.
.separation_width_fit <- function(fit, nominal, measured) {
  size <- ncol(nominal)
  floor <- fit$floor_fwhm %||% 0
  if (floor == 0) {
    # A draw can lose a scouting peak. Its offset then uses the other rows only.
    offset <- colMeans(measured - nominal, na.rm = TRUE)
    return(list(offset = offset, floor = rep(0, size)))
  }
  # Gauss-Newton on the log offset and log floor, all draws together.
  offset <- rep(fit$log_multiplier, size)
  height <- rep(log(floor), size)
  lost <- is.na(nominal)
  open <- colSums(!lost) >= 3L
  settled <- rep(FALSE, size)
  for (iteration in seq_len(50L)) {
    plate <- sweep(nominal, 2, offset, `+`)
    level <- matrix(height, nrow(nominal), size, byrow = TRUE)
    share <- stats::plogis(2 * (plate - level))
    error <- measured -
      (pmax(plate, level) + 0.5 * log1p(exp(-2 * abs(plate - level))))
    share[lost] <- 0
    error[lost] <- 0
    rest <- (1 - share) * !lost
    aa <- colSums(share^2)
    ab <- colSums(share * rest)
    bb <- colSums(rest^2)
    a <- colSums(share * error)
    b <- colSums(rest * error)
    determinant <- aa * bb - ab^2
    move <- cbind(bb * a - ab * b, aa * b - ab * a) / determinant
    largest <- pmax(abs(move[, 1]), abs(move[, 2]))
    settled <- is.finite(largest) & largest < 1e-9
    if (all(settled | !open)) {
      break
    }
    # A long step can overshoot when one term is small.
    move <- move * pmin(1, 1 / largest)
    move[!is.finite(move) | settled | !open] <- 0
    offset <- offset + move[, 1]
    height <- height + move[, 2]
  }
  height <- exp(height)
  # The full search handles draws whose best floor is zero.
  for (i in which(!settled)) {
    kept <- !lost[, i]
    refit <- tryCatch(
      .retention_fit_floor(exp(nominal[kept, i]), exp(measured[kept])),
      error = function(error) list(offset = NA_real_, floor = NA_real_)
    )
    offset[[i]] <- refit$offset
    height[[i]] <- refit$floor
  }
  list(offset = offset, floor = height)
}

.separation_score <- function(peaks, profile, min_resolution) {
  gather <- function(field) {
    matrix(unlist(lapply(peaks, `[[`, field)), ncol = length(peaks))
  }
  ids <- names(peaks)
  time <- gather("time")
  width <- gather("width")
  failed <- rowSums(gather("failed")) > 0
  complete <- !failed & rowSums(is.na(time)) == 0
  extrapolated <- gather("extrapolated")
  increasing <- gather("increasing_k")

  # Sort each complete draw by time, then compare neighbors.
  rows <- which(complete)
  critical <- rep(NA_real_, nrow(time))
  limiting <- rep(NA_character_, nrow(time))
  if (length(rows)) {
    p <- length(ids)
    index <- cbind(rep(rows, each = p), rep(seq_len(p), length(rows)))
    index <- index[
      order(index[, 1], time[index], match(ids, sort(ids))[index[, 2]]),
    ]
    sorted <- matrix(time[index], nrow = p)
    widths <- matrix(width[index], nrow = p)
    names <- matrix(index[, 2], nrow = p)
    first <- seq_len(p - 1L)
    resolution <- sqrt(2 * log(2)) *
      (sorted[-1L, , drop = FALSE] - sorted[first, , drop = FALSE]) /
      (widths[-1L, , drop = FALSE] + widths[first, , drop = FALSE])
    lowest <- max.col(-t(resolution), ties.method = "first")
    at <- cbind(lowest, seq_along(rows))
    critical[rows] <- resolution[at]
    pair <- cbind(names[at], names[cbind(lowest + 1L, seq_along(rows))])
    limiting[rows] <- paste(
      pmin(pair[, 1], pair[, 2]),
      pmax(pair[, 1], pair[, 2])
    )
  }

  key <- list(
    method_id = profile$method_id,
    method_revision = profile$method_revision
  )
  drawn <- -1L
  n <- nrow(time) - 1L
  scores <- critical[drawn]
  passed <- sum(scores >= min_resolution, na.rm = TRUE)
  probability <- passed / n
  # A draw without a resolution sorts below every other one.
  bounds <- stats::quantile(
    ifelse(is.na(scores), -Inf, scores),
    c(0.05, 0.5, 0.95),
    names = FALSE,
    type = 1
  )
  bounds[!is.finite(bounds)] <- NA_real_
  summary <- tibble::tibble(
    !!!key,
    draws = n,
    passed = passed,
    probability = probability,
    mc_std_error = sqrt(probability * (1 - probability) / n),
    min_resolution = min_resolution,
    nominal_resolution = critical[[1]],
    resolution_q05 = bounds[[1]],
    resolution_median = bounds[[2]],
    resolution_q95 = bounds[[3]],
    not_eluted = sum(!complete[drawn] & !failed[drawn]),
    failed = sum(failed[drawn]),
    n_extrapolated = sum(extrapolated[1, ]),
    extrapolated_share = mean(rowSums(extrapolated[drawn, , drop = FALSE]) > 0),
    increasing_k_share = mean(rowSums(increasing[drawn, , drop = FALSE]) > 0)
  )

  # A gradient on which no draw is complete has no limiting pair.
  counts <- sort(table(limiting[drawn]), decreasing = TRUE)
  members <- strsplit(as.character(names(counts)), " ", fixed = TRUE)
  member <- function(i) ids[as.integer(vapply(members, `[[`, character(1), i))]
  pairs <- tibble::tibble(
    !!!key,
    analyte_1 = member(1L),
    analyte_2 = member(2L),
    limiting_share = as.numeric(counts) / n
  )
  range <- apply(time[drawn, , drop = FALSE], 2, function(x) {
    if (all(is.na(x))) {
      return(c(NA_real_, NA_real_))
    }
    stats::quantile(x, c(0.05, 0.95), na.rm = TRUE, names = FALSE)
  })
  list(
    summary = summary,
    pairs = pairs,
    peaks = tibble::tibble(
      !!!key,
      analyte_id = ids,
      retention_time = time[1, ],
      fwhm_min = width[1, ],
      time_q05 = range[1, ],
      time_q95 = range[2, ],
      eluted_share = colMeans(!is.na(time[drawn, , drop = FALSE])),
      extrapolated_share = colMeans(extrapolated[drawn, , drop = FALSE]),
      increasing_k_share = colMeans(increasing[drawn, , drop = FALSE])
    ),
    draws = tibble::tibble(
      !!!key,
      draw = seq_len(n),
      critical_resolution = scores
    )
  )
}
