#' Fit the LC clock along with retention
#'
#' How long does the mobile phase take to pass through the column? How long
#' does a solvent change take to reach it? Estimate one or both times from
#' the scouting runs of every analyte on one LC system. All analytes share the
#' clock. Each keeps its own retention coefficients.
#'
#' @param observations Training rows as for [measure_retention_fit()]. Stack
#'   the analytes. Supply at most one row per analyte and run, with the same
#'   method revision across analytes in a run.
#' @param methods One [measure_retention_method()] per method ID and revision
#'   in `observations`, all on one LC system. Their timing constants are
#'   the starting point for an estimated constant and the fixed value for a
#'   held one. The detector delay is always held.
#' @param estimate Constants to estimate: `"dwell_time"` (the default),
#'   `"hold_up_time"` or both.
#' @param held_std_error Standard error, in minutes, of the constant you hold.
#'   Use it when you measured that constant. It widens the uncertainty
#'   of the estimated constant and doesn't change the estimate. Leave it at zero
#'   when you estimate both.
#' @param model,slope_bounds,fit_revision Passed to [measure_retention_fit()]
#'   for every analyte. The loss is always in minutes, because the clock is
#'   shared across analytes on that scale.
#' @param x,object A `measure_retention_clock_fit`.
#' @param type Return the clock (`"clock"`), the retention coefficients of all
#'   analytes (`"coefficients"`) or the evidence per input run (`"runs"`).
#' @param ... Reserved for future use.
#'
#' @details
#' **Measure the hold-up time if you can.** An injection of an unretained
#' compound gives it directly. A retention law is an approximation, and
#' a free clock absorbs part of its error. The result then predicts well with
#' times that no column has. Fit both the linear and quadratic laws. If their
#' clocks differ by more than their standard errors, treat both as effective
#' values for prediction, not as properties of the instrument. The
#' [model comparison](https://jameshwade.github.io/measure/articles/howto-lc-models.html)
#' shows this on measured data.
#'
#' Detector delay and hold-up time both shift every peak. Only their
#' different effects on retention separate them, so declare the detector delay
#' and don't expect these data to check it. Isocratic runs carry no information
#' on dwell time. Neither do peaks that leave during the initial hold.
#'
#' The fit minimizes squared differences between measured and predicted
#' detector times over all analytes, with equal weight per peak. It starts
#' at the clock in `methods` and again at other clocks. It
#' stops with an error of class `measure_retention_calibration_error` if
#' * the programs carry no information on an estimated constant
#' * the best clock is on a limit. Dwell time cannot be negative. The hold-up
#'   time must leave every observed peak after column and detector transit.
#' * a different clock explains the data nearly as well.
#'
#' Peaks from one program share its timing errors and its error in the
#' retention law. The clock's standard errors treat programs, not peaks, as
#' independent. They approximate the spread you would see by leaving out one
#' program at a time, and include the uncertainty in the retention coefficients
#' and `held_std_error`. With few programs a standard error is itself uncertain
#' and can be too small by chance. None of them covers an error in the law that
#' affects every program alike.
#'
#' @return A `measure_retention_clock_fit` containing
#'   * `clock`: a tibble with one row per constant, its `estimate` and
#'     `std_error` in minutes and whether it was `estimated`
#'   * `covariance`: the covariance of the two constants
#'   * `methods`: the input methods with the fitted clock
#'   * `fits`: one [measure_retention_fit()] per analyte at the fitted clock,
#'     named by analyte. Their standard errors are conditional on the clock.
#'   * `sensitivity`: per analyte, the change in each coefficient per minute
#'     of change in each constant.
#'
#'   Use the fitted times in [measure_retention_method()] when you describe a
#'   new program. `summary()` reports the correlation between the constants, the
#'   condition number of the clock's Jacobian, the number of runs and the timing
#'   errors.
#'
#' @seealso [measure_retention_timing()] compares clocks you choose on
#'   programs left out of the fit.
#'
#' @examples
#' scout <- function(id, start, end, dwell = 0.5) {
#'   b <- c(start, end)
#'   program <- measure_gradient_program(
#'     data.frame(time = c(0, 12), A = 1 - b, B = b),
#'     flow_rate = 0.5, temperature = 30,
#'     column_id = "C18", instrument_id = "LC", method_id = id
#'   )
#'   measure_retention_method(program, "B", "water-ACN", 0.5, dwell)
#' }
#' start <- c(0.05, 0.1, 0.2, 0.3, 0.1, 0.2)
#' end <- c(0.9, 0.7, 0.9, 0.6, 0.4, 0.5)
#' ids <- LETTERS[1:6]
#' truth <- Map(scout, ids, start, end, dwell = 0.8)
#' runs <- lapply(c(first = 3, second = 4), function(ln_k0) {
#'   data.frame(
#'     run_id = ids, method_id = ids, method_revision = "method-v1",
#'     source_id = "constructed", feature_id = "peak-1",
#'     assignment_revision = "v1", status = "observed", time_unit = "min",
#'     location = vapply(truth, function(x) {
#'       measure_retention_time(x, ln_k0, 9)$retention_time
#'     }, numeric(1))
#'   )
#' })
#' observations <- dplyr::bind_rows(runs, .id = "analyte_id")
#' # The methods assume 0.5 minutes of delay. The peaks were made with 0.8.
#' clock <- measure_retention_clock_fit(observations, Map(scout, ids, start, end))
#' tidy(clock)
#' summary(clock)
#' @export
measure_retention_clock_fit <- function(
  observations,
  methods,
  estimate = "dwell_time",
  held_std_error = 0,
  model = c("lss", "quadratic"),
  slope_bounds = c(0, 100),
  fit_revision = "clock-v1"
) {
  model <- rlang::arg_match(model)
  terms <- c("hold_up_time", "dwell_time")
  estimate <- rlang::arg_match(estimate, terms, multiple = TRUE)
  free <- terms %in% estimate
  .retention_scalar(held_std_error, "held_std_error", 0)
  if (all(free) && held_std_error > 0) {
    cli::cli_abort(
      "{.arg held_std_error} describes a constant you hold. Both are estimated."
    )
  }
  call <- rlang::current_env()
  profiles <- .retention_profiles(methods)
  design <- .retention_shared_runs(observations, profiles)
  start <- unlist(profiles[[1]][terms])
  used <- which(design$runs$status == "observed")
  data <- list(
    grid = .retention_batch_grid(profiles),
    program = design$index[used],
    schedule = .retention_schedule_id(profiles)[design$index[used]],
    location = design$runs$location[used],
    run_id = design$runs$run_id[used],
    rows = split(seq_along(used), design$runs$analyte_id[used])
  )
  settings <- list(
    free = free,
    upper = c(
      min(data$location) - profiles[[1]]$detector_delay,
      max(data$grid$window_end)
    ),
    lower_theta = c(-100, slope_bounds[[1]], -50),
    upper_theta = c(100, slope_bounds[[2]], 50),
    quadratic = model == "quadratic"
  )
  if (start[[1]] >= settings$upper[[1]]) {
    .retention_clock_error(
      "The hold-up time in {.arg methods} must leave every observed peak after transit."
    )
  }

  targets <- split(seq_len(nrow(design$runs)), design$runs$analyte_id)
  calibrate <- function(clock, model, theta = NULL) {
    timed <- .retention_set_clock(methods, clock)
    fit <- function(i, model) {
      rows <- targets[[i]]
      .retention_fit(
        design$runs[rows, ],
        timed[unique(design$index[rows])],
        slope_bounds = slope_bounds,
        fit_revision = fit_revision,
        model = model,
        loss = "minutes",
        start = if (!is.null(theta)) {
          .retention_clock_start(theta[i, ], model)
        },
        call = call
      )
    }
    fits <- lapply(seq_along(targets), function(i) {
      tryCatch(
        fit(i, model),
        measure_retention_calibration_error = function(error) {
          # A curved law can fit an analyte that has no admissible linear one.
          if (!settings$quadratic || model == "quadratic") {
            rlang::cnd_signal(error)
          }
          fit(i, "quadratic")
        }
      )
    })
    rlang::set_names(fits, names(targets))
  }
  best <- .retention_clock_search(data, start, settings, calibrate)

  # Refit each analyte alone at the shared clock. This returns ordinary fits
  # and checks that both routes reach the same coefficients.
  fits <- calibrate(best$clock, model, best$theta)
  for (id in names(fits)) {
    value <- sum(fits[[id]]$runs$residual^2, na.rm = TRUE)
    shared <- sum(best$state$residuals[data$rows[[id]]]^2)
    if (abs(value - shared) > 1e-4 * shared + 1e-10) {
      .retention_clock_error(
        "The shared fit and the separate fit for {.val {id}} disagree."
      )
    }
  }
  theta <- .retention_clock_theta(fits)
  state <- .retention_clock_state(data, best$clock, theta, settings)
  spread <- .retention_clock_covariance(data, state, free, held_std_error)
  names(best$clock) <- terms
  structure(
    list(
      clock = tibble::tibble(
        term = terms,
        estimate = unname(best$clock),
        std_error = sqrt(unname(diag(spread$covariance))),
        estimated = free,
        unit = "min"
      ),
      covariance = spread$covariance,
      condition_number = spread$condition_number,
      sensitivity = spread$sensitivity,
      detector_delay = profiles[[1]]$detector_delay,
      model = paste0(model, "/1"),
      fit_revision = fit_revision,
      package_version = as.character(utils::packageVersion("measure")),
      methods = .retention_set_clock(methods, best$clock),
      fits = fits
    ),
    class = "measure_retention_clock_fit"
  )
}

.retention_clock_error <- function(
  message,
  call = rlang::caller_env(),
  envir = parent.frame()
) {
  cli::cli_abort(
    message,
    class = "measure_retention_calibration_error",
    call = call,
    .envir = envir
  )
}

.retention_set_clock <- function(methods, clock) {
  lapply(methods, function(method) {
    method$hold_up_time <- clock[[1]]
    method$dwell_time <- clock[[2]]
    method
  })
}

.retention_clock_start <- function(theta, model) {
  terms <- c("ln_k0", "slope", if (model == "quadratic") "curvature")
  rlang::set_names(theta[seq_along(terms)], terms)
}

.retention_clock_theta <- function(fits) {
  t(vapply(
    fits,
    function(fit) {
      x <- fit$coefficients
      c(
        x[["ln_k0"]],
        x[["slope"]],
        if (length(x) == 3L) x[["curvature"]] else 0
      )
    },
    numeric(3)
  ))
}

# Residuals and derivatives for all observed peaks. Coefficients that leave
# their limits, or lose an observed peak, give no state.
.retention_clock_state <- function(data, clock, theta, settings) {
  if (any(t(theta) < settings$lower_theta | t(theta) > settings$upper_theta)) {
    return(NULL)
  }
  row <- rep(seq_along(data$rows), lengths(data$rows))
  row[unlist(data$rows)] <- row
  n <- length(data$location)
  out <- .retention_batch(
    data$grid,
    data$program,
    theta[row, , drop = FALSE],
    rep(clock[[1]], n),
    rep(clock[[2]], n)
  )
  if (anyNA(out$time)) {
    return(NULL)
  }
  terms <- if (settings$quadratic) 1:3 else 1:2
  list(
    residuals = data$location - out$time,
    value = sum((data$location - out$time)^2),
    coefficients = out$coefficients[, terms, drop = FALSE],
    clock = out$clock
  )
}

# Remove what each analyte's coefficients can explain.
.retention_clock_project <- function(data, state) {
  lapply(data$rows, function(i) {
    design <- qr(state$coefficients[i, , drop = FALSE], tol = 1e-10)
    if (design$rank < ncol(state$coefficients)) {
      .retention_clock_error("The detector-time Jacobian is rank deficient.")
    }
    list(
      design = design,
      clock = qr.resid(design, state$clock[i, , drop = FALSE]),
      residuals = qr.resid(design, state$residuals[i]),
      gain = sum(qr.fitted(design, state$residuals[i])^2)
    )
  })
}

# Gauss-Newton on the clock and every analyte's coefficients. Solve for the
# clock after projecting out the coefficients, then recover the coefficients.
# `near` stops a second start that reaches a known solution.
.retention_clock_descend <- function(
  data,
  clock,
  theta,
  settings,
  near = NULL
) {
  free <- settings$free
  state <- .retention_clock_state(data, clock, theta, settings)
  if (is.null(state)) {
    .retention_clock_error(
      "The starting clock must predict every observed peak inside its acquisition window."
    )
  }
  for (iteration in seq_len(300L)) {
    projected <- .retention_clock_project(data, state)
    columns <- do.call(rbind, lapply(projected, `[[`, "clock"))
    columns <- columns[, free, drop = FALSE]
    .retention_clock_information(columns, state, settings)
    design <- qr(columns)
    remaining <- unlist(lapply(projected, `[[`, "residuals"))
    gain <- sum(qr.fitted(design, remaining)^2) +
      sum(vapply(projected, `[[`, numeric(1), "gain"))
    if (sqrt(gain) <= max(1e-9, 1e-7 * sqrt(state$value))) {
      # The search may have started on a limit and stayed there.
      .retention_clock_limit(clock, settings)
      return(list(clock = clock, theta = theta, state = state))
    }

    move <- numeric(2)
    move[free] <- qr.coef(design, remaining)
    step <- matrix(0, nrow(theta), 3L)
    for (i in seq_along(projected)) {
      rows <- data$rows[[i]]
      left <- state$residuals[rows] - state$clock[rows, , drop = FALSE] %*% move
      moved <- qr.coef(projected[[i]]$design, drop(left))
      step[i, seq_along(moved)] <- moved
    }
    # Approach a limit of the clock without crossing it.
    alpha <- min(
      1,
      (0.9 * (settings$upper - clock) / move)[move > 0],
      (-0.9 * clock / move)[move < 0]
    )
    trial <- NULL
    for (halving in seq_len(30L)) {
      proposed <- clock + alpha * move
      coefficients <- theta + alpha * step
      trial <- .retention_clock_state(data, proposed, coefficients, settings)
      if (!is.null(trial) && trial$value < state$value) {
        break
      }
      trial <- NULL
      alpha <- alpha / 2
    }
    .retention_clock_limit(proposed, settings)
    if (is.null(trial)) {
      if (sqrt(gain) <= 1e-5 * sqrt(state$value)) {
        return(list(clock = clock, theta = theta, state = state))
      }
      break
    }
    clock <- proposed
    theta <- coefficients
    state <- trial
    if (!is.null(near) && all(abs(clock - near) < 1e-3)) {
      return(NULL)
    }
  }
  # An analyte with few observed peaks can ask for coefficients outside their
  # limits, which stops the search for every analyte. Name it.
  aim <- t(theta + step)
  beyond <- aim < settings$lower_theta | aim > settings$upper_theta
  ids <- names(data$rows)[colSums(beyond) > 0]
  .retention_clock_error(
    c(
      "The shared clock fit did not converge.",
      i = if (length(ids)) {
        "These programs do not determine the retention of {.val {ids}}. Add programs, or leave {cli::qty(ids)}{?it/them} out of the clock fit."
      }
    )
  )
}

.retention_clock_information <- function(columns, state, settings) {
  # Compare with the direct effect on peak times, before the retention
  # coefficients absorb any of it. A tiny remainder is roundoff.
  direct <- sqrt(colSums(state$clock[, settings$free, drop = FALSE]^2))
  kept <- sqrt(colSums(columns^2))
  lost <- kept <= 1e-7 * pmax(1, direct)
  if (any(lost)) {
    term <- c("hold_up_time", "dwell_time")[settings$free][lost]
    .retention_clock_error(
      c(
        "These programs carry no information on {.field {term}}.",
        i = "Hold it at a measured value, or add programs with different gradients."
      )
    )
  }
  condition <- .retention_clock_condition(columns)
  if (!is.finite(condition) || condition > 1e6) {
    .retention_clock_error(
      "These programs cannot separate hold-up time from dwell time."
    )
  }
}

.retention_clock_condition <- function(columns) {
  kappa(sweep(columns, 2, sqrt(colSums(columns^2)), "/"), exact = TRUE)
}

.retention_clock_limit <- function(clock, settings) {
  room <- 1e-3 * settings$upper[[1]]
  if (
    settings$free[[1]] &&
      (clock[[1]] <= room || settings$upper[[1]] - clock[[1]] <= room)
  ) {
    .retention_clock_error(
      c(
        "The best hold-up time is on a limit.",
        i = "It must be positive and leave every observed peak after transit. Measure it and hold it fixed."
      )
    )
  }
  if (settings$free[[2]] && clock[[2]] <= 1e-4) {
    .retention_clock_error(
      c(
        "The best dwell time is zero or less.",
        i = "Check the hold-up time and detector delay, or hold {.field dwell_time} at zero."
      )
    )
  }
}

.retention_clock_search <- function(data, start, settings, calibrate) {
  # Begin with the linear law. It has a fit at clocks where curvature does not.
  attempt <- function(clock, near = NULL) {
    theta <- .retention_clock_theta(calibrate(clock, "lss"))
    .retention_clock_descend(data, clock, theta, settings, near)
  }
  hold <- if (settings$free[[1]]) {
    settings$upper[[1]] * c(0.4, 0.8)
  } else {
    rep(start[[1]], 2L)
  }
  dwell <- if (settings$free[[2]]) {
    c(start[[2]] + settings$upper[[1]], start[[2]] / 2)
  } else {
    rep(start[[2]], 2L)
  }
  best <- NULL
  reason <- NULL
  for (clock in c(list(unname(start)), Map(c, hold, dwell))) {
    found <- tryCatch(
      attempt(clock, best$clock),
      measure_retention_calibration_error = identity,
      measure_retention_numerical_error = identity
    )
    if (is.null(found)) {
      next
    }
    if (inherits(found, "error")) {
      reason <- reason %||% found
      next
    }
    if (!is.null(best) && any(abs(found$clock - best$clock) >= 1e-2)) {
      values <- sort(c(found$state$value, best$state$value))
      excess <- length(data$location) * (values[[2]] / values[[1]] - 1)
      if (excess < stats::qchisq(0.95, sum(settings$free))) {
        .retention_clock_error(
          "Two different clocks explain these runs almost equally well."
        )
      }
    }
    if (is.null(best) || found$state$value < best$state$value) {
      best <- found
    }
  }
  if (is.null(best)) {
    rlang::cnd_signal(reason)
  }
  best
}

# Peaks from one program share its timing errors and its error in the
# retention law. Sum them before squaring. Scale each program's residuals to
# those it would have if it were left out of the whole fit.
.retention_clock_jackknife <- function(projected, columns, residuals, program) {
  sizes <- vapply(projected, function(x) nrow(x$clock), integer(1))
  shared <- qr.Q(qr(columns))
  own <- lapply(projected, function(x) {
    qr.Q(x$design)[, seq_len(x$design$rank), drop = FALSE]
  })
  analyte <- rep(seq_along(sizes), sizes)
  position <- unlist(lapply(sizes, seq_len))
  scores <- lapply(split(seq_along(residuals), program), function(i) {
    leverage <- tcrossprod(shared[i, , drop = FALSE])
    for (j in unique(analyte[i])) {
      same <- analyte[i] == j
      leverage[same, same] <- leverage[same, same] +
        tcrossprod(own[[j]][position[i][same], , drop = FALSE])
    }
    left <- diag(length(i)) - leverage
    if (rcond(left) < 1e-8) {
      .retention_clock_error(
        "The clock needs more programs. Without one of them the fit has no solution."
      )
    }
    drop(crossprod(columns[i, , drop = FALSE], solve(left, residuals[i])))
  })
  do.call(rbind, scores)
}

.retention_clock_covariance <- function(data, state, free, held_std_error) {
  projected <- .retention_clock_project(data, state)
  order <- unlist(data$rows)
  all_columns <- do.call(rbind, lapply(projected, `[[`, "clock"))
  columns <- all_columns[, free, drop = FALSE]
  bread <- chol2inv(chol(crossprod(columns)))
  # Copies of one schedule under other method keys are not new programs.
  schedule <- data$schedule[order]
  spread <- .retention_clock_jackknife(
    projected,
    columns,
    state$residuals[order],
    schedule
  )
  groups <- length(unique(schedule))
  estimated <- (groups - 1) / groups * bread %*% crossprod(spread) %*% bread

  terms <- c("hold_up_time", "dwell_time")
  covariance <- matrix(0, 2, 2, dimnames = list(terms, terms))
  covariance[free, free] <- estimated
  if (!all(free)) {
    # A change in the held constant moves the estimated one by this much.
    slope <- drop(-bread %*% crossprod(columns, all_columns[, !free]))
    covariance[!free, !free] <- held_std_error^2
    covariance[free, !free] <- slope * held_std_error^2
    covariance[!free, free] <- slope * held_std_error^2
    covariance[free, free] <- estimated + slope^2 * held_std_error^2
  }
  list(
    covariance = covariance,
    condition_number = .retention_clock_condition(columns),
    sensitivity = Map(
      function(x, i) {
        change <- -qr.coef(x$design, state$clock[i, , drop = FALSE])
        dimnames(change) <- list(colnames(state$coefficients), terms)
        change
      },
      projected,
      data$rows
    )
  )
}

#' @rdname measure_retention_clock_fit
#' @export
print.measure_retention_clock_fit <- function(x, ...) {
  cat("<measure_retention_clock_fit> ", x$fit_revision, "\n", sep = "")
  for (i in seq_len(nrow(x$clock))) {
    row <- x$clock[i, ]
    cat(
      "  ",
      row$term,
      ": ",
      format(row$estimate, digits = 4),
      " min (",
      if (row$estimated) "estimated" else "held",
      ", standard error ",
      format(row$std_error, digits = 2),
      ")\n",
      sep = ""
    )
  }
  cat("  Analytes: ", length(x$fits), ", model ", x$model, "\n", sep = "")
  invisible(x)
}

#' @rdname measure_retention_clock_fit
#' @export
summary.measure_retention_clock_fit <- function(object, ...) {
  rlang::check_dots_empty()
  peaks <- purrr::list_rbind(unname(lapply(object$fits, `[[`, "runs")))
  peaks <- peaks[peaks$used, ]
  deviation <- sqrt(diag(object$covariance))
  tibble::tibble(
    hold_up_time = object$clock$estimate[[1]],
    hold_up_std_error = object$clock$std_error[[1]],
    dwell_time = object$clock$estimate[[2]],
    dwell_std_error = object$clock$std_error[[2]],
    correlation = if (all(deviation > 0)) {
      object$covariance[[1, 2]] / prod(deviation)
    } else {
      NA_real_
    },
    condition_number = object$condition_number,
    detector_delay = object$detector_delay,
    model = object$model,
    analytes = length(object$fits),
    runs = length(unique(peaks$run_id)),
    observed = nrow(peaks),
    mae = mean(abs(peaks$residual)),
    rmse = sqrt(mean(peaks$residual^2))
  )
}

#' @rdname measure_retention_clock_fit
#' @export
tidy.measure_retention_clock_fit <- function(
  x,
  type = c("clock", "coefficients", "runs"),
  ...
) {
  rlang::check_dots_empty()
  type <- rlang::arg_match(type)
  if (type == "clock") {
    return(x$clock)
  }
  parts <- lapply(x$fits, tidy, type = type)
  if (type == "coefficients") {
    return(purrr::list_rbind(parts, names_to = "analyte_id"))
  }
  purrr::list_rbind(unname(parts))
}
