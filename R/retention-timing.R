#' Compare LC timing assumptions across scouting programs
#'
#' How sensitive are peak predictions to the delay before a gradient
#' reaches the column? Compare combinations of column hold-up and inlet
#' delay in minutes. Each combination applies to every analyte. Refit a
#' separate retention model per analyte with one group of
#' programs left out at a time.
#'
#' @param observations Training rows as for [measure_retention_fit()], with
#'   a nonempty character `fold_id` for each run. You can stack multiple
#'   analytes. Supply at most one row per analyte and run, with the same
#'   method revision and fold across analytes in a run. Reserve independent
#'   test runs outside this table.
#' @param methods One [measure_retention_method()] per method ID and revision
#'   represented in the training data. Use a single LC system. Each candidate
#'   replaces the common `hold_up_time` and `dwell_time` for this comparison
#'   only. The programs and detector delay stay fixed.
#' @param candidates Data frame with unique, nonempty character `candidate_id`
#'   and distinct pairs of positive `hold_up_time` and nonnegative `dwell_time`
#'   in minutes.
#' @param model,loss Retention law and fitting loss passed to
#'   [measure_retention_fit()]. Use the same choices for every fold
#'   and candidate. The comparison score is always in minutes.
#' @param x,object A `measure_retention_timing` result.
#' @param type Return one row per candidate (`"scores"`) or all out-of-fold
#'   predictions in candidate order, then input row order (`"predictions"`).
#' @param ... Reserved for future use.
#'
#' @details
#' Choose at least two folds before comparing errors. Keep replicates and
#' related runs together. Identical time and strong solvent fraction vectors
#' must share a fold, even across different method IDs. Group equivalent
#' programs with different knot representations yourself. Every prediction
#' uses only the other folds to estimate the coefficients, with the default
#' slope bounds of [measure_retention_fit()].
#'
#' The score is mean absolute error (`mae`) in minutes, pooled over observed
#' peaks. Analytes with more observations have more weight. A candidate
#' receives no score if a fit fails or an observed peak lacks a prediction.
#' Missing, unresolved, failed and censored observations stay in the output
#' and contribute no error. Inspect all scores, including ties. To evaluate
#' a chosen scenario, construct methods with those timings and refit on all
#' training runs before predicting new programs.
#'
#' This profiles predictive sensitivity. Several timings can explain the
#' same data. For instance, keeping the sum of column and detector transit
#' fixed lets a change in column hold-up be absorbed by the fitted intercept.
#' Isocratic runs alone give no information on gradient delay. Use independent
#' measurements to establish instrument constants.
#'
#' @return A `measure_retention_timing` object containing the original
#'   `observations` and `methods`, `scores` and `predictions`. `summary()` and
#'   `tidy()` report the number of observed and compared peaks and the
#'   `complete` or `incomplete` score status. `tidy(x, "predictions")` retains
#'   the observed status, estimated time, residual (observed minus predicted)
#'   and `prediction_status` (`eluted`, `not_eluted`, `fit_failed` or
#'   `numerical_error`). A failed fit or numerical error withholds that
#'   analyte's predictions for the fold. Check `problem` for the reason.
#'
#' @examples
#' scout <- function(id, start) {
#'   b <- c(start, 0.9)
#'   program <- measure_gradient_program(
#'     data.frame(time = c(0, 12), A = 1 - b, B = b),
#'     flow_rate = 0.5, temperature = 30,
#'     column_id = "C18", instrument_id = "LC", method_id = id
#'   )
#'   measure_retention_method(program, "B", "water-ACN", 0.5, 0.25)
#' }
#' methods <- Map(scout, LETTERS[1:6], seq(0.05, 0.3, by = 0.05))
#' times <- vapply(methods, function(x) {
#'   measure_retention_time(x, 4, 8)$retention_time
#' }, numeric(1))
#' runs <- data.frame(
#'   run_id = paste0("r", 1:6), method_id = LETTERS[1:6],
#'   method_revision = "method-v1", source_id = "constructed",
#'   analyte_id = "target", feature_id = "peak-1", assignment_revision = "v1",
#'   status = "observed", location = times, time_unit = "min",
#'   fold_id = rep(c("early", "late"), each = 3)
#' )
#' scenarios <- data.frame(
#'   candidate_id = c("immediate", "delayed"),
#'   hold_up_time = 0.5, dwell_time = c(0, 0.25)
#' )
#' timing <- measure_retention_timing(runs, methods, scenarios)
#' summary(timing)
#' tidy(timing, "predictions")
#' @export
measure_retention_timing <- function(
  observations,
  methods,
  candidates,
  model = c("lss", "quadratic"),
  loss = c("log", "minutes")
) {
  model <- rlang::arg_match(model)
  loss <- rlang::arg_match(loss)
  profiles <- .retention_profiles(methods)
  candidates <- .retention_candidates(candidates)
  design <- .retention_folds(observations, profiles)
  runs <- design$runs
  folds <- lapply(
    vctrs::vec_group_loc(runs[c("analyte_id", "fold_id")])$loc,
    function(test) {
      i <- test[[1]]
      train <- which(
        runs$analyte_id == runs$analyte_id[[i]] &
          runs$fold_id != runs$fold_id[[i]]
      )
      list(train = train, test = test)
    }
  )
  scores <- candidates
  scores$model <- paste0(model, "/1")
  scores$loss <- loss
  scores$detector_delay <- profiles[[1]]$detector_delay
  scores$observed <- sum(runs$status == "observed")
  predictions <- lapply(seq_len(nrow(candidates)), function(i) {
    scenario <- candidates[i, ]
    timed <- lapply(methods, function(method) {
      method$hold_up_time <- scenario$hold_up_time
      method$dwell_time <- scenario$dwell_time
      method
    })
    .retention_assess_folds(
      runs,
      timed,
      design$index,
      folds,
      scenario$candidate_id,
      model,
      loss
    )
  })
  scores$compared <- vapply(
    predictions,
    function(x) sum(!is.na(x$residual)),
    integer(1)
  )
  scores$mae <- vapply(
    predictions,
    function(x) {
      if (!all(is.na(x$problem)) || !any(x$status == "observed")) {
        return(NA_real_)
      }
      mean(abs(x$residual[x$status == "observed"]))
    },
    numeric(1)
  )
  scores$status <- ifelse(is.na(scores$mae), "incomplete", "complete")
  structure(
    list(
      observations = observations,
      methods = methods,
      scores = scores,
      predictions = purrr::list_rbind(predictions)
    ),
    class = "measure_retention_timing"
  )
}

.retention_candidates <- function(candidates) {
  rlang::check_data_frame(candidates)
  cols <- c("candidate_id", "hold_up_time", "dwell_time")
  if (
    !nrow(candidates) ||
      anyDuplicated(names(candidates)) ||
      !all(cols %in% names(candidates))
  ) {
    cli::cli_abort("Supply at least one timing candidate with {.field {cols}}.")
  }
  grid <- tibble::as_tibble(candidates)[cols]
  id <- grid$candidate_id
  if (
    !is.character(id) ||
      !is.null(dim(id)) ||
      anyNA(id) ||
      !all(nzchar(trimws(id))) ||
      anyDuplicated(id)
  ) {
    cli::cli_abort(
      "Supply unique, nonempty character {.field candidate_id} values."
    )
  }
  if (
    !.retention_numeric(grid$hold_up_time) ||
      any(grid$hold_up_time <= 0) ||
      !.retention_numeric(grid$dwell_time) ||
      any(grid$dwell_time < 0) ||
      anyDuplicated(grid[-1])
  ) {
    cli::cli_abort(
      "Use distinct pairs of positive {.field hold_up_time} and nonnegative {.field dwell_time}."
    )
  }
  grid
}

# The same solvent schedule can appear under several method keys.
.retention_schedule_id <- function(profiles) {
  schedules <- lapply(profiles, function(x) {
    list(as.numeric(x$time), as.numeric(x$fraction))
  })
  vctrs::vec_group_id(schedules)
}

.retention_folds <- function(observations, profiles) {
  rlang::check_data_frame(observations)
  if (
    !nrow(observations) ||
      anyDuplicated(names(observations)) ||
      !all(c("analyte_id", "fold_id") %in% names(observations))
  ) {
    cli::cli_abort(
      "Supply training observations with {.field analyte_id} and {.field fold_id}."
    )
  }
  runs <- tibble::as_tibble(observations)
  fold <- runs$fold_id
  if (
    !is.character(fold) ||
      !is.null(dim(fold)) ||
      anyNA(fold) ||
      !all(nzchar(trimws(fold))) ||
      length(unique(fold)) < 2L
  ) {
    cli::cli_abort(
      "Supply at least two nonempty character groups in {.field fold_id}."
    )
  }
  index <- .retention_shared_runs(runs, profiles)$index
  group <- .retention_schedule_id(profiles)[index]
  if (any(fold != fold[match(group, group)])) {
    cli::cli_abort("Keep all runs of the same program in one fold.")
  }
  list(runs = runs, index = index)
}

# Several analytes measured on the same runs of one LC system.
.retention_shared_runs <- function(
  observations,
  profiles,
  call = rlang::caller_env()
) {
  rlang::local_error_call(call)
  rlang::check_data_frame(observations)
  if (
    !nrow(observations) ||
      anyDuplicated(names(observations)) ||
      !"analyte_id" %in% names(observations)
  ) {
    cli::cli_abort("Supply training observations with {.field analyte_id}.")
  }
  runs <- tibble::as_tibble(observations)
  for (rows in vctrs::vec_group_loc(runs$analyte_id)$loc) {
    .retention_observations(runs[rows, ], call = call)
  }
  keys <- runs[c("method_id", "method_revision")]
  index <- vctrs::vec_match(keys, .retention_keys(profiles))
  if (
    anyNA(index) ||
      length(unique(index)) != length(profiles) ||
      any(index != index[match(runs$run_id, runs$run_id)])
  ) {
    cli::cli_abort("Match all methods and revisions, with one method per run.")
  }
  ends <- vapply(profiles, function(x) max(x$time), numeric(1))
  if (any(runs$location <= 0 | runs$location > ends[index], na.rm = TRUE)) {
    cli::cli_abort(
      "Observed times must be positive and inside the analytical window."
    )
  }
  list(runs = runs, index = index)
}

.retention_assess_folds <- function(
  runs,
  methods,
  index,
  folds,
  candidate_id,
  model,
  loss
) {
  out <- runs[c(
    "run_id",
    "analyte_id",
    "method_id",
    "method_revision",
    "source_id",
    "assignment_revision",
    "feature_id",
    "fold_id",
    "status",
    "time_unit",
    "location"
  )]
  out$candidate_id <- candidate_id
  out$model <- paste0(model, "/1")
  out$loss <- loss
  out$predicted <- NA_real_
  out$prediction_status <- "fit_failed"
  out$problem <- NA_character_
  for (fold in folds) {
    train <- fold$train
    test <- fold$test
    if (sum(runs$status[train] == "observed") < 3L) {
      out$problem[test] <- "Fewer than three observed training times."
      next
    }
    assessed <- unique(index[test])
    result <- tryCatch(
      {
        fit <- measure_retention_fit(
          runs[train, ],
          methods[unique(index[train])],
          model = model,
          loss = loss
        )
        stats::predict(fit, methods[assessed])
      },
      measure_retention_calibration_error = identity,
      measure_retention_numerical_error = identity
    )
    if (inherits(result, "error")) {
      if (inherits(result, "measure_retention_numerical_error")) {
        out$prediction_status[test] <- "numerical_error"
      }
      out$problem[test] <- conditionMessage(result)
      next
    }
    rows <- match(index[test], assessed)
    out$predicted[test] <- result$retention_time[rows]
    out$prediction_status[test] <- result$status[rows]
  }
  out$residual <- out$location - out$predicted
  out
}

#' @rdname measure_retention_timing
#' @export
print.measure_retention_timing <- function(x, ...) {
  cat("<measure_retention_timing>\n")
  print(x$scores)
  invisible(x)
}

#' @rdname measure_retention_timing
#' @export
summary.measure_retention_timing <- function(object, ...) {
  rlang::check_dots_empty()
  object$scores
}

#' @rdname measure_retention_timing
#' @importFrom generics tidy
#' @export
tidy.measure_retention_timing <- function(
  x,
  type = c("scores", "predictions"),
  ...
) {
  rlang::check_dots_empty()
  type <- rlang::arg_match(type)
  x[[type]]
}
