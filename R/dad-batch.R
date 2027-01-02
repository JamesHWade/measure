# ==============================================================================
# One set of DAD settings for a single run and for a batch
# ==============================================================================

#' Settings for DAD processing, and files that hold them
#'
#' Collects the arguments of [measure_dad_prepare()], [measure_dad_peaks()] and
#' [measure_dad_deconvolve()] in one object. [measure_dad_process()] applies it to
#' one run and [measure_dad_batch()] to many, so a preview and the batch cannot
#' drift apart.
#'
#' @param prepare,peaks,deconvolve Named lists of arguments for the three
#'   functions. Leave out the data and anything that differs between runs, such
#'   as `run_id` or `blank`.
#' @param windows Optional data frame with `start` and `end`, and optionally
#'   `window_id`. Each row is one peak window, used for every run. Without it,
#'   [measure_dad_peaks()] finds the windows in each run.
#' @param settings A result of `measure_dad_settings()`.
#' @param path A file ending in `.json`.
#'
#' @return `measure_dad_settings()` and `read_measure_dad_settings()` return a
#'   `measure_dad_settings` object. `write_measure_dad_settings()` returns `path`
#'   invisibly.
#' @family dad-analysis
#' @examples
#' settings <- measure_dad_settings(
#'   prepare = list(baseline = "arpls"),
#'   windows = data.frame(window_id = "pair", start = 1.2, end = 3),
#'   deconvolve = list(shape = "gaussian", response_wavelength = 260)
#' )
#' path <- tempfile(fileext = ".json")
#' write_measure_dad_settings(settings, path)
#' identical(read_measure_dad_settings(path), settings)
#' @export
measure_dad_settings <- function(
  prepare = list(),
  peaks = list(),
  windows = NULL,
  deconvolve = list()
) {
  prepare <- .dad_check_arguments(
    prepare,
    "prepare",
    setdiff(
      names(formals(measure_dad_prepare)),
      c(
        "data",
        "times",
        "wavelengths",
        "...",
        "run_id",
        "sample_id",
        "saturated",
        "blank"
      )
    )
  )
  peaks <- .dad_check_arguments(
    peaks,
    "peaks",
    setdiff(names(formals(measure_dad_peaks)), "data")
  )
  deconvolve <- .dad_check_arguments(
    deconvolve,
    "deconvolve",
    setdiff(
      names(formals(measure_dad_deconvolve)),
      c("data", "...", "time_range")
    )
  )
  if (!is.null(windows)) {
    if (length(peaks) > 0L) {
      cli::cli_abort(
        "{.arg peaks} finds windows, so it has no use when {.arg windows} is given."
      )
    }
    windows <- .dad_check_windows(windows)
  }
  structure(
    list(
      prepare = prepare,
      peaks = peaks,
      windows = windows,
      deconvolve = deconvolve
    ),
    class = "measure_dad_settings"
  )
}

.dad_check_arguments <- function(
  x,
  arg,
  allowed,
  call = rlang::caller_env()
) {
  if (!is.list(x) || (length(x) > 0L && !rlang::is_named(x))) {
    cli::cli_abort("{.arg {arg}} must be a named list.", call = call)
  }
  bad <- c(setdiff(names(x), allowed), names(x)[duplicated(names(x))])
  if (length(bad) > 0L) {
    cli::cli_abort(
      "{.arg {arg}} cannot set {.arg {bad}}.",
      call = call
    )
  }
  x
}

.dad_check_windows <- function(windows, call = rlang::caller_env()) {
  rlang::check_data_frame(windows, call = call)
  if (!all(c("start", "end") %in% names(windows)) || nrow(windows) == 0L) {
    cli::cli_abort(
      "{.arg windows} needs at least one row, with {.field start} and {.field end}.",
      call = call
    )
  }
  ids <- as.character(
    windows[["window_id"]] %||% sprintf("W%d", seq_len(nrow(windows)))
  )
  start <- as.double(windows$start)
  end <- as.double(windows$end)
  if (!all(is.finite(c(start, end))) || any(start >= end)) {
    cli::cli_abort(
      "Every window needs a finite {.field start} below its {.field end}.",
      call = call
    )
  }
  if (anyNA(ids) || !all(nzchar(ids)) || anyDuplicated(ids)) {
    cli::cli_abort("{.field window_id} must be unique.", call = call)
  }
  tibble::tibble(window_id = ids, start = start, end = end)
}

#' @rdname measure_dad_settings
#' @export
write_measure_dad_settings <- function(settings, path) {
  .dad_check_settings(settings)
  rlang::check_string(path, allow_empty = FALSE)
  .dad_write_json(
    list(
      format = "measure-dad-settings",
      version = 1L,
      settings = .dad_encode(settings)
    ),
    path
  )
  invisible(path)
}

#' @rdname measure_dad_settings
#' @export
read_measure_dad_settings <- function(path) {
  rlang::check_string(path, allow_empty = FALSE)
  file <- .dad_read_json(path, "measure-dad-settings")
  settings <- .dad_decode(file$settings)
  .dad_check_settings(settings, "path")
  # Check again: the file may have been edited.
  do.call(measure_dad_settings, unclass(settings))
}

.dad_check_settings <- function(
  settings,
  arg = "settings",
  call = rlang::caller_env()
) {
  if (!inherits(settings, "measure_dad_settings")) {
    cli::cli_abort(
      "{.arg {arg}} must hold the result of {.fn measure_dad_settings}.",
      call = call
    )
  }
}

#' @export
print.measure_dad_settings <- function(x, ...) {
  cat("<measure_dad_settings>\n")
  show <- function(values) {
    if (length(values) == 0L) {
      return("defaults")
    }
    toString(paste0(
      names(values),
      " = ",
      vapply(values, function(v) paste(format(unlist(v)), collapse = " "), "")
    ))
  }
  cat("  Prepare:    ", show(x$prepare), "\n", sep = "")
  if (is.null(x$windows)) {
    cat("  Windows:    found in each run, ", show(x$peaks), "\n", sep = "")
  } else {
    cat(
      "  Windows:    ",
      toString(paste0(
        x$windows$window_id,
        " (",
        x$windows$start,
        " to ",
        x$windows$end,
        ")"
      )),
      "\n",
      sep = ""
    )
  }
  cat("  Deconvolve: ", show(x$deconvolve), "\n", sep = "")
  invisible(x)
}

#' Process one DAD run or a batch with the same settings
#'
#' `measure_dad_process()` prepares one run, finds or takes its peak windows, and
#' decomposes each window. `measure_dad_batch()` does that for many runs. A run
#' that fails is recorded with its error and the others continue.
#'
#' @param data One run: a matrix, a [measure_acquisition()], or a list of
#'   arguments for [measure_dad_prepare()] (for example `data`, `times`,
#'   `wavelengths` and `sample_id`).
#' @param settings A result of [measure_dad_settings()].
#' @param run_id Name of the run. An acquisition has its own.
#' @param runs A named list of runs. The names become run IDs. An element may
#'   also be a function without arguments that returns a run, so that reading a
#'   damaged file fails for that run only.
#' @param blank A prepared blank from [measure_dad_prepare()]. For a batch,
#'   either one blank for all runs or a list of blanks named by run. Runs not
#'   named in the list get none.
#'
#' @return `measure_dad_process()` returns a `measure_dad_run`:
#'
#'   * `run_id`, `signal` (the whole prepared run), `peaks` (`NULL` with declared
#'     windows), `windows`, `settings`.
#'   * `results`: one [measure_dad_deconvolve()] result per window.
#'   * `summary`: one row per window, with `status`, `usable`, `n_components`,
#'     `supported_counts` and `message`. An error in one window gives the status
#'     `"error"`.
#'
#'   `measure_dad_batch()` returns a `measure_dad_batch`: `runs` (those that
#'   finished), `summary` (all runs), `errors` (the condition of each failed run)
#'   and `settings`.
#' @family dad-analysis
#' @examples
#' times <- seq(0, 4, by = 0.02)
#' wavelengths <- seq(220, 320, by = 4)
#' make_run <- function(amount) {
#'   list(
#'     data = amount * outer(
#'       dnorm(times, 2, 0.1), dnorm(wavelengths, 260, 15)
#'     ),
#'     times = times, wavelengths = wavelengths
#'   )
#' }
#' settings <- measure_dad_settings(
#'   windows = data.frame(start = 1, end = 3),
#'   deconvolve = list(shape = "gaussian")
#' )
#' measure_dad_process(make_run(1), settings, run_id = "preview")
#'
#' batch <- measure_dad_batch(
#'   list(a = make_run(1), b = make_run(2), broken = matrix(NA_real_, 9, 9)),
#'   settings
#' )
#' batch
#' @export
measure_dad_process <- function(
  data,
  settings = measure_dad_settings(),
  run_id = NULL,
  blank = NULL
) {
  .dad_check_settings(settings)
  supplied <- if (is.list(data) && !inherits(data, "measure_acquisition")) {
    data
  } else {
    list(data = data)
  }
  if (!is.null(run_id)) {
    supplied$run_id <- run_id
  }
  clash <- intersect(names(supplied), names(settings$prepare))
  if (length(clash) > 0L) {
    cli::cli_abort(
      "The run and the settings both give {.arg {clash}}."
    )
  }
  if (!is.null(blank)) {
    supplied$blank <- blank
  }
  signal <- do.call(measure_dad_prepare, c(supplied, settings$prepare))
  peaks <- NULL
  windows <- settings$windows
  if (is.null(windows)) {
    peaks <- do.call(measure_dad_peaks, c(list(data = signal), settings$peaks))
    windows <- peaks$windows[c("window_id", "start", "end")]
  }

  fits <- lapply(seq_len(nrow(windows)), function(i) {
    tryCatch(
      do.call(
        measure_dad_deconvolve,
        c(
          list(data = signal, time_range = c(windows$start[i], windows$end[i])),
          settings$deconvolve
        )
      ),
      # A missing backend fails every window alike, so stop at once.
      measure_dad_engine_unavailable = function(e) rlang::cnd_signal(e),
      error = identity
    )
  })
  names(fits) <- windows$window_id
  rows <- lapply(names(fits), function(id) {
    .dad_summary_row(signal$source$run_id, id, fits[[id]])
  })
  results <- fits[!vapply(fits, inherits, logical(1), "error")]

  structure(
    list(
      run_id = signal$source$run_id,
      signal = signal,
      peaks = peaks,
      windows = windows,
      results = results,
      summary = dplyr::bind_rows(c(list(.dad_empty_summary()), rows)),
      settings = settings
    ),
    class = "measure_dad_run"
  )
}

.dad_empty_summary <- function() {
  tibble::tibble(
    run_id = character(),
    window_id = character(),
    status = character(),
    usable = logical(),
    n_components = integer(),
    supported_counts = list(),
    message = character()
  )
}

.dad_summary_row <- function(run_id, window_id, result) {
  failed <- inherits(result, "error")
  tibble::tibble(
    run_id = run_id,
    window_id = window_id,
    status = if (failed) "error" else result$status,
    usable = !failed && result$usable,
    n_components = if (failed) NA_integer_ else result$n_components,
    supported_counts = list(if (failed) integer() else result$supported_counts),
    message = if (failed) {
      cli::ansi_strip(conditionMessage(result))
    } else {
      paste(
        result$conditions$detail[result$conditions$blocks],
        collapse = " "
      )
    }
  )
}

#' @rdname measure_dad_process
#' @export
measure_dad_batch <- function(
  runs,
  settings = measure_dad_settings(),
  blank = NULL
) {
  .dad_check_settings(settings)
  if (
    !is.list(runs) ||
      length(runs) == 0L ||
      !rlang::is_named(runs) ||
      anyDuplicated(names(runs))
  ) {
    cli::cli_abort("{.arg runs} must be a list with unique names.")
  }
  shared <- is.null(blank) || inherits(blank, "measure_dad_signal")
  if (!shared) {
    if (!is.list(blank) || !rlang::is_named(blank)) {
      cli::cli_abort(
        "{.arg blank} must be one prepared blank, or a list named by run."
      )
    }
    unknown <- setdiff(names(blank), names(runs))
    if (length(unknown) > 0L) {
      cli::cli_abort("{.arg blank} names unknown run{?s} {.val {unknown}}.")
    }
  }
  if (identical(settings$deconvolve$engine, "mocca2")) {
    .mocca2()
  }

  done <- lapply(names(runs), function(id) {
    tryCatch(
      {
        run <- runs[[id]]
        if (is.function(run)) {
          run <- run()
        }
        measure_dad_process(
          run,
          settings,
          run_id = id,
          blank = if (shared) blank else blank[[id]]
        )
      },
      error = identity
    )
  })
  names(done) <- names(runs)
  failed <- vapply(done, inherits, logical(1), "error")
  rows <- lapply(names(done), function(id) {
    run <- done[[id]]
    if (inherits(run, "error")) {
      return(.dad_summary_row(id, NA_character_, run))
    }
    if (nrow(run$summary) > 0L) {
      return(run$summary)
    }
    row <- .dad_summary_row(
      id,
      NA_character_,
      simpleError("No peak was found.")
    )
    row$status <- "no_peaks"
    row
  })
  structure(
    list(
      runs = done[!failed],
      summary = dplyr::bind_rows(rows),
      errors = done[failed],
      settings = settings
    ),
    class = "measure_dad_batch"
  )
}

#' @export
print.measure_dad_run <- function(x, ...) {
  cat("<measure_dad_run> ", x$run_id %|NA|% "not named", "\n", sep = "")
  print(x$summary[c(
    "window_id",
    "status",
    "usable",
    "n_components",
    "message"
  )])
  invisible(x)
}

#' @export
print.measure_dad_batch <- function(x, ...) {
  cat("<measure_dad_batch>\n")
  cat(
    "  Runs:     ",
    length(x$runs),
    " finished, ",
    length(x$errors),
    " failed\n",
    sep = ""
  )
  cat(
    "  Windows:  ",
    sum(x$summary$usable),
    " usable, ",
    sum(!x$summary$usable),
    " not usable\n",
    sep = ""
  )
  print(x$summary[c(
    "run_id",
    "window_id",
    "status",
    "n_components",
    "message"
  )])
  invisible(x)
}

#' @export
tidy.measure_dad_run <- function(x, type = c("components", "windows"), ...) {
  if (rlang::arg_match(type) == "windows") {
    return(x$summary)
  }
  dplyr::bind_rows(lapply(names(x$results), function(id) {
    fit <- x$results[[id]]
    dplyr::bind_cols(
      tibble::tibble(
        run_id = rep(x$run_id, fit$n_components),
        window_id = id,
        status = fit$status
      ),
      fit$components
    )
  }))
}

#' @export
tidy.measure_dad_batch <- function(x, type = c("components", "windows"), ...) {
  if (rlang::arg_match(type) == "windows") {
    return(x$summary)
  }
  dplyr::bind_rows(lapply(unname(x$runs), tidy))
}
