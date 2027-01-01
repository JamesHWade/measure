dad_settings <- function(...) {
  measure_dad_settings(
    prepare = list(units = c(time = "min", wavelength = "nm")),
    windows = data.frame(window_id = "pair", start = 2, end = 4.5),
    deconvolve = list(shape = "gaussian", response_wavelength = 268),
    ...
  )
}
dad_run <- function(data) {
  list(data = data, times = dad_times(), wavelengths = dad_waves())
}

test_that("a preview and the batch give the same result", {
  settings <- dad_settings()
  preview <- measure_dad_process(dad_run(dad_pair()), settings, run_id = "a")
  batch <- measure_dad_batch(list(a = dad_run(dad_pair())), settings)
  expect_identical(batch$runs$a, preview)
  expect_identical(tidy(batch), tidy(preview))
})

test_that("one bad run does not lose the others", {
  batch <- measure_dad_batch(
    list(
      good = dad_run(dad_pair()),
      missing = dad_run(replace(dad_pair(), 5, NA)),
      unread = function() stop("cannot read this file"),
      unresolved = function() dad_run(dad_pair(same = TRUE)),
      short = list(data = matrix(1, 5, 3))
    ),
    dad_settings()
  )
  expect_named(batch$runs, c("good", "unresolved", "short"))
  expect_named(batch$errors, c("missing", "unread"))
  expect_identical(
    batch$summary$status,
    c("resolved", "error", "error", "ambiguous_count", "error")
  )
  expect_match(batch$summary$message[3], "cannot read this file")
  expect_identical(batch$summary$supported_counts[[4]], 1:2)
  expect_output(print(batch), "2 failed")
})

test_that("windows are found when none are given", {
  settings <- measure_dad_settings(
    peaks = list(min_snr = 20),
    deconvolve = list(shape = "gaussian")
  )
  run <- measure_dad_process(dad_run(dad_pair()), settings, run_id = "a")
  expect_identical(nrow(run$windows), 1L)
  expect_identical(run$summary$status, "resolved")
  empty <- measure_dad_batch(list(a = dad_run(dad_noise())), settings)
  expect_identical(empty$summary$status, "no_peaks")
})

test_that("each run gets only the blank that names it", {
  drift <- outer(0.1 * dad_times(), rep(1, length(dad_waves())))
  blank <- measure_dad_prepare(
    drift,
    dad_times(),
    dad_waves(),
    run_id = "blank"
  )
  runs <- list(a = dad_run(dad_pair() + drift), b = dad_run(dad_pair()))
  batch <- measure_dad_batch(runs, dad_settings(), blank = list(a = blank))
  expect_identical(batch$runs$a$signal$blank$source$run_id, "blank")
  expect_null(batch$runs$b$signal$blank)
  expect_identical(batch$summary$status, c("resolved", "resolved"))
  expect_error(
    measure_dad_batch(runs, dad_settings(), blank = list(z = blank)),
    "unknown run"
  )
})

test_that("settings survive a file, and an edited file is checked", {
  settings <- measure_dad_settings(
    prepare = list(
      baseline = "als",
      baseline_p = 0.01,
      bands = list(a = c(240, 260), b = c(280.1, 300)),
      units = c(time = "min")
    ),
    peaks = list(min_snr = 1 / 3, split_threshold = NULL),
    deconvolve = list(n_components = "auto", max_components = 3)
  )
  path <- withr::local_tempfile(fileext = ".json")
  write_measure_dad_settings(settings, path)
  expect_identical(read_measure_dad_settings(path), settings)

  text <- sub("max_components", "max_compnents", readLines(path))
  writeLines(text, path)
  expect_error(read_measure_dad_settings(path), "max_compnents")
})

test_that("settings refuse what differs between runs", {
  expect_error(measure_dad_settings(prepare = list(run_id = "a")), "run_id")
  expect_error(measure_dad_settings(prepare = list(blank = 1)), "blank")
  expect_error(
    measure_dad_settings(deconvolve = list(time_range = c(1, 2))),
    "time_range"
  )
  expect_error(
    measure_dad_settings(windows = data.frame(start = 2, end = 1)),
    "below"
  )
  expect_error(
    measure_dad_settings(
      windows = data.frame(window_id = "a", start = 1:2, end = 3:4)
    ),
    "unique"
  )
  expect_error(measure_dad_batch(list(matrix(1))), "unique names")
  expect_error(
    measure_dad_process(
      c(dad_run(dad_pair()), list(baseline = "als")),
      measure_dad_settings(prepare = list(baseline = "als"))
    ),
    "both give"
  )
})
