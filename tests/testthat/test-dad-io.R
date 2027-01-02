test_that("every kind of result reads back unchanged", {
  settings <- measure_dad_settings(
    windows = data.frame(window_id = "pair", start = 2, end = 4.5),
    deconvolve = list(shape = "gaussian")
  )
  run <- function(...) {
    list(data = dad_pair(...), times = dad_times(), wavelengths = dad_waves())
  }
  batch <- measure_dad_batch(list(a = run(), b = run(same = TRUE)), settings)
  objects <- list(
    batch,
    batch$runs$a,
    batch$runs$a$signal,
    batch$runs$b$results$pair,
    measure_dad_peaks(batch$runs$a$signal),
    measure_dad_deconvolve(
      dad_acquisition(dad_pair(), offsets = c(0, 0)),
      time_range = c(2, 4.5),
      shape = "gaussian"
    )
  )
  for (object in objects) {
    path <- withr::local_tempfile()
    write_measure_dad_evidence(object, path)
    expect_identical(read_measure_dad_evidence(path), object)
  }
})

test_that("a failed run keeps its message", {
  batch <- measure_dad_batch(
    list(a = function() stop("cannot read this file")),
    measure_dad_settings()
  )
  path <- withr::local_tempfile()
  write_measure_dad_evidence(batch, path)
  again <- read_measure_dad_evidence(path)
  expect_identical(conditionMessage(again$errors$a), "cannot read this file")
})

test_that("plain tables are there for other software", {
  x <- dad_fit(dad_pair(same = TRUE))
  path <- withr::local_tempfile()
  write_measure_dad_evidence(x, path)
  components <- utils::read.csv(file.path(path, "components.csv"))
  expect_identical(components$status, "ambiguous_count")
  expect_identical(components$usable, FALSE)
  candidates <- utils::read.csv(file.path(path, "candidates.csv"))
  expect_identical(candidates$n_components, x$candidates$n_components)
})

test_that("changed, missing and added files are found", {
  path <- withr::local_tempfile()
  write_measure_dad_evidence(dad_fit(dad_pair()), path)
  expect_error(
    write_measure_dad_evidence(dad_fit(dad_pair()), path),
    "already exists"
  )
  file <- file.path(path, "components.csv")
  text <- readLines(file)
  writeLines(sub("resolved", "RESOLVED", text), file)
  expect_error(read_measure_dad_evidence(path), "components.csv")
  unlink(file)
  expect_error(read_measure_dad_evidence(path), "missing or extra")
  expect_error(read_measure_dad_evidence(tempdir()), "does not exist")
  expect_error(write_measure_dad_evidence(1, path), "DAD result")
})

test_that("a bundle cannot create objects of other classes", {
  path <- withr::local_tempfile()
  write_measure_dad_evidence(dad_prepare(dad_pair()), path)
  file <- file.path(path, "state.json")
  text <- paste(readLines(file), collapse = "\n")
  text <- gsub("measure_dad_signal", "function_like_class", text)
  writeLines(text, file)
  manifest <- file.path(path, "manifest.json")
  old <- jsonlite::read_json(manifest)$files
  entry <- Filter(function(f) f$file == "state.json", old)[[1]]
  writeLines(
    sub(entry$sha256, .dad_file_digest(file), readLines(manifest)),
    manifest
  )
  expect_error(read_measure_dad_evidence(path), "state|class|hold")
})
