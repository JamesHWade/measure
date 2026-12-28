test_that("every concrete recipe step reports measure", {
  methods <- getNamespaceInfo(asNamespace("measure"), "S3methods")
  # Runtime S3 registrations can turn this into a list matrix.
  generics <- as.character(methods[, 1])
  registered <- as.character(methods[, 2])
  classes <- function(generic) {
    registered[generics == generic & startsWith(registered, "step_")]
  }
  steps <- classes("prep")
  expect_contains(steps, "step_measure_align_icoshift")
  expect_setequal(classes("required_pkgs"), steps)

  for (name in steps) {
    step <- structure(
      list(algorithm = "prominence", model = "gaussian"),
      class = c(name, "step")
    )
    expect_true("measure" %in% recipes::required_pkgs(step), info = name)
  }
})

test_that("discovery uses the constructed class and its selected backend", {
  rec <- recipes::recipe(~., data = data.frame(x = 1:3))
  alias <- step_measure_normalize_istd(rec, 1, 2)$steps[[1]]
  expect_s3_class(alias, "step_measure_normalize_peak")
  expect_setequal(recipes::required_pkgs(alias), c("measure", "purrr"))

  backends <- list(
    dtw = step_measure_align_dtw(rec),
    ptw = step_measure_align_ptw(rec),
    wavethresh = step_measure_smooth_wavelet(rec),
    prospectr = step_measure_savitzky_golay(rec),
    reticulate = step_measure_baseline_py(rec, method = "asls"),
    multiway = step_measure_parafac(rec) |> step_measure_tucker()
  )
  for (pkg in names(backends)) {
    spec <- backends[[pkg]]
    for (step in spec$steps) {
      expect_setequal(recipes::required_pkgs(step), c("measure", pkg))
    }
    expect_setequal(recipes::required_pkgs(spec), c("recipes", "measure", pkg))
  }
})

test_that("discovery reports only selected peak providers even if absent", {
  register_peak_algorithm("test_detector", identity, "measure.test.detector")
  withr::defer(unregister_peak_algorithm("test_detector"))
  register_peak_model("test_shape", gaussian_peak_model, "measure.test.shape")
  withr::defer(unregister_peak_model("test_shape"))

  rec <- recipes::recipe(~., data = data.frame(x = 1:3))
  core <- rec |>
    step_measure_peaks_detect(algorithm = "cwt") |>
    step_measure_peaks_deconvolve(model = "auto")
  expect_setequal(recipes::required_pkgs(core), c("recipes", "measure"))

  extended <- rec |>
    step_measure_peaks_detect(algorithm = "test_detector") |>
    step_measure_peaks_deconvolve(model = c("gaussian", "test_shape"))
  expect_setequal(
    recipes::required_pkgs(extended),
    c("recipes", "measure", "measure.test.detector", "measure.test.shape")
  )
  model <- new_peak_model("test_shape", 1L, "height")
  expect_setequal(
    recipes::required_pkgs(step_measure_peaks_deconvolve(rec, model = model)),
    c("recipes", "measure", "measure.test.shape")
  )
})

test_that("a fresh worker can prep and bake with just the discovered packages", {
  # Do not substitute a stale installation for a development checkout.
  path <- getNamespaceInfo(asNamespace("measure"), "path")
  skip_if_not(
    file.exists(file.path(path, "Meta", "package.rds")),
    "needs an installed package"
  )

  x <- 0:100
  peak <- exp(-0.5 * ((x - 40) / 4)^2)
  data <- tibble::tibble(
    signal = new_measure_list(list(
      new_measure_tbl(x, peak),
      new_measure_tbl(x, c(0, peak[-101]))
    ))
  )
  standards <- data.frame(carbon = c(10, 12), location = c(20, 60))
  spec <- recipes::recipe(~., data = data) |>
    step_measure_align_icoshift(
      reference = "first",
      intervals = 1L,
      max_shift = 3L,
      co_shift = FALSE
    ) |>
    step_measure_peaks_detect(min_height = 0.2, min_prominence = 0.2) |>
    step_measure_retention_index(standards = standards)
  for (step in spec$steps) {
    expect_identical(recipes::required_pkgs(step), "measure")
  }

  # Load dependencies before unserializing any objects with namespace references.
  bootstrap <- withr::local_tempfile()
  input <- withr::local_tempfile()
  output <- withr::local_tempfile()
  saveRDS(
    list(libs = .libPaths(), packages = recipes::required_pkgs(spec)),
    bootstrap
  )
  saveRDS(list(spec = spec, data = data), input)
  worker <- test_path("fixtures", "recipe-worker.R")
  log <- system2(
    file.path(R.home("bin"), "Rscript"),
    c("--vanilla", shQuote(c(worker, bootstrap, input, output))),
    stdout = TRUE,
    stderr = TRUE
  )
  expect_null(attr(log, "status"), info = paste(log, collapse = "\n"))
  expect_equal(readRDS(output), c(1100, 1100))
})
