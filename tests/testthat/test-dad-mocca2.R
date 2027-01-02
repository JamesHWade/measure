# These run the real Python package. CI installs the version in
# tools/dad/requirements.txt and sets MEASURE_REQUIRE_MOCCA2.

mocca2_fit <- function(data, ..., shape = "bemg") {
  signal <- if (is.matrix(data)) dad_prepare(data) else data
  measure_dad_deconvolve(
    signal,
    engine = "mocca2",
    shape = shape,
    time_range = c(2, 4.5),
    ...
  )
}

test_that("the checked MOCCA2 version is installed where it is required", {
  skip_if_no_mocca2()
  engines <- measure_dad_engines(check = TRUE)
  rows <- engines[engines$engine == "mocca2", ]
  expect_true(all(rows$available))
  skip_if_not(identical(Sys.getenv("MEASURE_REQUIRE_MOCCA2"), "true"))
  expect_identical(unique(rows$version), .mocca2_qualified)
})

test_that("MOCCA2 resolves a known pair, and both engines agree", {
  skip_if_no_mocca2()
  data <- dad_pair()
  x <- mocca2_fit(data)
  expect_identical(x$status, "resolved")
  truth <- c(sum(dad_band(250)), 0.6 * sum(dad_band(290))) * 0.1 * sqrt(2 * pi)
  expect_equal(unname(x$components$total_area), truth, tolerance = 0.03)
  native <- dad_fit(data, shape = "bemg")
  for (j in 1:2) {
    a <- x$profiles[, j]
    b <- native$profiles[, j]
    expect_gt(sum(a * b) / sqrt(sum(a^2) * sum(b^2)), 0.995)
  }
})

test_that("a MOCCA2 result names its version and every setting", {
  skip_if_no_mocca2()
  x <- mocca2_fit(dad_pair(), seed = 7)
  expect_identical(x$engine$name, "mocca2")
  expect_identical(x$engine$version, x$engine$versions[["mocca2"]])
  expect_in(
    c("measure", "mocca2", "numpy", "scipy", "scikit-learn", "python"),
    names(x$engine$versions)
  )
  expect_identical(x$engine$data_scaled_to, 1000)
  expect_identical(x$settings$seed, 7L)
  expect_true(is.na(x$settings$max_iter))
  path <- withr::local_tempfile()
  write_measure_dad_evidence(x, path)
  expect_identical(read_measure_dad_evidence(path), x)
})

test_that("identical spectra stay unresolved with MOCCA2 too", {
  skip_if_no_mocca2()
  x <- mocca2_fit(dad_pair(same = TRUE))
  expect_false(x$usable)
  expect_identical(x$supported_counts, 1:2)
})

test_that("every listed shape and refinement runs", {
  skip_if_no_mocca2()
  engines <- measure_dad_engines()
  for (shape in engines$shape[engines$engine == "mocca2"]) {
    x <- mocca2_fit(dad_pair(), shape = shape, n_components = 2)
    expect_gt(x$r_squared, 0.99)
  }
  free <- mocca2_fit(
    dad_pair(),
    profile_refinement = "nonnegative",
    n_components = 2
  )
  expect_true(all(free$profiles >= 0))
  expect_gt(free$r_squared, 0.99)
})

test_that("the units of the signal do not change a MOCCA2 fit", {
  skip_if_no_mocca2()
  data <- dad_pair()
  areas <- function(factor) {
    mocca2_fit(data * factor)$components$total_area / factor
  }
  # Powers of two change the unit without rounding a single value.
  expect_equal(areas(2^-10), areas(2^17), tolerance = 1e-12)
})

test_that("a fit is repeatable and leaves R's random numbers alone", {
  skip_if_no_mocca2()
  withr::local_seed(1)
  before <- .Random.seed
  first <- mocca2_fit(dad_pair())
  expect_identical(.Random.seed, before)
  expect_identical(mocca2_fit(dad_pair()), first)
})

test_that("uneven scans are refused with the way out", {
  skip_if_no_mocca2()
  keep <- sort(withr::with_seed(1, sample(length(dad_times()), 150)))
  uneven <- measure_dad_prepare(
    dad_pair()[keep, ],
    dad_times()[keep],
    dad_waves()
  )
  expect_error(mocca2_fit(uneven), "evenly spaced")
})

test_that("a MOCCA2 error becomes a failed result", {
  skip_if_no_mocca2()
  local_mocked_bindings(.mocca2_fit = function(...) stop("python broke"))
  x <- mocca2_fit(dad_pair())
  expect_identical(x$status, "failed")
  expect_match(x$candidates$message[1], "python broke")
})

test_that("a warning that MOCCA2 did not converge blocks the result", {
  skip_if_no_mocca2()
  fit <- .mocca2_fit
  local_mocked_bindings(.mocca2_fit = function(...) {
    out <- fit(...)
    out$converged <- FALSE
    out$message <- "The optimizer failed to converge"
    out
  })
  expect_identical(mocca2_fit(dad_pair())$status, "not_converged")
})

test_that("another MOCCA2 version is noted in the result", {
  skip_if_no_mocca2()
  local_mocked_bindings(.mocca2_qualified = "0.0.0")
  x <- mocca2_fit(dad_pair())
  expect_in("engine_version_not_checked", x$conditions$condition)
  expect_true(x$usable)
})

test_that("MOCCA2 baselines agree with the native ones", {
  skip_if_no_mocca2()
  times <- dad_times()
  drift <- outer(0.2 + 0.03 * times - 0.004 * times^2, dad_band(260, 60))
  clean <- dad_pair(sd = 0)
  for (method in c("als", "arpls", "flatfit")) {
    x <- dad_prepare(
      dad_pair() + drift,
      baseline = method,
      baseline_engine = "mocca2"
    )
    expect_lt(sqrt(mean((x$matrix - clean)^2)), 0.01)
    expect_identical(x$baseline$engine, "mocca2")
    expect_identical(x$baseline$engine_version, .mocca2_version())
  }
  expect_error(
    dad_prepare(
      clean,
      baseline = "linear",
      baseline_engine = "mocca2"
    ),
    "no linear baseline"
  )
})

test_that("MOCCA2 peak picking finds the same peaks", {
  skip_if_no_mocca2()
  run <- dad_prepare(dad_pair(gap = 1.5))
  native <- measure_dad_peaks(run)
  found <- measure_dad_peaks(run, engine = "mocca2")
  expect_equal(
    found$peaks$apex_time[found$peaks$kept],
    native$peaks$apex_time[native$peaks$kept],
    tolerance = 0.01
  )
  expect_identical(nrow(found$windows), 2L)
})

test_that("common spectra can be refitted with MOCCA2", {
  skip_if_no_mocca2()
  runs <- lapply(c(a = 0.5, b = 1, c = 2), function(amount) {
    list(
      data = dad_pair(first = amount),
      times = dad_times(),
      wavelengths = dad_waves()
    )
  })
  batch <- measure_dad_batch(
    runs,
    measure_dad_settings(
      windows = data.frame(start = 2, end = 4.5),
      deconvolve = list(engine = "mocca2", response_wavelength = 268)
    )
  )
  tracks <- measure_correspondence(measure_dad_observations(batch))
  refined <- measure_dad_refine(batch, tracks, "r1")
  expect_in("refined", refined$changes$outcome)
  expect_equal(
    refined$changes$area_after,
    refined$changes$area_before,
    tolerance = 0.05
  )
})

test_that("a wrong shape is caught with MOCCA2, and the right one is found", {
  skip_if_no_mocca2()
  peak <- function(center, tail) {
    y <- peak_model_value(
      bemg_peak_model(),
      dad_times(),
      list(
        height = 1,
        center = center,
        width = 0.08,
        tau_left = 0.01,
        tau_right = tail
      )
    )
    y / max(y)
  }
  # MOCCA2 called this resolved with an area 18% off.
  data <- outer(peak(3, 0.25), dad_band(250)) +
    outer(0.5 * peak(3.5, 0.2), dad_band(285)) +
    dad_noise()
  fit <- function(shape) {
    dad_fit(data, shape = shape, engine = "mocca2", time_range = c(2, 5.5))
  }
  wrong <- fit("fraser_suzuki")
  expect_false(wrong$usable)
  expect_true(any(
    c("shapes_disagree", "count_not_settled") %in% wrong$conditions$condition
  ))
  right <- fit("auto")
  expect_identical(right$status, "resolved")
  expect_identical(right$settings$shape, "bemg")
})
