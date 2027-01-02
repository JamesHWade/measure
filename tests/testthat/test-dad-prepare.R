test_that("the raw array, units and every operation are kept", {
  data <- dad_pair()
  x <- dad_prepare(
    data,
    run_id = "run-1",
    sample_id = "sample-1",
    time_range = c(2, 4),
    wavelength_range = c(230, 300),
    bands = list(low = c(240, 260), high = c(280, 300)),
    baseline = "linear"
  )
  expect_s3_class(x, "measure_dad_signal")
  expect_identical(x$raw$matrix, data)
  expect_identical(x$source$run_id, "run-1")
  expect_identical(x$units[["value"]], "mAU")
  expect_identical(
    x$operations$operation,
    c("read", "crop", "combine bands", "subtract baseline")
  )
  expect_identical(x$operations$step, 1:4)
  expect_true(all(nchar(x$operations$sha256) == 64L))
  # The raw rows and columns behind each prepared value.
  expect_equal(x$raw$times[x$time_index], x$times)
  expect_equal(range(x$raw$wavelengths[x$wavelength_index[[1]]]), c(240, 260))
  cols <- x$wavelength_index[[2]]
  expect_equal(
    x$matrix[, 2] + x$baseline$values[, 2],
    rowMeans(data[x$time_index, cols])
  )
})

test_that("nothing changes unless it is asked for", {
  data <- dad_pair()
  x <- dad_prepare(data)
  expect_identical(x$matrix, data)
  expect_identical(x$operations$operation, "read")
  expect_true(all(is.na(x$saturated)))
})

test_that("coordinates come from names and are sorted with the data", {
  data <- matrix(1:12 + 0, 4, dimnames = list(4:1, c(300, 200, 250)))
  x <- measure_dad_prepare(data)
  expect_identical(x$times, c(1, 2, 3, 4))
  expect_identical(x$wavelengths, c(200, 250, 300))
  expect_identical(x$matrix, unname(data)[4:1, c(2, 3, 1)])
  expect_identical(x$time_index, 4:1)
})

test_that("grids, units and arguments are checked", {
  data <- matrix(1, 5, 3)
  expect_error(measure_dad_prepare(data, c(1, 1, 2, 3, 4)), "duplicate")
  expect_error(measure_dad_prepare(data, 1:4), "5 finite numbers")
  expect_error(measure_dad_prepare(data, units = c(tim = "min")), "units")
  expect_error(measure_dad_prepare("a"), "numeric matrix")
  expect_error(measure_dad_prepare(data, time_range = c(1, 2)), "at least 3")
  expect_error(measure_dad_prepare(data, time_range = c(4, 2)), "increasing")
  expect_error(measure_dad_prepare(data, wavelength_range = c(8, 9)), "fall in")
  expect_error(measure_dad_prepare(data, saturated = TRUE), "shape")
  expect_error(
    measure_dad_prepare(data, bands = list(a = c(1, 2)), wavelength_grid = 1),
    "not both"
  )
})

test_that("missing cells stop, or are filled only when asked", {
  data <- outer(1:6 + 0, 1:3)
  data[3, 2] <- NA
  expect_error(measure_dad_prepare(data), "1 cell of the array is missing")
  x <- measure_dad_prepare(data, missing = "interpolate")
  expect_equal(x$matrix[3, 2], 6)
  expect_true(is.na(x$raw$matrix[3, 2]))
  expect_identical(x$operations$settings[[2]]$n_filled, 1L)
  data[1, 2] <- NA
  expect_error(measure_dad_prepare(data, missing = "interpolate"), "edge")
})

test_that("a blank must be an identified, compatible and untouched run", {
  drift <- outer(0.1 * dad_times(), rep(1, length(dad_waves())))
  data <- dad_pair() + drift
  blank <- dad_prepare(drift, run_id = "blank-1", detector_id = "DAD1")
  x <- dad_prepare(data, run_id = "s", detector_id = "DAD1", blank = blank)
  expect_equal(x$matrix, dad_pair())
  expect_identical(x$blank$source$run_id, "blank-1")
  expect_identical(x$blank$sha256, blank$raw$sha256)
  expect_match(x$operations$detail[2], "blank-1, grid: exact")

  # Fields nobody declared are named, not assumed to match.
  plain <- dad_prepare(drift, run_id = "blank-1")
  x <- dad_prepare(data, blank = plain)
  expect_identical(x$operations$settings[[2]]$not_compared, "detector")

  expect_error(dad_prepare(data, blank = drift), "name the run")
  expect_error(dad_prepare(data, blank = dad_prepare(drift)), "run_id")
  expect_error(
    dad_prepare(data, run_id = "blank-1", blank = blank),
    "are both run"
  )
  expect_error(
    dad_prepare(data, detector_id = "DAD2", blank = blank),
    "detector: DAD2 in the sample, DAD1 in the blank"
  )
  expect_error(
    dad_prepare(
      data,
      blank = measure_dad_prepare(
        drift,
        dad_times(),
        dad_waves(),
        run_id = "b",
        units = c(value = "AU")
      )
    ),
    "value: mAU in the sample, AU in the blank"
  )
  corrected <- dad_prepare(drift, run_id = "b", baseline = "linear")
  expect_error(dad_prepare(data, blank = corrected), "measured values")
})

test_that("a blank on another grid needs declared interpolation", {
  shifted <- dad_times() + 0.01
  drift <- function(t) outer(0.1 * t, rep(1, length(dad_waves())))
  blank <- measure_dad_prepare(
    drift(c(0, shifted)),
    c(0, shifted),
    dad_waves(),
    run_id = "blank"
  )
  data <- dad_pair() + drift(dad_times())
  expect_error(dad_prepare(data, blank = blank), "different grid")
  x <- dad_prepare(data, blank = blank, blank_alignment = "interpolate")
  expect_equal(x$matrix, dad_pair())
  expect_identical(x$blank$alignment, "linear interpolation")
  short <- measure_dad_prepare(
    drift(0:5),
    0:5,
    dad_waves(),
    run_id = "blank"
  )
  expect_error(
    dad_prepare(data, blank = short, blank_alignment = "interpolate"),
    "does not cover"
  )
})

test_that("resampling interpolates inside the range and never outside", {
  data <- outer(c(0, 1, 2, 4), c(1, 3))
  x <- measure_dad_prepare(
    data,
    c(0, 1, 2, 4),
    c(200, 220),
    time_grid = 1,
    wavelength_grid = c(200, 210)
  )
  expect_identical(x$times, c(0, 1, 2, 3, 4))
  expect_equal(x$matrix, outer(0:4, c(1, 2)))
  expect_error(
    measure_dad_prepare(data, c(0, 1, 2, 4), time_grid = c(1, 5)),
    "never extrapolated"
  )
})

test_that("saturation is carried through, and unchecked stays unchecked", {
  data <- dad_pair()
  x <- dad_prepare(data, saturation_limit = 0.9)
  expect_identical(x$saturated, data >= 0.9)
  x <- dad_prepare(data, saturation_limit = Inf)
  expect_false(any(x$saturated))

  mask <- matrix(NA, nrow(data), ncol(data))
  mask[121, 8] <- TRUE
  band <- dad_prepare(data, saturated = mask, bands = list(a = c(240, 260)))
  expect_true(band$saturated[121, 1])
  expect_true(is.na(band$saturated[1, 1]))
  fine <- dad_prepare(data, saturated = mask, time_grid = 0.0125)
  expect_identical(which(fine$saturated[, 8]), 240:242)
})

test_that("every baseline removes a curved drift without the peaks", {
  times <- dad_times()
  drift <- outer(0.2 + 0.03 * times - 0.004 * times^2, dad_band(260, 60))
  data <- dad_pair() + drift
  clean <- dad_pair(sd = 0)
  for (method in c("als", "arpls", "flatfit")) {
    x <- dad_prepare(data, baseline = method)
    expect_lt(sqrt(mean((x$matrix - clean)^2)), 0.01)
    expect_identical(x$baseline$method, method)
    expect_identical(x$baseline$engine, "native")
  }
  expect_error(
    dad_prepare(data, baseline = "linear", baseline_lambda = 1),
    "no `baseline_lambda`"
  )
  expect_error(
    dad_prepare(data, baseline = "arpls", baseline_p = 2),
    "no `baseline_p`"
  )
  expect_error(
    dad_prepare(data, baseline = "als", baseline_p = 2),
    "below 1"
  )
})

test_that("a dropped raw array can be verified later", {
  data <- dad_pair()
  x <- dad_prepare(data, keep_raw = FALSE)
  expect_null(x$raw$matrix)
  expect_true(measure_dad_verify(x, data, dad_times(), dad_waves()))
  changed <- data
  changed[5, 5] <- changed[5, 5] + 1e-12
  expect_error(
    measure_dad_verify(x, changed, dad_times(), dad_waves()),
    "not the array"
  )
  expect_error(
    measure_dad_verify(x, data, dad_times() + 1, dad_waves()),
    "not the array"
  )
})

test_that("an acquisition supplies its provenance and point positions", {
  data <- dad_pair()
  x <- measure_dad_prepare(dad_acquisition(data))
  expect_equal(x$matrix, data)
  expect_identical(x$source$run_id, "inj")
  expect_identical(x$source$sample_id, "sample")
  expect_identical(x$source$detector_id, "dad")
  expect_identical(x$source$source_sha256, strrep("b", 64))
  expect_identical(
    x$units,
    c(time = "min", wavelength = "nm", value = "mAU")
  )
  at <- x$raw$point_index[7, 3]
  expect_identical(at, 2L * length(dad_times()) + 7L)
  expect_error(
    measure_dad_prepare(dad_acquisition(data), dad_times()),
    "supplies its own"
  )
  expect_error(
    measure_dad_prepare(dad_acquisition(data), units = c(value = "AU")),
    "declare"
  )
})

test_that("duplicate coordinates in an acquisition are refused", {
  acquisition <- dad_acquisition(dad_pair())
  payload <- acquisition$arrays$.measures[[1]]
  payload$location_1[2] <- payload$location_1[1]
  acquisition$arrays$.measures[[1]] <- payload
  expect_error(measure_dad_prepare(acquisition), "duplicate")
})

test_that("a trace combines the wavelengths of a range", {
  x <- dad_prepare(dad_pair())
  trace <- measure_dad_trace(x, c(248, 252), "sum")
  expect_s3_class(trace, "measure_tbl")
  keep <- x$wavelengths >= 248 & x$wavelengths <= 252
  expect_equal(trace$value, rowSums(x$matrix[, keep, drop = FALSE]))
  expect_error(measure_dad_trace(x, c(1, 2)), "No wavelengths")
})

test_that("a signal prints its units, operations and saturation", {
  x <- dad_prepare(dad_pair(), run_id = "run-1", time_range = c(2, 4))
  expect_snapshot(x)
})
