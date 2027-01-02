dad_three <- function(...) {
  data <- outer(dad_gauss(1.5), dad_band(250)) +
    outer(0.5 * dad_gauss(1.8), dad_band(290)) +
    outer(0.02 * dad_gauss(4.5), dad_band(290)) +
    dad_noise(2e-4)
  dad_prepare(data, ...)
}

test_that("overlapping peaks share a window and a distant one has its own", {
  x <- measure_dad_peaks(dad_three())
  expect_identical(x$windows$n_maxima, c(2L, 1L))
  kept <- x$peaks[x$peaks$kept, ]
  expect_equal(kept$apex_time, c(1.5, 1.8, 4.5), tolerance = 0.02)
  expect_equal(kept$fwhm[3], 0.235, tolerance = 0.05)
  expect_true(all(x$windows$start < x$windows$end))
  expect_equal(
    dad_times()[kept$raw_row],
    kept$apex_time,
    tolerance = 0.01
  )
})

test_that("each filter leaves its reason behind", {
  run <- dad_three()
  reason <- function(...) {
    peaks <- measure_dad_peaks(run, ...)$peaks
    peaks$reason[which.min(abs(peaks$apex_time - 4.5))]
  }
  expect_match(reason(min_rel_height = 0.1), "height")
  expect_match(reason(min_height = 0.1), "height")
  expect_match(reason(min_snr = 1e4), "min_snr")
  expect_match(reason(fwhm_range = c(0.5, 1)), "width|fwhm", ignore.case = TRUE)
  expect_match(reason(time_range = c(0, 3)), "time")
})

test_that("splitting and merging are choices", {
  run <- dad_three()
  apart <- measure_dad_peaks(run, merge_overlapping = FALSE)
  expect_identical(nrow(apart$windows), 3L)
  split <- measure_dad_peaks(run, split_threshold = 0.9)
  expect_identical(nrow(split$windows), 3L)
  expect_lte(split$windows$end[1], split$windows$start[2] + 1e-9)
  expect_null(apart$settings$split_threshold)
})

test_that("the trace and its noise follow the chosen contraction", {
  run <- dad_three()
  x <- measure_dad_peaks(run, noise_time_range = c(2.5, 4))
  expect_equal(x$trace$value, rowMeans(run$matrix))
  n <- length(dad_waves())
  expect_equal(x$noise, 2e-4 / sqrt(n), tolerance = 0.3)
  weighted <- measure_dad_peaks(run, contraction = "weighted_mean")
  expect_identical(weighted$settings$damping, 0.2)
})

test_that("pure noise gives no window", {
  x <- measure_dad_peaks(dad_prepare(dad_noise()))
  expect_identical(nrow(x$windows), 0L)
  expect_output(print(x), "measure_dad_peaks")
})
