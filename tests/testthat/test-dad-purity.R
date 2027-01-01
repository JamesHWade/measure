test_that("one spectrum is homogeneous and two are not", {
  one <- outer(dad_gauss(3), dad_band(250)) + dad_noise()
  x <- measure_dad_purity(dad_prepare(one), time_range = c(2, 4))
  expect_true(x$is_spectrally_homogeneous)
  expect_identical(x$estimated_rank, 1L)
  expect_lt(x$max_purity_ratio, 1)
  expect_match(x$caveat, "does not prove chemical purity")

  # One merged maximum in the total absorbance.
  two <- measure_dad_purity(
    dad_prepare(dad_pair(gap = 0.1)),
    time_range = c(2, 4)
  )
  expect_false(two$is_spectrally_homogeneous)
  expect_gte(two$estimated_rank, 2L)
  expect_gt(two$max_purity_ratio, 1)
})

test_that("compounds with one spectrum look homogeneous, and the text says so", {
  x <- measure_dad_purity(
    dad_prepare(dad_pair(same = TRUE)),
    time_range = c(2, 4.5)
  )
  expect_true(x$is_spectrally_homogeneous)
  expect_output(print(x), "does not show chemical purity")
})

test_that("noise that differs between wavelengths does not add components", {
  times <- seq(0, 10, by = 0.05)
  waves <- seq(210, 300, length.out = 10)
  data <- outer(
    exp(-0.5 * ((times - 5) / 0.35)^2),
    exp(-0.5 * ((waves - 250) / 25)^2)
  )
  sd <- c(0.01, rep(1e-5, 9))
  noise <- withr::with_seed(
    2026,
    vapply(sd, function(s) stats::rnorm(length(times), 0, s), times)
  )
  x <- measure_dad_purity(
    data + noise,
    times = times,
    wavelengths = waves,
    noise_time_range = c(0, 2.5)
  )
  expect_identical(x$estimated_rank, 1L)
  expect_true(x$is_spectrally_homogeneous)
})

test_that("saturated scans are counted and unchecked data are reported", {
  data <- outer(dad_gauss(3), dad_band(250)) + dad_noise()
  x <- measure_dad_purity(dad_prepare(data, saturation_limit = 0.9))
  expect_identical(x$saturated_scans, sum(rowSums(data >= 0.9) > 0))
  expect_true(x$saturation_assessed)
  expect_false(measure_dad_purity(dad_prepare(data))$saturation_assessed)
})

test_that("a small impurity under a broad peak is found without a noise range", {
  # The peak fills most of the run, so its slope must not count as noise (#363).
  times <- seq(0, 6, by = 0.05)
  waves <- seq(230, 300, by = 1)
  peak <- function(x, center, width) exp(-((x - center) / width)^2)
  check <- function(seed, impurity, ...) {
    noise <- withr::with_seed(
      seed,
      matrix(
        stats::rnorm(length(times) * length(waves), sd = 0.01),
        length(times)
      )
    )
    data <- 32 *
      outer(peak(times, 3, 0.65), peak(waves, 251, 9)) +
      32 * impurity * outer(peak(times, 3.5, 0.65), peak(waves, 270, 9)) +
      noise
    measure_dad_purity(data, times = times, wavelengths = waves, ...)
  }
  for (seed in 1:5) {
    expect_false(check(seed, 0.002)$is_spectrally_homogeneous)
    expect_true(check(seed, 0)$is_spectrally_homogeneous)
  }
  expect_false(
    check(1, 0.002, noise_time_range = c(0, 1))$is_spectrally_homogeneous
  )
  expect_equal(unname(check(1, 0)$noise_sd), rep(0.01, 71), tolerance = 0.5)
})

test_that("a run without noise has the right number of spectra", {
  data <- outer(dad_gauss(2), dad_band(250)) +
    outer(dad_gauss(4), dad_band(290))
  expect_identical(measure_dad_purity(dad_prepare(data))$estimated_rank, 2L)
})
