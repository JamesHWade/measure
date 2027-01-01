# Peaks that the default shape does not describe.
skewed_peak <- function(center, skew = 0.25) {
  peak_model_value(
    fraser_suzuki_peak_model(),
    dad_times(),
    list(height = 1, center = center, width = 0.1, asymmetry = skew)
  )
}
# Plates in series with a Langmuir isotherm, so no formula is assumed.
overloaded_peak <- function(k, load, plates = 300L, dt = 0.0025) {
  amount <- numeric(plates)
  amount[1:4] <- load / 4
  out <- numeric(2400L)
  for (i in seq_along(out)) {
    mobile <- amount / (1 + k / (1 + amount))
    out[i] <- mobile[plates]
    amount <- amount - mobile + c(0, mobile[-plates])
  }
  y <- stats::approx(seq_along(out) * dt, out, dad_times(), rule = 2)$y
  y / max(y)
}
tailing_peak <- function(center, tail) {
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
two_peaks <- function(first, second, same = FALSE) {
  s1 <- dad_band(250)
  s2 <- if (same) s1 else dad_band(290)
  list(
    data = outer(first, s1) + outer(second, s2) + dad_noise(),
    areas = c(sum(first) * sum(s1), sum(second) * sum(s2)) * 0.025
  )
}

test_that("the default shape is kept when it fits", {
  truth <- two_peaks(tailing_peak(3, 0.1), 0.5 * tailing_peak(3.35, 0.1))
  x <- dad_fit(truth$data, shape = "auto")
  expect_identical(x$status, "resolved")
  expect_identical(x$settings$shape, "bemg")
  expect_null(x$shape_comparison)
  expect_identical(x$components, dad_fit(truth$data, shape = "bemg")$components)
})

test_that("a pair of skewed peaks is resolved with a shape that fits", {
  truth <- two_peaks(skewed_peak(3), 0.5 * skewed_peak(3.3))
  expect_false(dad_fit(truth$data, shape = "bemg")$usable)
  x <- dad_fit(truth$data, shape = "auto")
  expect_identical(x$status, "resolved")
  expect_identical(x$engine$shape, "fraser_suzuki")
  expect_identical(x$components$model_shape, rep("fraser_suzuki", 2))
  expect_equal(unname(x$components$total_area), truth$areas, tolerance = 0.02)
  note <- x$conditions[x$conditions$condition == "shape_replaced", ]
  expect_false(note$blocks)
  expect_match(note$detail, "bemg")
  table <- x$shape_comparison
  expect_setequal(table$shape, c("bemg", "fraser_suzuki", "ghvl"))
  expect_identical(table$shape[table$shown], "fraser_suzuki")
  expect_equal(table$max_area_difference[table$shown], 0)
})

test_that("an overloaded pair is resolved", {
  truth <- two_peaks(overloaded_peak(2, 3), 0.5 * overloaded_peak(2.35, 1))
  x <- dad_fit(truth$data, shape = "auto", time_range = c(1.5, 4.5))
  expect_identical(x$status, "resolved")
  expect_identical(x$settings$shape, "ghvl")
  expect_equal(unname(x$components$total_area), truth$areas, tolerance = 0.03)
})

test_that("one odd peak does not hide two ordinary ones", {
  # A single `ghvl` peak fits this pair to the noise.
  truth <- two_peaks(
    tailing_peak(3, 0.05),
    0.3 * tailing_peak(3.13, 0.05),
    same = TRUE
  )
  alone <- dad_fit(truth$data, shape = "ghvl")
  expect_lt(alone$noise_ratio, 1.5)
  x <- dad_fit(truth$data, shape = "auto")
  expect_identical(x$status, "ambiguous_count")
  expect_identical(x$supported_counts, 1:2)
  expect_true(all(x$candidates$supported[1:2]))
  expect_false(any(x$components$usable))
})

test_that("a rival shape with other areas blocks a result", {
  x <- list(
    n_components = 2L,
    noise_ratio = 2,
    settings = list(
      max_area_shift = 0.1,
      min_improvement = 0.5,
      shape = "bigaussian"
    ),
    shape_comparison = tibble::tibble(
      shape = c("bigaussian", "bemg", "ghvl", "bemg"),
      n_components = c(2L, 2L, 2L, 3L),
      noise_ratio = c(2, 1, 2.5, 1),
      max_area_difference = c(0, 0.2, 0.9, NA),
      shown = c(TRUE, FALSE, FALSE, FALSE)
    )
  )
  # `ghvl` differs more, but fits worse.
  found <- .dad_shape_conflicts(x)
  expect_identical(found$condition, "shapes_disagree")
  expect_match(found$detail, "bemg.*20%")
  x$shape_comparison$max_area_difference[2] <- 0.05
  expect_identical(nrow(.dad_shape_conflicts(x)), 0L)
  # One more peak that fits no better matters only for a shape that was replaced.
  expect_identical(
    .dad_shape_conflicts(x, replaced = "bemg")$condition,
    "count_not_settled"
  )
  # A better optimizer is no evidence for another component.
  expect_identical(nrow(.dad_shape_conflicts(x)), 0L)
  x$shape_comparison$noise_ratio[4] <- 0.6
  expect_identical(.dad_shape_conflicts(x)$condition, "count_not_settled")
})

test_that("a comparison is saved, and another count keeps it", {
  truth <- two_peaks(skewed_peak(3), 0.5 * skewed_peak(3.3))
  x <- dad_fit(truth$data, shape = "auto")
  path <- withr::local_tempdir()
  write_measure_dad_evidence(x, file.path(path, "x"))
  expect_true(file.exists(file.path(path, "x", "shape_comparison.csv")))
  expect_identical(read_measure_dad_evidence(file.path(path, "x")), x)
  expect_identical(
    measure_dad_candidate(x, 1)$shape_comparison,
    x$shape_comparison
  )
})

test_that("shapes are not compared when no shape could help", {
  data <- pmin(two_peaks(skewed_peak(3), skewed_peak(3.3))$data, 0.5)
  x <- dad_fit(data, shape = "auto")
  expect_identical(x$status, "saturation_limited")
  expect_null(x$shape_comparison)
  free <- measure_dad_deconvolve(
    dad_prepare(two_peaks(skewed_peak(3), 0.5 * skewed_peak(3.3))$data),
    time_range = c(2, 4.5),
    method = "mcr_als"
  )
  expect_true(is.na(free$settings$shape))
  expect_null(free$shape_comparison)
})
