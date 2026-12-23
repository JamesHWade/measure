# ==============================================================================
# Tests for peak operations
#
# This file tests:
# - step_measure_peaks_detect
# - step_measure_peaks_integrate
# - step_measure_peaks_filter
# - step_measure_peaks_to_table
# ==============================================================================

# ==============================================================================
# Test Helpers
# ==============================================================================

test_that("peak constructors expose the shared extensible data shape", {
  peaks <- new_peaks_tbl(
    peak_id = 1L,
    location = 2,
    height = 3,
    left_base = 1,
    right_base = 3,
    area = 2,
    algorithm_score = 0.95
  )

  expect_true("new_peaks_tbl" %in% getNamespaceExports("measure"))
  expect_s3_class(peaks, "peaks_tbl")
  expect_named(
    peaks,
    c(
      "peak_id",
      "location",
      "height",
      "left_base",
      "right_base",
      "area",
      "algorithm_score"
    )
  )

  peaks_list <- new_peaks_list(list(peaks))

  expect_true("new_peaks_list" %in% getNamespaceExports("measure"))
  expect_s3_class(peaks_list, "peaks_list")
  expect_equal(peaks_list[[1]], peaks)
  expect_equal(peaks_list[[1]]$algorithm_score, 0.95)
})

# Create test data with clear peaks
create_peaked_data <- function() {
  # Create synthetic data with known peaks
  x <- seq(0, 100, by = 1)
  # Three Gaussian peaks at x = 20, 50, 80
  y <- 0.5 *
    exp(-((x - 20)^2) / 20) +
    1.0 * exp(-((x - 50)^2) / 30) +
    0.3 * exp(-((x - 80)^2) / 15) +
    rnorm(length(x), sd = 0.01)

  tibble::tibble(
    id = "sample1",
    location = x,
    value = y
  )
}

# Create a single Gaussian peak with known FWHM
create_gaussian_peak_data <- function(
  height = 1.2,
  center = 50,
  width = 2,
  baseline = 0
) {
  x <- seq(0, 100, by = 0.1)
  y <- baseline + height * exp(-0.5 * ((x - center) / width)^2)

  tibble::tibble(
    id = "sample1",
    location = x,
    value = y
  )
}

# Create recipe with peaked data
prep_peaked_recipe <- function(steps_fn) {
  data <- create_peaked_data()

  rec <- recipe(~., data = data) |>
    update_role(id, new_role = "id") |>
    step_measure_input_long(value, location = vars(location))

  rec <- steps_fn(rec)
  prep(rec)
}

# Create recipe with a single Gaussian peak
prep_gaussian_recipe <- function(steps_fn) {
  data <- create_gaussian_peak_data()

  rec <- recipe(~., data = data) |>
    update_role(id, new_role = "id") |>
    step_measure_input_long(value, location = vars(location))

  rec <- steps_fn(rec)
  prep(rec)
}

# ==============================================================================
# step_measure_peaks_detect tests
# ==============================================================================

test_that("step_measure_peaks_detect finds peaks with derivative method", {
  rec <- prep_peaked_recipe(function(r) {
    step_measure_peaks_detect(r, algorithm = "derivative", min_height = 0.1)
  })

  result <- bake(rec, new_data = NULL)

  expect_true(".peaks" %in% names(result))
  expect_true(is_peaks_list(result$.peaks))

  peaks <- result$.peaks[[1]]
  expect_gt(nrow(peaks), 0)
  expect_true(all(c("peak_id", "location", "height") %in% names(peaks)))
})

test_that("step_measure_peaks_detect finds peaks with prominence method", {
  rec <- prep_peaked_recipe(function(r) {
    step_measure_peaks_detect(r, algorithm = "prominence", min_prominence = 0.1)
  })

  result <- bake(rec, new_data = NULL)

  expect_true(".peaks" %in% names(result))
  peaks <- result$.peaks[[1]]
  expect_gt(nrow(peaks), 0)
})

test_that("step_measure_peaks_detect respects min_height", {
  rec_low <- prep_peaked_recipe(function(r) {
    step_measure_peaks_detect(r, algorithm = "derivative", min_height = 0.1)
  })

  rec_high <- prep_peaked_recipe(function(r) {
    step_measure_peaks_detect(r, algorithm = "derivative", min_height = 0.8)
  })

  peaks_low <- bake(rec_low, new_data = NULL)$.peaks[[1]]
  peaks_high <- bake(rec_high, new_data = NULL)$.peaks[[1]]

  expect_gte(nrow(peaks_low), nrow(peaks_high))
})

test_that("step_measure_peaks_detect respects min_distance", {
  rec <- prep_peaked_recipe(function(r) {
    step_measure_peaks_detect(
      r,
      algorithm = "derivative",
      min_height = 0.05,
      min_distance = 40
    )
  })

  result <- bake(rec, new_data = NULL)
  peaks <- result$.peaks[[1]]

  # Ensure at least one expectation always runs
  expect_true(nrow(peaks) >= 0)

  # If multiple peaks, verify min_distance constraint
  if (nrow(peaks) > 1) {
    distances <- diff(peaks$location)
    expect_true(all(distances >= 40))
  }
})

test_that("step_measure_peaks_detect preserves .measures column", {
  rec <- prep_peaked_recipe(function(r) {
    step_measure_peaks_detect(r, algorithm = "prominence")
  })

  result <- bake(rec, new_data = NULL)

  expect_true(".measures" %in% names(result))
  expect_true(is_measure_list(result$.measures))
})

test_that("step_measure_peaks_detect print method works", {
  rec <- recipe(~., data = create_peaked_data()) |>
    update_role(id, new_role = "id") |>
    step_measure_input_long(value, location = vars(location)) |>
    step_measure_peaks_detect(algorithm = "prominence")

  expect_message(print(rec$steps[[2]]), "Peak detection")
})

test_that("step_measure_peaks_detect tidy method works", {
  rec <- prep_peaked_recipe(function(r) {
    step_measure_peaks_detect(r, algorithm = "prominence", min_height = 0.2)
  })

  tidy_result <- tidy(rec, number = 2)
  expect_s3_class(tidy_result, "tbl_df")
  expect_true("algorithm" %in% names(tidy_result))
})

# ==============================================================================
# step_measure_peaks_integrate tests
# ==============================================================================

test_that("step_measure_peaks_integrate calculates areas", {
  rec <- prep_peaked_recipe(function(r) {
    r |>
      step_measure_peaks_detect(algorithm = "prominence", min_height = 0.1) |>
      step_measure_peaks_integrate()
  })

  result <- bake(rec, new_data = NULL)
  peaks <- result$.peaks[[1]]

  expect_false(all(is.na(peaks$area)))
  expect_true(all(peaks$area[!is.na(peaks$area)] > 0))
})

test_that("step_measure_peaks_integrate with trapezoid method works", {
  rec <- prep_peaked_recipe(function(r) {
    r |>
      step_measure_peaks_detect(algorithm = "prominence", min_height = 0.1) |>
      step_measure_peaks_integrate(method = "trapezoid")
  })

  result <- bake(rec, new_data = NULL)
  peaks <- result$.peaks[[1]]
  expect_false(all(is.na(peaks$area)))
})

test_that("step_measure_peaks_integrate with simpson method works", {
  rec <- prep_peaked_recipe(function(r) {
    r |>
      step_measure_peaks_detect(algorithm = "prominence", min_height = 0.1) |>
      step_measure_peaks_integrate(method = "simpson")
  })

  result <- bake(rec, new_data = NULL)
  peaks <- result$.peaks[[1]]
  expect_false(all(is.na(peaks$area)))
})

test_that("step_measure_peaks_integrate with local baseline works", {
  rec <- prep_peaked_recipe(function(r) {
    r |>
      step_measure_peaks_detect(algorithm = "prominence", min_height = 0.1) |>
      step_measure_peaks_integrate(baseline = "local")
  })

  result <- bake(rec, new_data = NULL)
  peaks <- result$.peaks[[1]]
  expect_false(all(is.na(peaks$area)))
})

test_that("step_measure_peaks_integrate errors without peaks", {
  expect_error(
    recipe(~., data = create_peaked_data()) |>
      update_role(id, new_role = "id") |>
      step_measure_input_long(value, location = vars(location)) |>
      step_measure_peaks_integrate() |>
      prep(),
    "No peaks column found"
  )
})

test_that("step_measure_peaks_integrate print method works", {
  rec <- recipe(~., data = create_peaked_data()) |>
    update_role(id, new_role = "id") |>
    step_measure_input_long(value, location = vars(location)) |>
    step_measure_peaks_detect() |>
    step_measure_peaks_integrate()

  expect_message(print(rec$steps[[3]]), "Peak integration")
})

# ==============================================================================
# step_measure_peaks_properties tests
# ==============================================================================

test_that("step_measure_peaks_properties calculates prominence and FWHM", {
  rec <- prep_gaussian_recipe(function(r) {
    r |>
      step_measure_peaks_detect(algorithm = "prominence", min_height = 0.1) |>
      step_measure_peaks_properties(c("prominence", "fwhm"))
  })

  result <- bake(rec, new_data = NULL)
  peaks <- result$.peaks[[1]]

  expect_equal(nrow(peaks), 1)
  expect_true(all(c("prominence", "fwhm") %in% names(peaks)))
  expect_equal(peaks$prominence[1], 1.2, tolerance = 0.01)
  expect_equal(
    peaks$fwhm[1],
    2 * sqrt(2 * log(2)) * 2,
    tolerance = 0.05
  )
})

test_that("step_measure_peaks_properties supports partial property requests", {
  rec <- prep_gaussian_recipe(function(r) {
    r |>
      step_measure_peaks_detect(algorithm = "prominence", min_height = 0.1) |>
      step_measure_peaks_properties("prominence")
  })

  result <- bake(rec, new_data = NULL)
  peaks <- result$.peaks[[1]]

  expect_true("prominence" %in% names(peaks))
  expect_false("fwhm" %in% names(peaks))
})

test_that("step_measure_peaks_properties errors without peaks", {
  expect_error(
    recipe(~., data = create_gaussian_peak_data()) |>
      update_role(id, new_role = "id") |>
      step_measure_input_long(value, location = vars(location)) |>
      step_measure_peaks_properties() |>
      prep(),
    "No peaks column found"
  )
})

# ==============================================================================
# step_measure_peaks_filter tests
# ==============================================================================

test_that("step_measure_peaks_filter by min_height works", {
  rec <- prep_peaked_recipe(function(r) {
    r |>
      step_measure_peaks_detect(algorithm = "prominence", min_height = 0.05) |>
      step_measure_peaks_filter(min_height = 0.4)
  })

  result <- bake(rec, new_data = NULL)
  peaks <- result$.peaks[[1]]

  expect_true(all(peaks$height >= 0.4))
})

test_that("step_measure_peaks_filter by min_area works", {
  rec <- prep_peaked_recipe(function(r) {
    r |>
      step_measure_peaks_detect(algorithm = "prominence", min_height = 0.05) |>
      step_measure_peaks_integrate() |>
      step_measure_peaks_filter(min_area = 1)
  })

  result <- bake(rec, new_data = NULL)
  peaks <- result$.peaks[[1]]

  expect_true(all(peaks$area >= 1 | is.na(peaks$area)))
})

test_that("step_measure_peaks_filter by min_area_pct works", {
  rec <- prep_peaked_recipe(function(r) {
    r |>
      step_measure_peaks_detect(algorithm = "prominence", min_height = 0.05) |>
      step_measure_peaks_integrate() |>
      step_measure_peaks_filter(min_area_pct = 10)
  })

  result <- bake(rec, new_data = NULL)
  peaks <- result$.peaks[[1]]

  # Ensure at least one expectation always runs
  expect_s3_class(peaks, "tbl_df")

  # Each remaining peak should be >= 10% of total
  if (nrow(peaks) > 0) {
    total <- sum(peaks$area, na.rm = TRUE)
    pcts <- peaks$area / total * 100
    expect_true(all(pcts >= 10, na.rm = TRUE))
  }
})

test_that("step_measure_peaks_filter by min_prominence works", {
  rec <- prep_peaked_recipe(function(r) {
    r |>
      step_measure_peaks_detect(algorithm = "prominence", min_height = 0.05) |>
      step_measure_peaks_properties("prominence") |>
      step_measure_peaks_filter(min_prominence = 0.4)
  })

  result <- bake(rec, new_data = NULL)
  peaks <- result$.peaks[[1]]

  expect_true(all(peaks$prominence >= 0.4))
})

test_that("step_measure_peaks_filter min_prominence requires prominence column", {
  expect_error(
    recipe(~., data = create_peaked_data()) |>
      update_role(id, new_role = "id") |>
      step_measure_input_long(value, location = vars(location)) |>
      step_measure_peaks_detect(algorithm = "prominence", min_height = 0.05) |>
      step_measure_peaks_filter(min_prominence = 0.4) |>
      prep(),
    "Use .*step_measure_peaks_properties"
  )
})

test_that("step_measure_peaks_filter by max_peaks works", {
  rec <- prep_peaked_recipe(function(r) {
    r |>
      step_measure_peaks_detect(algorithm = "prominence", min_height = 0.05) |>
      step_measure_peaks_integrate() |>
      step_measure_peaks_filter(max_peaks = 2)
  })

  result <- bake(rec, new_data = NULL)
  peaks <- result$.peaks[[1]]

  expect_lte(nrow(peaks), 2)
})

test_that("step_measure_peaks_filter print method works", {
  rec <- recipe(~., data = create_peaked_data()) |>
    update_role(id, new_role = "id") |>
    step_measure_input_long(value, location = vars(location)) |>
    step_measure_peaks_detect() |>
    step_measure_peaks_filter(min_height = 0.5, max_peaks = 3)

  expect_message(print(rec$steps[[3]]), "Peak filtering")
})

# ==============================================================================
# step_measure_peaks_to_table tests
# ==============================================================================

test_that("step_measure_peaks_to_table creates wide format", {
  rec <- prep_peaked_recipe(function(r) {
    r |>
      step_measure_peaks_detect(algorithm = "prominence", min_height = 0.1) |>
      step_measure_peaks_integrate() |>
      step_measure_peaks_to_table(max_peaks = 3)
  })

  result <- bake(rec, new_data = NULL)

  # Should have peak columns
  expect_true("peak_1_location" %in% names(result))
  expect_true("peak_1_height" %in% names(result))
  expect_true("peak_1_area" %in% names(result))

  # Should NOT have .measures or .peaks
  expect_false(".measures" %in% names(result))
  expect_false(".peaks" %in% names(result))
})

test_that("step_measure_peaks_to_table respects max_peaks", {
  rec <- prep_peaked_recipe(function(r) {
    r |>
      step_measure_peaks_detect(algorithm = "prominence", min_height = 0.05) |>
      step_measure_peaks_integrate() |>
      step_measure_peaks_to_table(max_peaks = 2)
  })

  result <- bake(rec, new_data = NULL)

  # Should have columns for peak 1 and 2, but not 3
  expect_true("peak_2_location" %in% names(result))
  expect_false("peak_3_location" %in% names(result))
})

test_that("step_measure_peaks_to_table respects prefix", {
  rec <- prep_peaked_recipe(function(r) {
    r |>
      step_measure_peaks_detect(algorithm = "prominence", min_height = 0.1) |>
      step_measure_peaks_integrate() |>
      step_measure_peaks_to_table(prefix = "pk_", max_peaks = 2)
  })

  result <- bake(rec, new_data = NULL)

  expect_true("pk_1_location" %in% names(result))
  expect_false("peak_1_location" %in% names(result))
})

test_that("step_measure_peaks_to_table exports calculated properties", {
  rec <- prep_gaussian_recipe(function(r) {
    r |>
      step_measure_peaks_detect(algorithm = "prominence", min_height = 0.1) |>
      step_measure_peaks_properties(c("prominence", "fwhm")) |>
      step_measure_peaks_to_table(
        properties = c("location", "prominence", "fwhm"),
        max_peaks = 1
      )
  })

  result <- bake(rec, new_data = NULL)

  expect_true("peak_1_prominence" %in% names(result))
  expect_true("peak_1_fwhm" %in% names(result))
})

test_that("step_measure_peaks_to_table print method works", {
  rec <- recipe(~., data = create_peaked_data()) |>
    update_role(id, new_role = "id") |>
    step_measure_input_long(value, location = vars(location)) |>
    step_measure_peaks_detect() |>
    step_measure_peaks_to_table(max_peaks = 5)

  expect_message(print(rec$steps[[3]]), "Convert peaks to table")
})

# ==============================================================================
# Integration tests
# ==============================================================================

test_that("full peak workflow works", {
  rec <- prep_peaked_recipe(function(r) {
    r |>
      step_measure_peaks_detect(algorithm = "prominence", min_height = 0.1) |>
      step_measure_peaks_integrate(method = "trapezoid", baseline = "local") |>
      step_measure_peaks_filter(min_area_pct = 5, max_peaks = 5) |>
      step_measure_peaks_to_table(max_peaks = 5)
  })

  result <- bake(rec, new_data = NULL)

  # Should have peak columns, no list columns
  expect_true(any(grepl("^peak_", names(result))))
  expect_false(".measures" %in% names(result))
  expect_false(".peaks" %in% names(result))
})

test_that("peak operations work with meats_small data", {
  rec <- recipe(water + fat + protein ~ ., data = meats_small) |>
    update_role(id, new_role = "id") |>
    step_measure_input_long(transmittance, location = vars(channel)) |>
    step_measure_peaks_detect(algorithm = "prominence", min_height = 0.4) |>
    prep()

  result <- bake(rec, new_data = NULL)

  expect_true(".peaks" %in% names(result))
  expect_true(is_peaks_list(result$.peaks))
})

test_that("is_peaks_list and find_peaks_cols work correctly", {
  rec <- prep_peaked_recipe(function(r) {
    step_measure_peaks_detect(r, algorithm = "prominence")
  })

  result <- bake(rec, new_data = NULL)

  expect_true(is_peaks_list(result$.peaks))
  expect_equal(find_peaks_cols(result), ".peaks")
})

test_that("flat-topped peaks are found once, at the midpoint", {
  detect <- function(value, algorithm) {
    get_peak_algorithm(algorithm)$algorithm_fn(seq_along(value), value)
  }
  for (algorithm in c("prominence", "local_maxima")) {
    expect_equal(detect(c(0, 3, 9, 9, 9, 3, 0), algorithm)$location, 4)
    # An even run takes the earlier of the two middle readings.
    expect_equal(detect(c(0, 3, 9, 9, 3, 0), algorithm)$location, 3)
    # A pause on the way up, and a run that touches either end, are not peaks.
    expect_equal(detect(c(0, 4, 4, 9, 4, 4, 0), algorithm)$location, 4)
    expect_equal(nrow(detect(c(9, 9, 3, 0), algorithm)), 0L)
    expect_equal(nrow(detect(c(0, 3, 9, 9), algorithm)), 0L)
    expect_equal(nrow(detect(rep(2, 6), algorithm)), 0L)
    # A missing reading beside the top leaves the peak undetermined.
    expect_equal(nrow(detect(c(0, 3, 9, NA, 3, 0), algorithm)), 0L)
  }
})

test_that("clipping and rounding do not hide a peak", {
  x <- seq(4, 6, length.out = 601)
  signal <- 100 * exp(-0.5 * ((x - 5) / 0.05)^2)
  area <- function(value) {
    data <- tibble::tibble(id = 1)
    data$.measures <- new_measure_list(list(new_measure_tbl(x, value)))
    peaks <- recipe(~., data) |>
      step_measure_peaks_detect(min_prominence = 1) |>
      step_measure_peaks_integrate() |>
      prep() |>
      bake(new_data = NULL)
    peaks <- peaks$.peaks[[1]]
    expect_equal(nrow(peaks), 1L)
    expect_equal(peaks$location, 5)
    peaks$area
  }
  expect_equal(area(round(signal)), area(signal), tolerance = 0.005)
  # The clipped area is that of the recorded signal, so it is too small.
  expect_equal(
    area(pmin(signal, 80)),
    sum(diff(x) * (pmin(signal, 80)[-1] + pmin(signal, 80)[-601]) / 2),
    tolerance = 1e-3
  )
})
