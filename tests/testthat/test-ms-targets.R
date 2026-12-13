.ms_target_test_acquisition <- function(
  times,
  intensities,
  mz = rep(list(100), length(times)),
  polarities = rep("positive", length(times)),
  scan_status = rep("acquired", length(times)),
  saturated = rep(list(FALSE), length(times)),
  stream_mz_unit = "m/z"
) {
  stopifnot(
    length(times) == length(intensities),
    length(mz) == length(times),
    length(polarities) == length(times),
    length(scan_status) == length(times),
    length(saturated) == length(times)
  )

  record <- measure_record(
    samples = tibble::tibble(sample_id = "sample-1"),
    injections = tibble::tibble(
      injection_id = "injection-1",
      sample_id = "sample-1"
    ),
    channels = tibble::tibble(channel_id = "ms")
  )
  spectra <- Map(
    function(location, value, status) {
      if (identical(status, "missing")) {
        return(new_measure_tbl())
      }
      new_measure_tbl(location, value)
    },
    mz,
    intensities,
    scan_status
  )
  scans <- tibble::tibble(
    scan_id = paste0("scan-", seq_along(times)),
    stream_id = "ms-1",
    scan_index = seq_along(times),
    scan_status = scan_status,
    retention_time = as.double(times),
    polarity = polarities,
    ms_level = 1L,
    spectrum_type = ifelse(scan_status == "missing", NA, "centroid"),
    .measures = spectra,
    .saturated = saturated
  )

  measure_acquisition(
    record,
    streams = tibble::tibble(
      stream_id = "ms-1",
      injection_id = "injection-1",
      channel_id = "ms",
      kind = "ms",
      time_unit = "s",
      mz_unit = stream_mz_unit
    ),
    scans = scans
  )
}

test_that("targeted XICs report independent irregular-grid arithmetic and links", {
  acquisition <- .ms_target_test_acquisition(
    times = c(0.5, 1.2, 2.8),
    intensities = list(c(2), c(8), c(3)),
    saturated = list(FALSE, FALSE, FALSE)
  )
  targets <- tibble::tibble(
    candidate_id = "compound-a",
    ion_id = "[M+H]+",
    mz = 100,
    formula = "C6H6",
    adduct = "[M+H]+"
  )

  result <- measure_ms_targets(
    acquisition,
    stream_id = "ms-1",
    polarity = "positive",
    targets = targets,
    time_range = c(0, 3),
    tolerance = 0.01,
    tolerance_unit = "mz"
  )

  summary <- result$summary
  expect_identical(names(result), c("summary", "traces", "processing"))
  expect_identical(summary$candidate_id, "compound-a")
  expect_identical(summary$formula, "C6H6")
  expect_identical(summary$adduct, "[M+H]+")
  expect_equal(summary$mz_lower, 99.99)
  expect_equal(summary$mz_upper, 100.01)
  expect_equal(summary$sampled_time_start, 0.5)
  expect_equal(summary$sampled_time_end, 2.8)
  expect_equal(summary$apex_time, 1.2)
  expect_equal(summary$height, 8)
  expect_equal(summary$area, 12.3)
  expect_identical(summary$n_points, 3L)
  expect_identical(summary$status, "detected")
  expect_identical(summary$identity_claim, "none")
  expect_false(summary$saturation_unknown)

  expect_length(result$traces, 1L)
  trace <- result$traces[[1L]]
  expect_identical(trace$candidate_id, rep("compound-a", 3L))
  expect_identical(trace$ion_id, rep("[M+H]+", 3L))
  expect_identical(trace$scan_id, paste0("scan-", 1:3))
  expect_identical(trace$.point_indices, list(1L, 1L, 1L))
  expect_identical(attr(trace, "processing")$operation, "xic")
  expect_identical(attr(trace, "processing")$mz_range, c(99.99, 100.01))
  expect_identical(summary$point_links[[1L]]$scan_id, trace$scan_id)
  expect_identical(
    summary$point_links[[1L]]$.point_indices,
    trace$.point_indices
  )
  expect_identical(result$processing$ms_level, 1L)
  expect_identical(result$processing$time_range, c(0, 3))
  expect_identical(result$processing$area, "raw_trapezoid_irregular_grid")
})

test_that("ppm windows are explicit and collapsed windows are rejected", {
  acquisition <- .ms_target_test_acquisition(
    times = c(1, 2, 3),
    intensities = list(c(1), c(3), c(1))
  )
  target <- tibble::tibble(
    candidate_id = "compound-a",
    ion_id = "ion-a",
    mz = 100
  )

  result <- measure_ms_targets(
    acquisition,
    "ms-1",
    "positive",
    target,
    c(1, 3),
    tolerance = 100,
    tolerance_unit = "ppm"
  )
  expect_equal(result$summary$mz_lower, 99.99)
  expect_equal(result$summary$mz_upper, 100.01)
  expect_identical(result$processing$tolerance_unit, "ppm")

  expect_snapshot(
    error = TRUE,
    measure_ms_targets(
      acquisition,
      "ms-1",
      "positive",
      target,
      c(1, 3),
      tolerance = 1e-20,
      tolerance_unit = "mz"
    )
  )
})

test_that("different candidates sharing positive raw points are flagged", {
  acquisition <- .ms_target_test_acquisition(
    times = c(1, 2, 3),
    intensities = list(c(1), c(5), c(1))
  )
  targets <- tibble::tibble(
    candidate_id = c("compound-a", "compound-b", "compound-a"),
    ion_id = c("ion-a", "ion-b", "ion-c"),
    mz = c(100, 100.005, 100)
  )

  result <- measure_ms_targets(
    acquisition,
    "ms-1",
    "positive",
    targets,
    c(1, 3),
    tolerance = 0.01,
    tolerance_unit = "mz"
  )

  expect_identical(
    result$summary$status,
    c("ambiguous", "ambiguous", "ambiguous")
  )
  expect_identical(result$summary$competing_candidate_ids[[1L]], "compound-b")
  expect_identical(result$summary$competing_candidate_ids[[2L]], "compound-a")
  expect_identical(result$summary$competing_candidate_ids[[3L]], "compound-b")
  expect_true(all(result$summary$identity_claim == "none"))
})

test_that("boundary, tie, threshold, incomplete, missing, and saturation are not claims", {
  boundary <- measure_ms_targets(
    .ms_target_test_acquisition(
      c(1, 2, 3),
      list(c(5), c(2), c(1)),
      saturated = list(FALSE, FALSE, FALSE)
    ),
    "ms-1",
    "positive",
    tibble::tibble(candidate_id = "a", ion_id = "i", mz = 100),
    c(1, 3),
    tolerance = 0.1,
    tolerance_unit = "mz"
  )$summary
  expect_identical(boundary$status, "boundary_maximum")
  expect_true(is.na(boundary$apex_time))
  expect_equal(boundary$height, 5)

  tied <- measure_ms_targets(
    .ms_target_test_acquisition(
      c(1, 2, 3),
      list(c(1), c(5), c(5)),
      saturated = list(FALSE, FALSE, FALSE)
    ),
    "ms-1",
    "positive",
    tibble::tibble(candidate_id = "a", ion_id = "i", mz = 100),
    c(1, 3),
    tolerance = 0.1,
    tolerance_unit = "mz"
  )$summary
  expect_identical(tied$status, "tie")
  expect_true(is.na(tied$apex_time))

  below <- measure_ms_targets(
    .ms_target_test_acquisition(
      c(1, 2, 3),
      list(c(1), c(2), c(1)),
      saturated = list(FALSE, FALSE, FALSE)
    ),
    "ms-1",
    "positive",
    tibble::tibble(
      candidate_id = c("weak", "absent"),
      ion_id = "i",
      mz = c(100, 105)
    ),
    c(1, 3),
    tolerance = 0.1,
    tolerance_unit = "mz",
    min_height = 3
  )$summary
  expect_identical(below$status, c("below_threshold", "no_evidence"))
  expect_identical(below$apex_time, c(NA_real_, NA_real_))
  expect_equal(below$area, c(3, 0))

  incomplete <- measure_ms_targets(
    .ms_target_test_acquisition(
      c(1, 2),
      list(c(1), c(2)),
      saturated = list(FALSE, FALSE)
    ),
    "ms-1",
    "positive",
    tibble::tibble(candidate_id = "a", ion_id = "i", mz = 100),
    c(1, 3),
    tolerance = 0.1,
    tolerance_unit = "mz"
  )$summary
  expect_identical(incomplete$status, "incomplete")
  expect_true(is.na(incomplete$height))

  missing <- measure_ms_targets(
    .ms_target_test_acquisition(
      c(1, 2, 3),
      list(c(1), double(), c(1)),
      scan_status = c("acquired", "missing", "acquired"),
      saturated = list(FALSE, logical(), FALSE)
    ),
    "ms-1",
    "positive",
    tibble::tibble(candidate_id = "a", ion_id = "i", mz = 100),
    c(1, 3),
    tolerance = 0.1,
    tolerance_unit = "mz"
  )$summary
  expect_identical(missing$status, "missing")
  expect_true(is.na(missing$area))

  saturated <- measure_ms_targets(
    .ms_target_test_acquisition(
      c(1, 2, 3),
      list(c(1), c(5), c(1)),
      saturated = list(FALSE, TRUE, FALSE)
    ),
    "ms-1",
    "positive",
    tibble::tibble(candidate_id = "a", ion_id = "i", mz = 100),
    c(1, 3),
    tolerance = 0.1,
    tolerance_unit = "mz"
  )$summary
  expect_identical(saturated$status, "saturated")
  expect_false(saturated$saturation_unknown)
  expect_true(is.na(saturated$height))
})

test_that("polarity filtering, unknown saturation, and mixed polarity remain explicit", {
  acquisition <- .ms_target_test_acquisition(
    times = c(1, 1.5, 2, 2.5, 3, 3.5),
    intensities = list(c(1), c(0), c(4), c(0), c(1), c(0)),
    polarities = c(
      "positive",
      "negative",
      "positive",
      "negative",
      "positive",
      "negative"
    ),
    saturated = list(NA, FALSE, NA, FALSE, NA, FALSE)
  )
  result <- measure_ms_targets(
    acquisition,
    "ms-1",
    "positive",
    tibble::tibble(candidate_id = "a", ion_id = "i", mz = 100),
    c(1, 3),
    tolerance = 0.1,
    tolerance_unit = "mz"
  )

  expect_identical(result$traces[[1L]]$scan_id, c("scan-1", "scan-3", "scan-5"))
  expect_identical(result$summary$status, "detected")
  expect_true(result$summary$saturation_unknown)
})

test_that("target and selector contracts reject unsafe or ambiguous inputs", {
  acquisition <- .ms_target_test_acquisition(
    c(1, 2, 3),
    list(c(1), c(2), c(1))
  )
  target <- tibble::tibble(candidate_id = "a", ion_id = "i", mz = 100)

  expect_snapshot(
    error = TRUE,
    measure_ms_targets(
      acquisition,
      "ms-1",
      "positive",
      target,
      c(3, 1),
      tolerance = 0.1,
      tolerance_unit = "mz"
    )
  )
  expect_snapshot(
    error = TRUE,
    measure_ms_targets(
      acquisition,
      "ms-1",
      "positive",
      target,
      c(1, 3),
      0.1,
      tolerance_unit = "mz"
    )
  )
  expect_snapshot(
    error = TRUE,
    measure_ms_targets(
      acquisition,
      "ms-1",
      "positive",
      tibble::tibble(
        candidate_id = c("a", "a"),
        ion_id = c("i", "i"),
        mz = c(100, 100)
      ),
      c(1, 3),
      tolerance = 0.1,
      tolerance_unit = "mz"
    )
  )
  expect_snapshot(
    error = TRUE,
    measure_ms_targets(
      acquisition,
      "ms-1",
      "positive",
      tibble::tibble(candidate_id = "a", ion_id = "i", mz = 0),
      c(1, 3),
      tolerance = 0.1,
      tolerance_unit = "mz"
    )
  )
  expect_snapshot(
    error = TRUE,
    measure_ms_targets(
      acquisition,
      "ms-1",
      "positive",
      target,
      c(1, 3),
      tolerance = 0.1,
      tolerance_unit = "Da"
    )
  )
  expect_snapshot(
    error = TRUE,
    measure_ms_targets(
      acquisition,
      "ms-1",
      "positive",
      target,
      c(1, 3),
      tolerance = 0.1,
      tolerance_unit = "mz",
      min_height = -1
    )
  )
  expect_snapshot(
    error = TRUE,
    measure_ms_targets(
      acquisition,
      "ms-1",
      "positive",
      target,
      c(1, 3),
      tolerance = 0.1,
      tolerance_unit = "mz",
      stream_id = "another-stream"
    )
  )
})

test_that("canonical m/z coordinates are required before extraction", {
  acquisition <- .ms_target_test_acquisition(
    c(1, 2, 3),
    list(c(1), c(2), c(1)),
    stream_mz_unit = "Da"
  )
  expect_snapshot(
    error = TRUE,
    measure_ms_targets(
      acquisition,
      "ms-1",
      "positive",
      tibble::tibble(candidate_id = "a", ion_id = "i", mz = 100),
      c(1, 3),
      tolerance = 0.1,
      tolerance_unit = "mz"
    )
  )
})

.target_shape <- function(
  acquisition,
  time_range,
  targets = NULL,
  peak_shape = TRUE
) {
  if (is.null(targets)) {
    targets <- tibble::tibble(candidate_id = "a", ion_id = "i", mz = 100)
  }
  measure_ms_targets(
    acquisition,
    "ms-1",
    "positive",
    targets,
    time_range,
    tolerance = 0.1,
    tolerance_unit = "mz",
    peak_shape = peak_shape
  )
}

test_that("peak shape uses only the selected irregular grid and exact crossings", {
  acquisition <- .ms_target_test_acquisition(
    times = c(0, 0.2, 1.1, 2, 4, 7, 9),
    intensities = as.list(c(20, 2, 4, 8, 5, 1, 50))
  )
  result <- .target_shape(acquisition, c(0.2, 7))
  summary <- result$summary
  expect_identical(summary$apex_scan_id, "scan-4")
  expect_equal(summary$baseline, 2)
  expect_equal(summary$prominence, 6)
  expect_identical(summary$n_local_maxima, 1L)
  expect_equal(summary$half_height_left, 1.325)
  expect_equal(summary$half_height_right, 4)
  expect_equal(summary$fwhm, 2.675)
  expect_identical(summary$shape_status, "single_peak")
  expect_identical(result$processing$peak_shape$source, "raw_selected_xic")
  expect_identical(result$processing$peak_shape$window, "time_range_closed")
})

test_that("multiple local maxima retain diagnostics without widths", {
  acquisition <- .ms_target_test_acquisition(
    times = c(0, 0.7, 1.4, 2.8, 3.1, 4.9, 8),
    intensities = list(c(1), c(4), c(4), c(2), c(8), c(5), c(1))
  )
  summary <- .target_shape(acquisition, c(0, 8))$summary
  expect_identical(summary$status, "detected")
  expect_identical(summary$apex_scan_id, "scan-5")
  expect_equal(summary$baseline, 1)
  expect_equal(summary$prominence, 7)
  expect_identical(summary$n_local_maxima, 2L)
  expect_true(is.na(summary$half_height_left))
  expect_true(is.na(summary$half_height_right))
  expect_true(is.na(summary$fwhm))
  expect_identical(summary$shape_status, "multiple_peaks")
})

test_that("ambiguous candidates retain peak-shape diagnostics", {
  acquisition <- .ms_target_test_acquisition(
    times = c(1, 2.5, 4, 6),
    intensities = list(c(1), c(5), c(2), c(1))
  )
  targets <- tibble::tibble(
    candidate_id = c("compound-a", "compound-b"),
    ion_id = c("ion-a", "ion-b"),
    mz = c(100, 100)
  )
  result <- .target_shape(acquisition, c(1, 6), targets)
  expect_identical(result$summary$status, c("ambiguous", "ambiguous"))
  expect_identical(result$summary$shape_status, c("single_peak", "single_peak"))
  expect_identical(result$summary$apex_scan_id, c("scan-2", "scan-2"))
  expect_equal(result$summary$fwhm, c(1.75, 1.75))
  expect_identical(
    result$summary$point_links[[1L]]$scan_id,
    result$traces[[1L]]$scan_id
  )
})

test_that("unavailable traces and collapsed half-heights stay explicit", {
  cases <- list(
    incomplete = .ms_target_test_acquisition(1:2, list(1, 2)),
    missing = .ms_target_test_acquisition(
      1:3,
      list(1, double(), 1),
      scan_status = c("acquired", "missing", "acquired"),
      saturated = list(FALSE, logical(), FALSE)
    ),
    saturated = .ms_target_test_acquisition(
      1:3,
      list(1, 5, 1),
      saturated = list(FALSE, TRUE, FALSE)
    ),
    tie = .ms_target_test_acquisition(1:3, list(1, 5, 5)),
    boundary_maximum = .ms_target_test_acquisition(1:3, list(1, 2, 5))
  )
  for (status in names(cases)) {
    summary <- .target_shape(cases[[status]], c(1, 3))$summary
    expect_identical(summary$status, status)
    expect_identical(summary$shape_status, "unavailable")
    expect_identical(summary$apex_scan_id, NA_character_)
    expect_identical(summary$n_local_maxima, NA_integer_)
    expect_identical(summary$fwhm, NA_real_)
  }
  acquisition <- .ms_target_test_acquisition(
    1:3,
    list(1, 1 + .Machine$double.eps, 1)
  )
  collapsed <- .target_shape(acquisition, c(1, 3))$summary
  expect_identical(collapsed$status, "detected")
  expect_identical(collapsed$shape_status, "unavailable")
  expect_identical(collapsed$n_local_maxima, 1L)
  expect_identical(collapsed$prominence, .Machine$double.eps)
  expect_identical(collapsed$fwhm, NA_real_)
})

test_that("peak-shape flag is strict and default labels remain compatible", {
  acquisition <- .ms_target_test_acquisition(
    c(1, 2, 3),
    list(c(1), c(3), c(1))
  )
  target <- tibble::tibble(
    candidate_id = "a",
    ion_id = "i",
    mz = 100,
    baseline = "label",
    shape_status = "label"
  )
  result <- measure_ms_targets(
    acquisition,
    "ms-1",
    "positive",
    target,
    c(1, 3),
    tolerance = 0.1,
    tolerance_unit = "mz"
  )
  expect_identical(result$summary$baseline, "label")
  expect_identical(result$summary$shape_status, "label")
  expect_null(result$processing$peak_shape)
  expect_snapshot(error = TRUE, .target_shape(acquisition, c(1, 3), target))
  expect_snapshot(
    error = TRUE,
    .target_shape(acquisition, c(1, 3), peak_shape = NA)
  )
  expect_snapshot(
    error = TRUE,
    .target_shape(acquisition, c(1, 3), peak_shape = c(TRUE, FALSE))
  )
})

test_that("partial retention windows compete only at shared positive points", {
  acquisition <- .ms_target_test_acquisition(
    times = 1:6,
    intensities = as.list(c(1, 5, 1, 1, 7, 1))
  )
  targets <- tibble::tibble(
    candidate_id = c("a", "b"),
    ion_id = "same-ion",
    mz = 100
  )
  extract <- function(windows) {
    .ms_targets_by_window(
      acquisition,
      "ms-1",
      "positive",
      targets,
      windows,
      tolerance = 0.1,
      tolerance_unit = "mz",
      min_height = 0
    )
  }

  windows <- list(c(1, 3), c(4, 6))
  separate <- extract(windows)
  expect_identical(separate$summary$status, c("detected", "detected"))
  expect_identical(separate$summary$apex_time, c(2, 5))
  expect_identical(separate$processing$target_windows, windows)
  expect_null(separate$processing$time_range)

  overlapping <- extract(list(c(1, 4), c(3, 6)))
  expect_identical(overlapping$summary$status, rep("ambiguous", 2))
  expect_identical(overlapping$summary$competing_candidate_ids, list("b", "a"))
  expect_error(extract(c(1, 3)), "time_ranges")
  expect_error(extract(list(c(1, 3))), "time_ranges")
  expect_error(extract(list(c(1, 3), c(6, 4))), "lower")
})
