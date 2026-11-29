# ==============================================================================
# Snapshot tests for migrated cli conditions and core print methods (#214)
# ==============================================================================

test_that("interchange I/O errors use cli formatting with caller attribution", {
  expect_snapshot(
    error = TRUE,
    write_measure_record(measure_record(), "")
  )
  expect_snapshot(
    error = TRUE,
    read_measure_record(path = "", max_bytes = 0)
  )
  expect_snapshot(
    error = TRUE,
    write_measure_nd(tibble::tibble(x = 1), "bundle")
  )
  expect_snapshot(
    error = TRUE,
    read_measure_nd(path = "", max_bytes = -5)
  )
  expect_snapshot(
    error = TRUE,
    write_measure_acquisition(
      measure_acquisition(record = measure_record()),
      ""
    )
  )
  expect_snapshot(
    error = TRUE,
    read_measure_acquisition(path = "", max_bytes = 1.5)
  )
})

test_that("record import and codec errors report user-facing callers", {
  expect_snapshot(
    error = TRUE,
    measure_record_from_long(
      data.frame(a = "s1"),
      c(sample_id = "a"),
      "src-1"
    )
  )
  expect_snapshot(
    error = TRUE,
    read_measure_record_delim(
      "https://example.com/data.csv",
      c(sample_id = "s"),
      "src-1"
    )
  )
  expect_snapshot(
    error = TRUE,
    .record_parse_delim(raw(), ",")
  )
})

test_that("whittaker smoother errors use cli formatting", {
  expect_snapshot(
    error = TRUE,
    .whittaker_smooth(1:5, w = 1:3, lambda = 10)
  )
  expect_snapshot(
    error = TRUE,
    .whittaker_smooth(1:5, w = rep(1, 5), lambda = -1)
  )
})

test_that("measure_list and measure_nd_list print methods have stable snapshots", {
  ml <- new_measure_list(list(
    new_measure_tbl(location = 1:4, value = c(0.1, 0.2, 0.3, 0.4)),
    new_measure_tbl(location = 1:6, value = c(0.2, 0.4, 0.6, 0.8, 0.5, 0.1))
  ))
  nl <- new_measure_nd_list(list(
    new_measure_nd_tbl(
      location_1 = c(1, 1, 2, 2),
      location_2 = c(254, 280, 254, 280),
      value = c(0.1, 0.2, 0.3, 0.4),
      dim_names = c("time", "wavelength"),
      dim_units = c("min", "nm")
    )
  ))

  expect_snapshot(print(ml))
  expect_snapshot(print(nl))
})
