# ==============================================================================
# Tests for vctrs, pillar, and dplyr compatibility of core measure classes (#215)
# ==============================================================================

test_that("measure_tbl preserves class when invariants hold and downgrades otherwise", {
  mt <- new_measure_tbl(location = 1:5, value = c(0.1, 0.4, 0.9, 0.5, 0.2))

  # Invariant-preserving dplyr verbs keep measure_tbl
  expect_s3_class(dplyr::filter(mt, location > 2), "measure_tbl")
  expect_s3_class(dplyr::arrange(mt, dplyr::desc(location)), "measure_tbl")
  expect_s3_class(dplyr::mutate(mt, value = value * 2), "measure_tbl")
  expect_s3_class(dplyr::slice(mt, 1:3), "measure_tbl")

  # Invariant-breaking dplyr verbs downgrade cleanly to plain tibble
  dropped <- dplyr::select(mt, location)
  expect_false(is_measure_tbl(dropped))
  expect_s3_class(dropped, "tbl_df")

  summarised <- dplyr::summarise(mt, mean_val = mean(value))
  expect_false(is_measure_tbl(summarised))
  expect_s3_class(summarised, "tbl_df")

  corrupted <- dplyr::mutate(mt, value = as.character(value))
  expect_false(is_measure_tbl(corrupted))
  expect_s3_class(corrupted, "tbl_df")
})

test_that("measure_tbl supports vctrs vec_ptype2, vec_cast, and vec_rbind", {
  mt1 <- new_measure_tbl(location = 1:3, value = c(1, 2, 3))
  mt2 <- new_measure_tbl(location = 4:5, value = c(4, 5))
  plain <- tibble::tibble(location = 6:7, value = c(6, 7))

  bound <- vctrs::vec_rbind(mt1, mt2)
  expect_s3_class(bound, "measure_tbl")
  expect_equal(nrow(bound), 5L)

  # Combining with plain tibble falls back cleanly to tbl_df
  mixed <- vctrs::vec_rbind(mt1, plain)
  expect_false(is_measure_tbl(mixed))
  expect_s3_class(mixed, "tbl_df")
  expect_equal(nrow(mixed), 5L)

  # Casting valid tibble/data.frame to measure_tbl works; invalid errors
  casted <- vctrs::vec_cast(plain, new_measure_tbl())
  expect_s3_class(casted, "measure_tbl")
  expect_equal(casted$location, 6:7)

  casted_df <- vctrs::vec_cast(as.data.frame(plain), new_measure_tbl())
  expect_s3_class(casted_df, "measure_tbl")

  expect_error(
    vctrs::vec_cast(tibble::tibble(x = 1:3), new_measure_tbl()),
    class = "vctrs_error_incompatible_type"
  )

  # Casting measure_tbl to tibble / data.frame strips subclass
  as_tib <- vctrs::vec_cast(
    mt1,
    tibble::tibble(location = double(), value = double())
  )
  expect_false(is_measure_tbl(as_tib))
  expect_s3_class(as_tib, "tbl_df")

  as_df <- vctrs::vec_cast(
    mt1,
    data.frame(location = double(), value = double())
  )
  expect_identical(class(as_df), "data.frame")
})

test_that("measure_list supports vctrs vec_c, vec_cast, and vec_restore", {
  mt1 <- new_measure_tbl(1:3, c(1, 2, 3))
  mt2 <- new_measure_tbl(1:3, c(4, 5, 6))
  ml1 <- new_measure_list(list(mt1))
  ml2 <- new_measure_list(list(mt2))

  combined <- vctrs::vec_c(ml1, ml2)
  expect_s3_class(combined, "measure_list")
  expect_length(combined, 2L)

  # Casting between list and untagged measure_list
  from_list <- vctrs::vec_cast(list(mt1, mt2), new_measure_list())
  expect_s3_class(from_list, "measure_list")
  expect_length(from_list, 2L)

  to_list <- vctrs::vec_cast(ml1, list())
  expect_identical(class(to_list), "list")
  expect_length(to_list, 1L)
  expect_true(is_measure_tbl(to_list[[1L]]))

  # Tagged measure_list rejects casting from non-empty untagged list
  tagged <- set_measure_value_metadata(
    ml1,
    quantity = "absorbance",
    unit = "AU"
  )
  expect_error(
    vctrs::vec_cast(list(mt2), tagged),
    class = "vctrs_error_incompatible_type"
  )

  # Empty list casts cleanly into tagged measure_list preserving metadata
  empty_tagged <- vctrs::vec_cast(list(), tagged)
  expect_s3_class(empty_tagged, "measure_list")
  expect_length(empty_tagged, 0L)
  expect_identical(
    measure_value_metadata(empty_tagged),
    list(quantity = "absorbance", unit = "AU")
  )
})

test_that("measure_nd_tbl and measure_nd_list support vctrs and dplyr verbs", {
  m1 <- new_measure_nd_tbl(
    location_1 = c(1, 1, 2, 2),
    location_2 = c(10, 20, 10, 20),
    value = c(0.1, 0.2, 0.3, 0.4),
    dim_names = c("time", "wavelength"),
    dim_units = c("min", "nm")
  )
  m2 <- new_measure_nd_tbl(
    location_1 = c(3, 3),
    location_2 = c(10, 20),
    value = c(0.5, 0.6),
    dim_names = c("time", "wavelength"),
    dim_units = c("min", "nm")
  )
  m_other <- new_measure_nd_tbl(
    location_1 = c(1, 2),
    location_2 = c(10, 20),
    value = c(0.1, 0.2),
    dim_names = c("rt", "mz")
  )

  # dplyr verbs preserve or downgrade cleanly
  filtered <- dplyr::filter(m1, location_1 == 1)
  expect_s3_class(filtered, "measure_nd_tbl")
  expect_identical(attr(filtered, "dim_names"), c("time", "wavelength"))

  dropped <- dplyr::select(m1, location_1, value)
  expect_false(is_measure_nd_tbl(dropped))
  expect_s3_class(dropped, "tbl_df")

  # vec_rbind preserves matching metadata and rejects mismatched metadata
  bound <- vctrs::vec_rbind(m1, m2)
  expect_s3_class(bound, "measure_nd_tbl")
  expect_equal(nrow(bound), 6L)

  expect_error(
    vctrs::vec_rbind(m1, m_other),
    class = "vctrs_error_incompatible_type"
  )

  # measure_nd_list vctrs combining, slicing, and casting
  m3d <- new_measure_nd_tbl(
    location_1 = c(1, 2),
    location_2 = c(10, 20),
    location_3 = c(100, 200),
    value = c(0.1, 0.2)
  )
  nl1 <- new_measure_nd_list(list(m1))
  nl2 <- new_measure_nd_list(list(m2))
  nl_3d <- new_measure_nd_list(list(m3d))

  combined_nl <- vctrs::vec_c(nl1, nl2)
  expect_s3_class(combined_nl, "measure_nd_list")
  expect_length(combined_nl, 2L)

  expect_error(
    vctrs::vec_c(nl1, nl_3d),
    class = "vctrs_error_incompatible_type"
  )

  plain_nl <- vctrs::vec_cast(nl1, list())
  expect_identical(class(plain_nl), "list")
  expect_true(is_measure_nd_tbl(plain_nl[[1L]]))

  # Casting plain lists into measure_nd_list preserves nD class and dimensionality
  from_list_2d <- vctrs::vec_cast(list(m1, m2), nl1)
  expect_s3_class(from_list_2d, "measure_nd_list")
  expect_length(from_list_2d, 2L)
  expect_identical(measure_ndim(from_list_2d), 2L)

  from_list_3d <- vctrs::vec_cast(list(m3d), nl_3d)
  expect_s3_class(from_list_3d, "measure_nd_list")
  expect_identical(measure_ndim(from_list_3d), 3L)

  # Empty list preserves target dimensionality prototype (e.g., 3D)
  empty_3d <- vctrs::vec_cast(list(), nl_3d)
  expect_s3_class(empty_3d, "measure_nd_list")
  expect_length(empty_3d, 0L)
  expect_identical(measure_ndim(empty_3d), 3L)

  # Mismatched dimensionality or invalid elements error cleanly
  expect_error(
    vctrs::vec_cast(list(m1), nl_3d),
    class = "vctrs_error_incompatible_type"
  )
  expect_error(
    vctrs::vec_cast(list(new_measure_tbl(1:2, c(1, 2))), nl1),
    class = "vctrs_error_incompatible_type"
  )
  expect_error(
    vctrs::vec_cast(list(m1), new_measure_list()),
    class = "vctrs_error_incompatible_type"
  )

  # Casting plain tibble/data.frame into measure_nd_tbl preserves class & attrs
  plain_2d <- tibble::tibble(
    location_1 = c(1, 2),
    location_2 = c(10, 20),
    value = c(0.5, 0.6)
  )
  casted_2d <- vctrs::vec_cast(plain_2d, m1)
  expect_s3_class(casted_2d, "measure_nd_tbl")
  expect_identical(attr(casted_2d, "dim_names"), c("time", "wavelength"))
  expect_identical(attr(casted_2d, "dim_units"), c("min", "nm"))

  casted_2d_df <- vctrs::vec_cast(as.data.frame(plain_2d), m1)
  expect_s3_class(casted_2d_df, "measure_nd_tbl")

  expect_error(
    vctrs::vec_cast(tibble::tibble(location_1 = 1:2, value = 1:2), m1),
    class = "vctrs_error_incompatible_type"
  )
})

test_that("measure_tbl and measure_nd_tbl use pillar tbl_sum headers", {
  mt <- new_measure_tbl(location = 1:3, value = c(0.1, 0.5, 0.2))
  m2d <- new_measure_nd_tbl(
    location_1 = c(1, 2),
    location_2 = c(10, 20),
    value = c(0.1, 0.2),
    dim_names = c("time", "wavelength")
  )

  expect_snapshot(print(mt))
  expect_snapshot(print(m2d))
})
