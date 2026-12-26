test_that("step_measure_align_icoshift aligns both global and interval-specific shifts while preserving peak areas", {
  x <- seq(0, 40, by = 0.05)

  make_chrom <- function(shift_early, shift_late) {
    2.0 *
      exp(-0.5 * ((x - (8 + shift_early)) / 0.4)^2) +
      1.5 * exp(-0.5 * ((x - (16 + shift_early)) / 0.45)^2) +
      1.8 * exp(-0.5 * ((x - (28 + shift_late)) / 0.5)^2) +
      1.2 * exp(-0.5 * ((x - (34 + shift_late)) / 0.4)^2)
  }

  # Reference + shifted runs with DIFFERENT early vs late retention drift
  ref <- make_chrom(0, 0)
  run2 <- make_chrom(0.45, -0.55)
  run3 <- make_chrom(-0.40, 0.50)

  df <- tibble::tibble(
    id = c("R1", "R2", "R3"),
    .measures = new_measure_list(list(
      new_measure_tbl(x, ref),
      new_measure_tbl(x, run2),
      new_measure_tbl(x, run3)
    ))
  )

  # Pre-alignment correlation to reference is low
  pre_cor2 <- stats::cor(ref, run2)
  pre_cor3 <- stats::cor(ref, run3)
  expect_lt(pre_cor2, 0.8)
  expect_lt(pre_cor3, 0.8)

  res <- recipes::recipe(~., data = df) |>
    step_measure_align_icoshift(
      intervals = list(c(0, 22), c(22, 40)),
      max_shift = 20L,
      co_shift = FALSE,
      reference = "first"
    ) |>
    recipes::prep() |>
    recipes::bake(new_data = NULL)

  a2 <- res$.measures[[2]]$value
  a3 <- res$.measures[[3]]$value
  expect_gt(stats::cor(ref, a2), 0.999)
  expect_gt(stats::cor(ref, a3), 0.999)

  # Total area is preserved under rigid interval shifting
  trapz <- function(xx, yy) sum(diff(xx) * (yy[-1] + yy[-length(yy)]) / 2)
  expect_equal(trapz(x, a2), trapz(x, run2), tolerance = 1e-3)
  expect_equal(trapz(x, a3), trapz(x, run3), tolerance = 1e-3)
})

test_that("measure_retention_index matches exact Kovats and Van den Dool-Kratz formulas", {
  # Exact n-alkane isothermal ladder: t'_R(n) = 0.5 * 2^(n - 8) + t0
  t0 <- 1.2
  carbons <- c(8, 9, 10, 11, 12)
  t_alk <- t0 + 0.5 * 2^(carbons - 8)
  alkanes <- data.frame(carbon = carbons, location = t_alk)

  # An analyte at t'_R = 0.5 * 2^(9.35 - 8) has exact Kovats RI = 935.0
  t_target <- t0 + 0.5 * 2^(9.35 - 8)
  res_kov <- measure_retention_index(
    c(t_alk[1], t_target, t_alk[5] + 2.0),
    standards = alkanes,
    method = "kovats",
    dead_time = t0,
    extrapolate = "none"
  )
  expect_s3_class(res_kov, "measure_retention_index")
  expect_equal(res_kov$retention_index[1], 800, tolerance = 1e-10)
  expect_equal(res_kov$retention_index[2], 935, tolerance = 1e-10)
  expect_true(is.na(res_kov$retention_index[3]))
  expect_equal(res_kov$bracketed, c(TRUE, TRUE, FALSE))

  # Linear Van den Dool-Kratz temperature-programmed ladder
  prog_alkanes <- data.frame(
    carbon = c(10, 12, 14, 16),
    location = c(4.0, 8.0, 12.0, 16.0)
  )
  res_lin <- measure_retention_index(
    c(6.0, 13.5, 18.0),
    standards = prog_alkanes,
    method = "linear",
    extrapolate = "warn"
  ) |>
    suppressWarnings()
  expect_equal(res_lin$retention_index, c(1100, 1475, 1700), tolerance = 1e-10)
  expect_equal(res_lin$bracketed, c(TRUE, TRUE, FALSE))

  # Recipe integration with step_measure_retention_index()
  x <- seq(0, 20, by = 0.02)
  y <- 1.5 *
    exp(-0.5 * ((x - 6.0) / 0.15)^2) +
    1.2 * exp(-0.5 * ((x - 13.5) / 0.15)^2)
  df <- tibble::tibble(
    id = 1L,
    .measures = new_measure_list(list(new_measure_tbl(x, y)))
  )
  rec_out <- recipes::recipe(~., data = df) |>
    step_measure_peaks_detect(min_height = 0.2, min_prominence = 0.2) |>
    step_measure_retention_index(standards = prog_alkanes, method = "linear") |>
    recipes::prep() |>
    recipes::bake(new_data = NULL)
  pk <- rec_out$.peaks[[1]]
  expect_equal(pk$retention_index, c(1100, 1475), tolerance = 1.0)
  expect_equal(pk$ri_bracketed, c(TRUE, TRUE))
})

test_that("step_measure_align_icoshift rejects overlapping intervals and deduplicates shared boundary points", {
  df <- tibble::tibble(
    id = 1L,
    .measures = new_measure_list(list(new_measure_tbl(
      seq(0, 10, by = 0.5),
      rep(1, 21)
    )))
  )
  expect_error(
    step_measure_align_icoshift(
      recipes::recipe(~., data = df),
      intervals = list(c(0, 6), c(4, 10))
    ),
    "disjoint"
  )
  # Touching intervals share boundary x = 5: must be assigned to only one segment
  ivs <- .icoshift_resolve_intervals(
    seq(0, 10, by = 0.5),
    list(c(5, 10), c(0, 5))
  )
  expect_equal(length(ivs), 2L)
  expect_lt(ivs[[1]][2], ivs[[2]][1])

  # Descending coordinate grids (e.g. NMR ppm) resolve both intervals disjointly
  ivs_desc <- .icoshift_resolve_intervals(
    seq(10, 0, by = -0.5),
    list(c(0, 5), c(5, 10))
  )
  expect_equal(length(ivs_desc), 2L)
  expect_equal(
    length(intersect(
      seq.int(ivs_desc[[1]][1], ivs_desc[[1]][2]),
      seq.int(ivs_desc[[2]][1], ivs_desc[[2]][2])
    )),
    0L
  )

  # Irregularly spaced coordinate grids must be rejected during prep()
  df_irreg <- tibble::tibble(
    id = 1:2,
    .measures = new_measure_list(list(
      new_measure_tbl(c(0, 1, 2, 3, 10, 20), c(0, 0, 1, 0, 0, 0)),
      new_measure_tbl(c(0, 1, 2, 3, 10, 20), c(0, 0, 0, 1, 0, 0))
    ))
  )
  expect_error(
    recipes::recipe(~., data = df_irreg) |>
      step_measure_align_icoshift(
        intervals = 1L,
        max_shift = 1L,
        co_shift = FALSE
      ) |>
      recipes::prep(),
    "regularly spaced"
  )
})
