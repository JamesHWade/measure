test_that("cluster-based deconvolution partitions multi-cluster chromatograms and recovers mixed shapes via AICc", {
  x <- seq(0, 30, by = 0.04)

  # Cluster 1 (around t = 5..7): two symmetric Gaussian peaks
  g <- gaussian_peak_model()
  p1 <- list(height = 1.8, center = 5.0, width = 0.35)
  p2 <- list(height = 1.2, center = 6.0, width = 0.35)

  # Cluster 2 (around t = 18..22): strongly tailing EMG doublet
  emg <- emg_peak_model()
  p3 <- list(height = 2.0, center = 18.0, width = 0.25, tau = 0.6)
  p4 <- list(height = 1.3, center = 19.6, width = 0.25, tau = 0.55)

  y <- peak_model_value(g, x, p1) +
    peak_model_value(g, x, p2) +
    peak_model_value(emg, x, p3) +
    peak_model_value(emg, x, p4)

  df <- tibble::tibble(
    id = 1L,
    .measures = new_measure_list(list(new_measure_tbl(x, y)))
  )

  res <- recipes::recipe(~., data = df) |>
    step_measure_peaks_detect(
      min_height = 0.2,
      min_prominence = 0.1
    ) |>
    step_measure_peaks_deconvolve(
      model = c("gaussian", "emg"),
      optimizer = "lbfgsb",
      cluster = TRUE,
      store_components = TRUE
    ) |>
    recipes::prep() |>
    recipes::bake(new_data = NULL)

  pk <- res$.peaks[[1]]
  expect_equal(nrow(pk), 4L)
  expect_equal(length(unique(pk$cluster_id)), 2L)
  expect_equal(pk$cluster_id, c(1L, 1L, 2L, 2L))

  # AICc should select Gaussian for cluster 1 and EMG for cluster 2
  expect_equal(pk$fit_model_name[1:2], c("gaussian", "gaussian"))
  expect_equal(pk$fit_model_name[3:4], c("emg", "emg"))
  expect_true(all(pk$fit_r_squared > 0.999))

  true_areas <- c(
    peak_model_area(g, p1),
    peak_model_area(g, p2),
    peak_model_area(emg, p3),
    peak_model_area(emg, p4)
  )
  fitted_areas <- vapply(
    seq_len(4L),
    function(i) peak_model_area(pk$fit_model[[i]], pk$fit_params[[i]]),
    numeric(1)
  )
  expect_equal(fitted_areas, true_areas, tolerance = 0.03)
  expect_equal(length(attr(pk, "fitted_components")), 4L)
})

test_that("exponential and tangent skimming improve rider peak area and conserve total area", {
  x <- seq(0, 15, by = 0.01)
  emg <- emg_peak_model()
  g <- gaussian_peak_model()

  # Large tailing parent peak + minor rider peak (height ratio ~ 20:1) on tail
  parent_p <- list(height = 12.0, center = 4.0, width = 0.2, tau = 0.9)
  rider_p <- list(height = 0.5, center = 6.2, width = 0.16)

  y_parent <- peak_model_value(emg, x, parent_p)
  y_rider <- peak_model_value(g, x, rider_p)
  y <- y_parent + y_rider

  true_parent_area <- sum(
    diff(x) * (y_parent[-1] + y_parent[-length(y_parent)]) / 2
  )
  true_rider_area <- sum(
    diff(x) * (y_rider[-1] + y_rider[-length(y_rider)]) / 2
  )

  df <- tibble::tibble(
    id = 1L,
    .measures = new_measure_list(list(new_measure_tbl(x, y)))
  )

  run_int <- function(skim_mode) {
    recipes::recipe(~., data = df) |>
      step_measure_peaks_detect(min_height = 0.1, min_prominence = 0.05) |>
      step_measure_peaks_integrate(
        baseline = "none",
        skim = skim_mode,
        skim_ratio = 5
      ) |>
      recipes::prep() |>
      recipes::bake(new_data = NULL) |>
      dplyr::pull(.peaks) |>
      (\(z) z[[1]])()
  }

  pk_drop <- run_int("none")
  pk_tan <- run_int("tangent")
  pk_exp <- run_int("exponential")

  expect_equal(nrow(pk_exp), 2L)
  expect_equal(pk_tan$area_basis, c("tangent_skim", "tangent_skim"))
  expect_equal(pk_exp$area_basis, c("exponential_skim", "exponential_skim"))

  # Total area is conserved across valley drop, tangent skim, and exponential skim
  expect_equal(sum(pk_tan$area), sum(pk_drop$area), tolerance = 0.01)
  expect_equal(sum(pk_exp$area), sum(pk_drop$area), tolerance = 0.01)

  # Valley drop severely overestimates the rider because of the parent's tail;
  # exponential skimming tracks the curved tail better than tangent skimming
  # and reduces rider area error by an order of magnitude.
  err_drop <- abs(pk_drop$area[2] - true_rider_area) / true_rider_area
  err_tan <- abs(pk_tan$area[2] - true_rider_area) / true_rider_area
  err_exp <- abs(pk_exp$area[2] - true_rider_area) / true_rider_area
  expect_gt(err_drop, 0.5)
  expect_lt(err_tan, err_drop)
  expect_lt(err_exp, err_tan)
  expect_lt(err_exp, 0.20)
  expect_lt(abs(pk_exp$area[1] - true_parent_area) / true_parent_area, 0.03)
})

test_that(".deconv_aicc excludes models with nonpositive denominator", {
  # n_obs = 6, n_params = 4 (EMG) -> k = 5 -> n_obs - k - 1 = 0 -> Inf
  expect_equal(.deconv_aicc(1e-6, n_obs = 6L, n_params = 4L), Inf)
  # n_obs = 6, n_params = 3 (Gaussian) -> k = 4 -> n_obs - k - 1 = 1 -> finite
  expect_true(is.finite(.deconv_aicc(0.01, n_obs = 6L, n_params = 3L)))
})

test_that("cluster deconvolution clips padding to stay clear of neighboring peaks", {
  # Broad peak at t = 5 followed by narrow baseline-resolved peak at t = 8.0
  x <- seq(0, 12, by = 0.02)
  y_broad <- 10 * exp(-0.5 * ((x - 5.0) / 0.6)^2)
  y_narrow <- 5 * exp(-0.5 * ((x - 8.0) / 0.12)^2)
  y <- y_broad + y_narrow
  df <- tibble::tibble(
    id = 1L,
    .measures = new_measure_list(list(new_measure_tbl(x, y)))
  )

  # Even with large cluster_pad = 1.5, broad peak must not absorb narrow peak
  out <- recipes::recipe(~., data = df) |>
    step_measure_peaks_detect(min_height = 0.5, min_prominence = 0.5) |>
    step_measure_peaks_deconvolve(
      model = "gaussian",
      cluster = TRUE,
      cluster_pad = 1.5
    ) |>
    recipes::prep() |>
    recipes::bake(new_data = NULL)
  pk <- out$.peaks[[1]]
  expect_equal(nrow(pk), 2L)
  expect_equal(pk$area[1], 10 * 0.6 * sqrt(2 * pi), tolerance = 0.05)
  expect_equal(pk$area[2], 5 * 0.12 * sqrt(2 * pi), tolerance = 0.05)
})

test_that("rider skimming preserves parent association across consecutive riders", {
  x <- seq(0, 16, by = 0.01)
  emg <- emg_peak_model()
  y_parent <- peak_model_value(
    emg,
    x,
    list(height = 100, center = 4.0, width = 0.25, tau = 1.8)
  )
  y_r1 <- 2.5 * exp(-0.5 * ((x - 6.6) / 0.12)^2)
  y_r2 <- 1.8 * exp(-0.5 * ((x - 7.5) / 0.12)^2)
  y <- y_parent + y_r1 + y_r2

  df <- tibble::tibble(
    id = 1L,
    .measures = new_measure_list(list(new_measure_tbl(x, y)))
  )
  run_int <- function(skim_mode, baseline_mode = "none") {
    recipes::recipe(~., data = df) |>
      step_measure_peaks_detect(
        min_height = 0.5,
        min_prominence = 0.3,
        min_distance = 0.3
      ) |>
      step_measure_peaks_integrate(
        baseline = baseline_mode,
        skim = skim_mode,
        skim_ratio = 5
      ) |>
      recipes::prep() |>
      recipes::bake(new_data = NULL) |>
      dplyr::pull(.peaks) |>
      (\(z) z[[1]])()
  }

  pk_drop <- run_int("none", "none")
  pk_exp <- run_int("exponential", "none")
  expect_equal(nrow(pk_exp), 3L)
  expect_equal(
    pk_exp$area_basis,
    c("exponential_skim", "exponential_skim", "exponential_skim")
  )
  expect_equal(sum(pk_exp$area), sum(pk_drop$area), tolerance = 0.01)
  expect_lt(pk_exp$area[2], pk_drop$area[2])
  expect_lt(pk_exp$area[3], pk_drop$area[3])
  expect_gt(pk_exp$area[1], pk_drop$area[1])

  # Local outer baseline also skims both riders without log(0) edge collapse
  pk_exp_local <- run_int("exponential", "local")
  expect_equal(
    pk_exp_local$area_basis,
    c("exponential_skim", "exponential_skim", "exponential_skim")
  )
  expect_lt(pk_exp_local$area[3], 1.5)
})
