test_that("bemg_peak_model reduces cleanly to Gaussian and EMG limits", {
  bemg <- bemg_peak_model()
  gauss <- gaussian_peak_model()
  emg <- emg_peak_model()
  x <- seq(0, 15, by = 0.05)

  expect_s3_class(bemg, "bemg_peak_model")
  expect_true(has_peak_model("bemg"))

  # Gaussian limit (tau_left = tau_right = 0)
  y_b0 <- peak_model_value(
    bemg,
    x,
    list(height = 2, center = 7, width = 0.4, tau_left = 0, tau_right = 0)
  )
  y_g <- peak_model_value(gauss, x, list(height = 2, center = 7, width = 0.4))
  expect_equal(y_b0, y_g, tolerance = 1e-12)

  # Right-tailing EMG limit (tau_left = 0)
  y_br <- peak_model_value(
    bemg,
    x,
    list(height = 2, center = 7, width = 0.4, tau_left = 0, tau_right = 0.6)
  )
  y_emg <- peak_model_value(
    emg,
    x,
    list(height = 2, center = 7, width = 0.4, tau = 0.6)
  )
  expect_equal(y_br, y_emg, tolerance = 1e-12)

  # Mirror symmetry for left-fronting vs right-tailing
  y_bl <- peak_model_value(
    bemg,
    x,
    list(height = 2, center = 7, width = 0.4, tau_left = 0.6, tau_right = 0)
  )
  y_br_mirror <- peak_model_value(
    bemg,
    14 - x,
    list(height = 2, center = 7, width = 0.4, tau_left = 0, tau_right = 0.6)
  )
  expect_equal(y_bl, y_br_mirror, tolerance = 1e-12)
})

test_that("bemg_peak_model analytical areas and mode match numerical integration", {
  bemg <- bemg_peak_model()
  cases <- list(
    list(height = 3, center = 6, width = 0.3, tau_left = 0.5, tau_right = 0.15),
    list(
      height = 1.5,
      center = 10,
      width = 0.25,
      tau_left = 0.08,
      tau_right = 0.7
    ),
    list(height = 2, center = 5, width = 0.4, tau_left = 0.4, tau_right = 0.4)
  )

  for (p in cases) {
    fn <- function(x) peak_model_value(bemg, x, p)
    full_num <- stats::integrate(fn, -30, 50, rel.tol = 1e-10)$value
    expect_equal(peak_model_area(bemg, p), full_num, tolerance = 1e-7)

    sub_range <- c(p$center - 0.8, p$center + 1.2)
    sub_num <- stats::integrate(
      fn,
      sub_range[1],
      sub_range[2],
      rel.tol = 1e-10
    )$value
    expect_equal(
      peak_model_area(bemg, p, x_range = sub_range),
      sub_num,
      tolerance = 1e-7
    )

    mode_est <- .bemg_peak_mode(p)
    x_fine <- seq(p$center - 3, p$center + 3, by = 1e-3)
    expect_equal(mode_est, x_fine[which.max(fn(x_fine))], tolerance = 2e-3)
  }
})

test_that("fraser_suzuki_peak_model matches exact apex, gradient, and area formulas", {
  fs <- fraser_suzuki_peak_model()
  gauss <- gaussian_peak_model()
  x <- seq(0, 15, by = 0.05)

  expect_s3_class(fs, "fraser_suzuki_peak_model")
  expect_true(has_peak_model("fraser_suzuki"))

  # Gaussian limit at asymmetry = 0
  y_fs0 <- peak_model_value(
    fs,
    x,
    list(height = 2.5, center = 7, width = 0.5, asymmetry = 0)
  )
  y_g <- peak_model_value(gauss, x, list(height = 2.5, center = 7, width = 0.5))
  expect_equal(y_fs0, y_g, tolerance = 1e-12)

  for (asym in c(-0.4, -1e-7, 0, 1e-7, 0.35)) {
    p <- list(height = 2.5, center = 7, width = 0.45, asymmetry = asym)
    expect_equal(peak_model_value(fs, p$center, p), p$height, tolerance = 1e-12)

    # Exact gradient vs central finite differences
    grad_analytic <- peak_model_gradient(fs, x, p)
    grad_num <- peak_model_gradient_numerical(fs, x, p, eps = 1e-6)
    expect_equal(grad_analytic, grad_num, tolerance = 1e-5)

    # Exact full and partial interval areas vs numerical quadrature
    fn <- function(t) peak_model_value(fs, t, p)
    full_num <- stats::integrate(fn, -20, 40, rel.tol = 1e-10)$value
    expect_equal(peak_model_area(fs, p), full_num, tolerance = 1e-7)

    # Interval crossing the finite support boundary as well as interior intervals
    for (rng in list(c(6.2, 8.1), c(2.0, 7.5), c(6.5, 14.0))) {
      sub_num <- stats::integrate(fn, rng[1], rng[2], rel.tol = 1e-10)$value
      expect_equal(
        peak_model_area(fs, p, x_range = rng),
        sub_num,
        tolerance = 1e-6
      )
    }
  }
})

test_that("BEMG and Fraser-Suzuki deconvolve overlapping asymmetric peaks accurately", {
  x <- seq(0, 15, by = 0.02)

  # Fronting peak + tailing peak modeled with BEMG
  bemg <- bemg_peak_model()
  p1 <- list(
    height = 1.6,
    center = 5.5,
    width = 0.25,
    tau_left = 0.4,
    tau_right = 0.05
  )
  p2 <- list(
    height = 1.2,
    center = 7.0,
    width = 0.25,
    tau_left = 0.05,
    tau_right = 0.45
  )
  y_bemg <- peak_model_value(bemg, x, p1) + peak_model_value(bemg, x, p2)

  df_bemg <- tibble::tibble(
    id = 1L,
    .measures = new_measure_list(list(new_measure_tbl(x, y_bemg)))
  )
  out_bemg <- recipes::recipe(~., data = df_bemg) |>
    step_measure_peaks_detect(min_height = 0.2, min_prominence = 0.1) |>
    step_measure_peaks_deconvolve(model = "bemg", optimizer = "lbfgsb") |>
    recipes::prep() |>
    recipes::bake(new_data = NULL)

  pk_b <- out_bemg$.peaks[[1]]
  expect_equal(nrow(pk_b), 2L)
  expect_gt(pk_b$fit_r_squared[1], 0.999)
  true_areas_b <- c(peak_model_area(bemg, p1), peak_model_area(bemg, p2))
  fitted_areas_b <- vapply(
    seq_len(2L),
    function(i) peak_model_area(pk_b$fit_model[[i]], pk_b$fit_params[[i]]),
    numeric(1)
  )
  expect_equal(fitted_areas_b, true_areas_b, tolerance = 0.02)

  # Overlapping Fraser-Suzuki peaks
  fs <- fraser_suzuki_peak_model()
  f1 <- list(height = 2.0, center = 5.0, width = 0.3, asymmetry = -0.25)
  f2 <- list(height = 1.4, center = 6.3, width = 0.35, asymmetry = 0.30)
  y_fs <- peak_model_value(fs, x, f1) + peak_model_value(fs, x, f2)

  df_fs <- tibble::tibble(
    id = 1L,
    .measures = new_measure_list(list(new_measure_tbl(x, y_fs)))
  )
  out_fs <- recipes::recipe(~., data = df_fs) |>
    step_measure_peaks_detect(min_height = 0.2, min_prominence = 0.1) |>
    step_measure_peaks_deconvolve(
      model = "fraser_suzuki",
      optimizer = "lbfgsb"
    ) |>
    recipes::prep() |>
    recipes::bake(new_data = NULL)

  pk_f <- out_fs$.peaks[[1]]
  expect_equal(nrow(pk_f), 2L)
  expect_gt(pk_f$fit_r_squared[1], 0.999)
  true_areas_f <- c(peak_model_area(fs, f1), peak_model_area(fs, f2))
  fitted_areas_f <- vapply(
    seq_len(2L),
    function(i) peak_model_area(pk_f$fit_model[[i]], pk_f$fit_params[[i]]),
    numeric(1)
  )
  expect_equal(fitted_areas_f, true_areas_f, tolerance = 0.02)
})

test_that("measure_peak_sst and step_measure_peaks_properties match USP <621> / EP 2.2.46", {
  x <- seq(0, 20, by = 0.005)
  sigma1 <- 0.2
  sigma2 <- 0.25
  t1 <- 6.0
  t2 <- 9.0
  t0 <- 1.5

  # Pure baseline-separated Gaussians plus low-amplitude known noise
  set.seed(42)
  noise <- stats::rnorm(length(x), sd = 0.002)
  y_clean <- 2.0 *
    exp(-0.5 * ((x - t1) / sigma1)^2) +
    1.5 * exp(-0.5 * ((x - t2) / sigma2)^2)
  y <- y_clean + noise

  df <- tibble::tibble(
    id = 1L,
    .measures = new_measure_list(list(new_measure_tbl(x, y)))
  )
  res <- recipes::recipe(~., data = df) |>
    step_measure_peaks_detect(min_height = 0.2, min_prominence = 0.2) |>
    step_measure_peaks_properties(
      properties = "sst",
      dead_time = t0,
      noise_window = c(14, 19)
    ) |>
    recipes::prep() |>
    recipes::bake(new_data = NULL)

  pk <- res$.peaks[[1]]
  expect_equal(nrow(pk), 2L)

  expected_fwhm <- 2 * sqrt(2 * log(2)) * c(sigma1, sigma2)
  expect_equal(pk$fwhm, expected_fwhm, tolerance = 0.02)
  expect_equal(pk$tailing_factor, c(1.0, 1.0), tolerance = 0.03)
  expect_equal(pk$asymmetry, c(1.0, 1.0), tolerance = 0.03)

  expected_plates <- c((t1 / sigma1)^2, (t2 / sigma2)^2)
  expect_equal(pk$plates, expected_plates, tolerance = 0.03)
  expect_equal(pk$plates_tangent, expected_plates, tolerance = 0.05)
  expect_equal(pk$plates_foley_dorsey, expected_plates, tolerance = 0.05)

  # Harmonized Rs = 1.18 * (t2 - t1) / (W0.5_1 + W0.5_2)
  expected_rs <- 1.18 * (t2 - t1) / sum(expected_fwhm)
  expect_true(is.na(pk$resolution[1]))
  expect_equal(pk$resolution[2], expected_rs, tolerance = 0.02)

  # Retention factor k' and selectivity alpha
  expect_equal(pk$retention_factor, (c(t1, t2) - t0) / t0, tolerance = 0.01)
  expect_true(is.na(pk$selectivity[1]))
  expect_equal(
    pk$selectivity[2],
    ((t2 - t0) / t0) / ((t1 - t0) / t0),
    tolerance = 0.01
  )

  # SNR checks
  expect_true(all(pk$snr > 100))
  expect_equal(pk$snr_mad, c(2.0, 1.5) / 0.002, tolerance = 0.15)
  expect_equal(pk$saturated, c(FALSE, FALSE))
})

test_that("measure_peak_sst captures asymmetry, p/v ratio, and flat-top saturation", {
  x <- seq(0, 15, by = 0.005)
  fs <- fraser_suzuki_peak_model()

  # Known Fraser-Suzuki asymmetry: As = exp(a * sqrt(2 * log(10)))
  a_tail <- 0.3
  p_tail <- list(height = 2.0, center = 5.0, width = 0.25, asymmetry = a_tail)
  y_tail <- peak_model_value(fs, x, p_tail)

  pk_in <- new_peaks_tbl(
    peak_id = 1L,
    location = 5.0,
    height = 2.0,
    left_base = 3.0,
    right_base = 9.0,
    area = NA_real_
  )
  sst_tail <- measure_peak_sst(x, y_tail, pk_in)
  expected_as <- exp(a_tail * sqrt(2 * log(10)))
  expect_equal(sst_tail$asymmetry, expected_as, tolerance = 0.01)
  expect_gt(sst_tail$tailing_factor, 1.2)
  expect_lt(sst_tail$plates_foley_dorsey, sst_tail$plates)

  # Partially resolved doublet -> finite peak-to-valley ratio p/v
  y_doublet <- 1.5 *
    exp(-0.5 * ((x - 5.0) / 0.35)^2) +
    1.2 * exp(-0.5 * ((x - 5.95) / 0.35)^2)
  df_d <- tibble::tibble(
    id = 1L,
    .measures = new_measure_list(list(new_measure_tbl(x, y_doublet)))
  )
  out_d <- recipes::recipe(~., data = df_d) |>
    step_measure_peaks_detect(min_height = 0.1, min_prominence = 0.05) |>
    step_measure_peaks_properties(c("resolution", "peak_valley_ratio")) |>
    recipes::prep() |>
    recipes::bake(new_data = NULL)
  pk_d <- out_d$.peaks[[1]]
  expect_equal(nrow(pk_d), 2L)
  expect_true(is.finite(pk_d$peak_valley_ratio[2]))
  expect_gt(pk_d$peak_valley_ratio[2], 1.0)
  expect_lt(pk_d$resolution[2], 1.5)

  # Clipped / flat-top detector saturation detection
  y_clipped <- pmin(2.0 * exp(-0.5 * ((x - 6.0) / 0.3)^2), 1.5)
  pk_clip <- new_peaks_tbl(
    peak_id = 1L,
    location = 6.0,
    height = 1.5,
    left_base = 4.5,
    right_base = 7.5,
    area = NA_real_
  )
  sst_clip <- measure_peak_sst(x, y_clipped, pk_clip, properties = "saturated")
  expect_true(sst_clip$saturated[1])

  # Tightly cropped chromatogram lacking a 5 * FWHM peak-free stretch returns NA
  # for automatic compendial SNR, while an explicit noise_window still works
  x_short <- seq(4.0, 6.0, by = 0.01)
  set.seed(11)
  y_short <- 2.0 *
    exp(-0.5 * ((x_short - 5.0) / 0.25)^2) +
    rnorm(length(x_short), 0, 0.002)
  pk_short <- new_peaks_tbl(
    peak_id = 1L,
    location = 5.0,
    height = 2.0,
    left_base = 4.2,
    right_base = 5.8,
    area = NA_real_
  )
  sst_short <- measure_peak_sst(x_short, y_short, pk_short, properties = "snr")
  expect_true(is.na(sst_short$snr[1]))
  sst_explicit <- measure_peak_sst(
    x_short,
    y_short,
    pk_short,
    properties = "snr",
    noise_window = c(4.0, 4.2)
  )
  expect_true(is.finite(sst_explicit$snr[1]))
})
