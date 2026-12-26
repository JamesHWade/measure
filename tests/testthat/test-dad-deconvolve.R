test_that("measure_dad_purity distinguishes spectrally pure and coeluting peaks", {
  set.seed(123)
  times <- seq(0, 10, by = 0.05)
  wls <- seq(210, 350, by = 5)

  # Two distinct UV chromophore spectra
  s1 <- exp(-0.5 * ((wls - 250) / 18)^2) +
    0.3 * exp(-0.5 * ((wls - 300) / 22)^2)
  s2 <- exp(-0.5 * ((wls - 285) / 20)^2) +
    0.25 * exp(-0.5 * ((wls - 225) / 15)^2)
  s1 <- s1 / sqrt(sum(s1^2))
  s2 <- s2 / sqrt(sum(s2^2))

  c1 <- 2.0 * exp(-0.5 * ((times - 5.0) / 0.4)^2)
  c2 <- 1.1 * exp(-0.5 * ((times - 5.5) / 0.4)^2)
  noise <- matrix(
    stats::rnorm(length(times) * length(wls), sd = 0.002),
    nrow = length(times)
  )

  # 1. Pure single component
  D_pure <- outer(c1, s1) + noise
  pur_pure <- measure_dad_purity(D_pure, times = times, wavelengths = wls)
  expect_s3_class(pur_pure, "measure_dad_purity")
  expect_true(pur_pure$is_spectrally_homogeneous)
  expect_equal(pur_pure$estimated_rank, 1L)
  expect_lt(pur_pure$max_purity_ratio, 1.0)
  expect_gt(pur_pure$variance_explained_1, 0.999)
  expect_match(pur_pure$caveat, "does not prove chemical purity")

  # 2. Heavily overlapping coeluting pair (single merged apex in total absorbance!)
  D_mix <- outer(c1, s1) + outer(c2, s2) + noise
  pur_mix <- measure_dad_purity(D_mix, times = times, wavelengths = wls)
  expect_false(pur_mix$is_spectrally_homogeneous)
  expect_gte(pur_mix$estimated_rank, 2L)
  expect_gt(pur_mix$max_purity_ratio, 1.0)
  expect_true(max(pur_mix$profile$efa_sv2, na.rm = TRUE) > 0.1)
})

test_that("measure_dad_deconvolve resolves coeluting BEMG peaks with hidden shoulder", {
  set.seed(99)
  times <- seq(2, 10, by = 0.05)
  wls <- seq(210, 350, by = 5)

  bemg <- bemg_peak_model()
  p1 <- list(
    height = 1.8,
    center = 5.0,
    width = 0.28,
    tau_left = 0.05,
    tau_right = 0.35
  )
  p2 <- list(
    height = 1.0,
    center = 5.65,
    width = 0.30,
    tau_left = 0.05,
    tau_right = 0.30
  )
  c1 <- peak_model_value(bemg, times, p1)
  c2 <- peak_model_value(bemg, times, p2)

  s1 <- exp(-0.5 * ((wls - 245) / 16)^2)
  s2 <- exp(-0.5 * ((wls - 295) / 18)^2)
  s1 <- s1 / sqrt(sum(s1^2))
  s2 <- s2 / sqrt(sum(s2^2))

  noise <- matrix(
    stats::rnorm(length(times) * length(wls), sd = 0.0015),
    nrow = length(times)
  )
  D_mix <- outer(c1, s1) + outer(c2, s2) + noise

  dt <- diff(times)
  true_areas <- c(
    sum(dt * (c1[-1] + c1[-length(c1)]) / 2) * sum(s1),
    sum(dt * (c2[-1] + c2[-length(c2)]) / 2) * sum(s2)
  )
  true_rel <- true_areas / sum(true_areas)

  # Parametric MOCCA2-style BEMG + NNLS deconvolution (auto k!)
  res_par <- measure_dad_deconvolve(
    D_mix,
    times = times,
    wavelengths = wls,
    n_components = "auto",
    method = "parametric",
    shape = "bemg"
  )
  expect_s3_class(res_par, "measure_dad_deconvolution")
  expect_equal(res_par$status, "resolved")
  expect_equal(res_par$n_components, 2L)
  expect_gt(res_par$r_squared, 0.999)
  expect_equal(res_par$components$relative_area, true_rel, tolerance = 0.02)
  expect_equal(res_par$components$total_area, true_areas, tolerance = 0.03)

  # Recovered UV spectra must closely match true s1, s2 (cosine > 0.998)
  expect_gt(sum(res_par$spectra[1, ] * s1), 0.998)
  expect_gt(sum(res_par$spectra[2, ] * s2), 0.998)

  # Constrained MCR-ALS with PAVA unimodality also resolves both components cleanly
  res_mcr <- measure_dad_deconvolve(
    D_mix,
    times = times,
    wavelengths = wls,
    n_components = 2L,
    method = "mcr_als",
    unimodality = TRUE
  )
  expect_equal(res_mcr$status, "resolved")
  expect_gt(res_mcr$r_squared, 0.998)
  expect_equal(res_mcr$components$relative_area, true_rel, tolerance = 0.06)

  # tidy() returns components, profiles, and spectra cleanly
  expect_equal(nrow(tidy(res_par, "components")), 2L)
  expect_equal(nrow(tidy(res_par, "profiles")), 2L * length(times))
  expect_equal(nrow(tidy(res_par, "spectra")), 2L * length(wls))
})

test_that("measure_dad_deconvolve explicitly flags unidentifiable collinear spectra and supports blank subtraction", {
  times <- seq(0, 10, by = 0.1)
  wls <- seq(220, 320, by = 10)
  s_same <- exp(-0.5 * ((wls - 260) / 20)^2)
  s_same <- s_same / sqrt(sum(s_same^2))

  c1 <- 1.5 * exp(-0.5 * ((times - 4.5) / 0.4)^2)
  c2 <- 1.0 * exp(-0.5 * ((times - 5.3) / 0.4)^2)
  blank_drift <- outer(0.05 + 0.02 * times, rep(1, length(wls)))
  D_collinear <- outer(c1 + c2, s_same) + blank_drift

  # Forced k = 2 on identical spectra MUST flag unresolved_collinear!
  res_col <- measure_dad_deconvolve(
    D_collinear,
    times = times,
    wavelengths = wls,
    blank = blank_drift,
    n_components = 2L,
    method = "parametric",
    shape = "gaussian"
  )
  expect_true(res_col$blank_subtracted)
  expect_equal(res_col$status, "unresolved_collinear")
  expect_gt(length(res_col$warnings), 0L)

  # Auto k on identical spectra with collinearity guard stops at 1 component
  res_auto <- measure_dad_deconvolve(
    D_collinear,
    times = times,
    wavelengths = wls,
    blank = blank_drift,
    n_components = "auto",
    method = "parametric",
    shape = "gaussian"
  )
  expect_equal(res_auto$n_components, 1L)
  expect_equal(res_auto$status, "single_component")
})

test_that("parametric BEMG params reproduce profiles and saturated acquisitions warn", {
  times <- seq(0, 10, by = 0.08)
  wls <- seq(220, 320, by = 10)
  bemg <- bemg_peak_model()
  c1 <- peak_model_value(
    bemg,
    times,
    list(
      height = 2.0,
      center = 4.2,
      width = 0.25,
      tau_left = 0.05,
      tau_right = 0.5
    )
  )
  s1 <- exp(-0.5 * ((wls - 250) / 18)^2)
  s1 <- s1 / sqrt(sum(s1^2))
  D <- outer(c1, s1)

  res <- measure_dad_deconvolve(
    D,
    times = times,
    wavelengths = wls,
    n_components = 1L,
    method = "parametric",
    shape = "bemg"
  )
  re_eval <- peak_model_value(bemg, res$times, res$components$params[[1]])
  expect_equal(re_eval, res$profiles[, 1], tolerance = 1e-6)

  # Saturated acquisition array carries saturated_scans and warning into deconvolve
  grid <- expand.grid(time = times, wavelength = wls)
  sat_flag <- grid$time >= 4.2 & grid$time <= 4.5 & grid$wavelength == 250
  arr_tbl <- new_measure_nd_tbl(
    location_1 = grid$time,
    location_2 = grid$wavelength,
    value = as.vector(D),
    dim_names = c("time", "wavelength"),
    dim_units = c("min", "nm")
  )
  acq <- structure(
    list(
      arrays = tibble::tibble(
        array_id = "dad-sat",
        stream_id = "s1",
        .measures = list(arr_tbl),
        .saturated = list(sat_flag)
      ),
      streams = tibble::tibble(
        stream_id = "s1",
        value_unit = "mAU"
      )
    ),
    class = "measure_acquisition"
  )
  res_sat <- measure_dad_deconvolve(
    acq,
    array_id = "dad-sat",
    n_components = 1L,
    method = "parametric",
    shape = "bemg"
  )
  expect_gt(res_sat$purity$saturated_scans, 0L)
  expect_true(any(grepl("saturated", res_sat$warnings, ignore.case = TRUE)))

  # Scale-invariant NNLS on low-amplitude (1e-6) inputs
  C_low <- cbind(c(1e-6, 0, 0), c(0, 0, 1e-6))
  expect_equal(.nnls_vec(C_low, c(1e-6, 0, 0)), c(1, 0), tolerance = 1e-10)

  # Duplicate (time, wavelength) coordinates in measure_acquisition are rejected
  dup_tbl <- new_measure_nd_tbl(
    location_1 = c(grid$time, grid$time[1]),
    location_2 = c(grid$wavelength, grid$wavelength[1]),
    value = c(as.vector(D), as.vector(D)[1]),
    dim_names = c("time", "wavelength"),
    dim_units = c("min", "nm")
  )
  acq_dup <- structure(
    list(
      arrays = tibble::tibble(
        array_id = "dad-dup",
        stream_id = "s1",
        .measures = list(dup_tbl),
        .saturated = list(logical(nrow(dup_tbl)))
      ),
      streams = tibble::tibble(stream_id = "s1", value_unit = "mAU")
    ),
    class = "measure_acquisition"
  )
  expect_error(
    measure_dad_deconvolve(acq_dup, array_id = "dad-dup", n_components = 1L),
    "duplicate"
  )
})

test_that("measure_dad_purity whitens heteroscedastic wavelength noise during rank estimation", {
  set.seed(2026)
  t_vec <- seq(0, 10, by = 0.05)
  w_vec <- seq(210, 300, length.out = 10L)
  c_prof <- exp(-0.5 * ((t_vec - 5.0) / 0.35)^2)
  s_prof <- exp(-0.5 * ((w_vec - 250) / 25)^2)
  D <- tcrossprod(c_prof, s_prof)
  # One noisy channel (SD = 0.01) alongside nine low-noise channels (SD = 1e-5)
  chan_sd <- c(0.01, rep(1e-5, length(w_vec) - 1L))
  for (j in seq_along(w_vec)) {
    D[, j] <- D[, j] + stats::rnorm(length(t_vec), 0, chan_sd[j])
  }

  pur <- measure_dad_purity(
    D,
    times = t_vec,
    wavelengths = w_vec,
    noise_time_range = c(0, 2.5)
  )
  expect_equal(pur$estimated_rank, 1L)
  expect_true(pur$is_spectrally_homogeneous)
})
