# ==============================================================================
# Tests for measure_record_curves() and measure_quantify_batch() (#203, #81, #84)
# ==============================================================================

.lc_control_columns <- function() {
  c(
    sample_id = "sample_id",
    injection_id = "injection_id",
    channel_id = "channel_id",
    channel_name = "channel_name",
    curve_id = "curve_id",
    axis_name = "axis_name",
    axis_unit = "axis_unit",
    value_name = "value_name",
    value_unit = "value_unit",
    location = "location",
    value = "value"
  )
}

.load_lc_control_batch <- function() {
  data_path <- system.file(
    "extdata",
    "lc_batch_control.csv",
    package = "measure",
    mustWork = TRUE
  )
  manifest_path <- system.file(
    "extdata",
    "lc_batch_manifest.csv",
    package = "measure",
    mustWork = TRUE
  )
  rec <- read_measure_record_delim(
    data_path,
    .lc_control_columns(),
    source_id = "lc-batch-control"
  )
  manifest <- utils::read.csv(manifest_path, stringsAsFactors = FALSE)
  list(record = rec, manifest = manifest, data_path = data_path)
}

# ==============================================================================
# measure_record_curves()
# ==============================================================================

test_that("measure_record_curves links record metadata and source row spans", {
  fixture <- .load_lc_control_batch()
  curves <- measure_record_curves(fixture$record)

  expect_s3_class(curves, "tbl_df")
  expect_equal(nrow(curves), 13L)
  expect_true(is_measure_list(curves$.measures))
  expect_equal(curves$injection_id, sprintf("INJ-%02d", 1:13))
  expect_equal(curves$n_points, rep(226L, 13L))
  expect_equal(curves$source_row_start[[1L]], 1L)
  expect_equal(curves$source_row_end[[1L]], 226L)
  expect_equal(curves$source_row_start[[2L]], 227L)
  expect_equal(curves$source_row_end[[2L]], 452L)
  expect_true(all(
    curves$source_sha256 ==
      "8a9f439a1e4c413d0e6abc138ff8bc26e36282d2210a7f0573c116c3e8769949"
  ))
  expect_equal(unique(curves$axis_unit), "min")
  expect_equal(unique(curves$value_unit), "mAU")
})

test_that("measure_record_curves filters by channel_id and validates input", {
  c1 <- new_measure_tbl(c(1, 2, 3), c(0.1, 0.5, 0.2))
  rec <- measure_record(
    samples = tibble::tibble(sample_id = "S1"),
    injections = tibble::tibble(injection_id = "INJ-1", sample_id = "S1"),
    channels = tibble::tibble(
      channel_id = c("uv254", "uv280"),
      channel_name = c("UV 254", "UV 280")
    ),
    curves = tibble::tibble(
      curve_id = c("C1", "C2"),
      injection_id = c("INJ-1", "INJ-1"),
      channel_id = c("uv254", "uv280"),
      .measures = list(c1, c1)
    )
  )

  sub <- measure_record_curves(rec, channel_id = "uv280")
  expect_equal(nrow(sub), 1L)
  expect_equal(sub$curve_id, "C2")
  expect_equal(sub$channel_name, "UV 280")
  expect_true(is.na(sub$source_row_start))

  expect_error(
    measure_record_curves(rec, channel_id = "missing"),
    "not found"
  )
  expect_error(
    measure_record_curves(rec, channel_id = ""),
    "single non-empty"
  )
})

# ==============================================================================
# measure_quantify_batch(): independent reference qualification (#203)
# ==============================================================================

test_that("measure_quantify_batch reproduces the control batch within declared tolerances", {
  fixture <- .load_lc_control_batch()
  batch <- measure_quantify_batch(
    fixture$record,
    fixture$manifest,
    window = c(4.8, 5.6),
    analyte = "caffeine_control",
    conc_unit = "mg/L",
    calibration_revision = "cal-control-v1",
    min_prominence = 1.0
  )

  expect_s3_class(batch, "measure_batch_results")
  expect_s3_class(batch, "measure_results")
  expect_true(is_measure_batch_results(batch))

  res <- summary(batch)
  expect_identical(tidy(batch), res)
  expect_equal(nrow(res), 13L)

  # Declared pre-comparison tolerances
  tol_area <- 1e-9
  tol_conc <- 1e-9

  # Independent reference values from tools/chromatography/batch-reference.py
  expected_sha <- "8a9f439a1e4c413d0e6abc138ff8bc26e36282d2210a7f0573c116c3e8769949"
  expected_intercept <- 0.5686644570673636
  expected_slope <- 1.4511419544975344
  expected_areas <- c(
    NA_real_,
    7.878024541962506,
    15.02661562262964,
    36.957818290514645,
    72.95416221480001,
    145.74367296996152,
    22.783817403473186,
    106.73893307053662,
    51.34883331610246,
    58.59871587518052,
    196.3491065066145,
    NA_real_,
    NA_real_
  )
  expected_est <- c(
    NA_real_,
    5.036971098686239,
    9.963154273606829,
    25.076219263502185,
    49.88174832475057,
    100.04190703945416,
    15.30873866443889,
    73.16325483142087,
    34.99324700912393,
    39.989231403764606,
    134.91474176097208,
    NA_real_,
    NA_real_
  )
  expected_rep <- c(
    NA_real_,
    5.036971098686239,
    9.963154273606829,
    25.076219263502185,
    49.88174832475057,
    100.04190703945416,
    15.30873866443889,
    73.16325483142087,
    34.99324700912393,
    79.97846280752921,
    NA_real_,
    NA_real_,
    NA_real_
  )
  expected_outcomes <- c(
    "blank_ok",
    "calibrated",
    "calibrated",
    "calibrated",
    "calibrated",
    "calibrated",
    "qc_pass",
    "qc_fail",
    "ok",
    "ok",
    "above_uloq",
    "missing_peak",
    "interfered_peak"
  )
  expected_qc_status <- c(
    "pass",
    "pass",
    "pass",
    "pass",
    "pass",
    "pass",
    "pass",
    "fail",
    "reported",
    "reported",
    "out_of_range",
    "not_quantified",
    "not_quantified"
  )
  expected_peak_counts <- c(0L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 1L, 0L, 2L)

  expect_identical(batch$method$source_sha256, expected_sha)
  expect_true(all(res$source_sha256 == expected_sha))
  expect_true(all(res$calibration_revision == "cal-control-v1"))
  expect_true(all(res$conc_unit == "mg/L"))

  coefs <- stats::coef(batch$calibration$model)
  expect_lt(abs(unname(coefs[[1L]]) - expected_intercept), tol_area)
  expect_lt(abs(unname(coefs[[2L]]) - expected_slope), tol_area)

  expect_equal(res$peak_count, expected_peak_counts)
  expect_equal(res$outcome, expected_outcomes)
  expect_equal(res$qc_status, expected_qc_status)
  expect_equal(res$area, expected_areas, tolerance = tol_area)
  expect_equal(res$estimated_conc, expected_est, tolerance = tol_conc)
  expect_equal(res$reported_conc, expected_rep, tolerance = tol_conc)

  # Provenance maps peak intervals back to parsed CSV rows
  expect_equal(res$peak_source_row_start[[2L]], 282L)
  expect_equal(res$peak_source_row_end[[2L]], 362L)
  expect_true(is.na(res$peak_source_row_start[[1L]]))
  expect_true(is.na(res$peak_source_row_start[[12L]]))
  expect_true(is.na(res$peak_source_row_start[[13L]]))

  # QC verification object captures both passing and failing QCs
  expect_s3_class(batch$verification, "measure_calibration_verify")
  expect_equal(attr(batch$verification, "n_total"), 2L)
  expect_equal(attr(batch$verification, "n_pass"), 1L)
  expect_equal(attr(batch$verification, "n_fail"), 1L)
  expect_false(attr(batch$verification, "overall_pass"))
})

test_that("measure_quantify_batch S3 methods and report sections work", {
  fixture <- .load_lc_control_batch()
  batch <- measure_quantify_batch(
    fixture$record,
    fixture$manifest,
    window = c(4.8, 5.6),
    analyte = "caffeine_control",
    conc_unit = "mg/L",
    calibration_revision = "cal-control-v1",
    min_prominence = 1.0
  )

  expect_output(print(batch), "measure_batch_results")
  expect_output(print(batch), "caffeine_control")
  expect_output(print(batch), "cal-control-v1")

  skip_if_not_installed("ggplot2")
  p_chrom <- ggplot2::autoplot(batch, type = "chromatograms")
  p_cal <- ggplot2::autoplot(batch, type = "calibration")
  expect_s3_class(p_chrom, "ggplot")
  expect_s3_class(p_cal, "ggplot")

  sections <- measure_report_sections(batch)
  expect_identical(
    names(sections),
    c(
      "Method & Provenance",
      "Batch Quantitation",
      "Calibration Curve",
      "Chromatograms"
    )
  )
  expect_s3_class(sections[["Method & Provenance"]], "tbl_df")
  expect_s3_class(sections[["Batch Quantitation"]], "tbl_df")
  expect_s3_class(sections[["Calibration Curve"]], "ggplot")
  expect_s3_class(sections[["Chromatograms"]], "ggplot")
})

test_that("measure_quantify_batch flags below_lloq unknowns and blank interference", {
  times <- seq(3, 7, by = 0.05)
  make_trace <- function(peak_area) {
    val <- 0.2 +
      if (peak_area > 0) {
        (peak_area / (0.12 * sqrt(2 * pi))) *
          exp(-0.5 * ((times - 5.0) / 0.12)^2)
      } else {
        0
      }
    new_measure_tbl(times, val)
  }

  ids <- c("BLK-BAD", "STD-1", "STD-2", "STD-3", "UNK-LOW")
  areas <- c(4.5, 10.1, 24.8, 50.2, 4.0)
  rec <- measure_record(
    samples = tibble::tibble(sample_id = ids),
    injections = tibble::tibble(injection_id = ids, sample_id = ids),
    channels = tibble::tibble(channel_id = "uv", channel_name = "UV"),
    curves = tibble::tibble(
      curve_id = paste0("C-", ids),
      injection_id = ids,
      channel_id = rep("uv", length(ids)),
      .measures = lapply(areas, make_trace)
    )
  )
  manifest <- tibble::tibble(
    injection_id = ids,
    injection_type = c("blank", "standard", "standard", "standard", "unknown"),
    nominal_conc = c(NA_real_, 10, 25, 50, NA_real_),
    dilution_factor = c(1, 1, 1, 1, 1)
  )

  batch <- measure_quantify_batch(
    rec,
    manifest,
    window = c(4.5, 5.5),
    min_prominence = 1.0,
    blank_max_pct_lloq = 20
  )
  res <- summary(batch)

  expect_equal(res$outcome[[1L]], "blank_interference")
  expect_equal(res$qc_status[[1L]], "fail")
  expect_equal(res$outcome[[5L]], "below_lloq")
  expect_equal(res$qc_status[[5L]], "out_of_range")
  expect_true(is.na(res$reported_conc[[5L]]))
  expect_true(is.finite(res$estimated_conc[[5L]]))
  expect_lt(res$estimated_conc[[5L]], 10)
})

test_that("measure_quantify_batch validates arguments and manifest strictly", {
  fixture <- .load_lc_control_batch()

  expect_error(
    measure_quantify_batch(
      fixture$record,
      fixture$manifest,
      window = c(5.6, 4.8)
    ),
    "window"
  )

  bad_type <- fixture$manifest
  bad_type$injection_type[[1L]] <- "mystery"
  expect_error(
    measure_quantify_batch(fixture$record, bad_type, window = c(4.8, 5.6)),
    "Unsupported"
  )

  bad_dil <- fixture$manifest
  bad_dil$dilution_factor[[1L]] <- 0
  expect_error(
    measure_quantify_batch(fixture$record, bad_dil, window = c(4.8, 5.6)),
    "dilution_factor"
  )

  bad_inj <- fixture$manifest
  bad_inj$injection_id[[1L]] <- "DOES-NOT-EXIST"
  expect_error(
    measure_quantify_batch(fixture$record, bad_inj, window = c(4.8, 5.6)),
    "not found"
  )

  dup_inj <- rbind(fixture$manifest, fixture$manifest[1L, ])
  expect_error(
    measure_quantify_batch(fixture$record, dup_inj, window = c(4.8, 5.6)),
    "duplicate"
  )

  too_few_std <- fixture$manifest[
    !(fixture$manifest$injection_id %in% c("INJ-02", "INJ-03", "INJ-04")),
    ,
    drop = FALSE
  ]
  expect_error(
    measure_quantify_batch(
      fixture$record,
      too_few_std,
      window = c(4.8, 5.6),
      min_prominence = 1.0
    ),
    "At least 3 standard"
  )
})

test_that("measure_quantify_batch fits diluted standards using in-vial concentrations", {
  times <- seq(3, 7, by = 0.05)
  make_trace <- function(peak_area) {
    val <- 0.2 +
      (peak_area / (0.12 * sqrt(2 * pi))) *
        exp(-0.5 * ((times - 5.0) / 0.12)^2)
    new_measure_tbl(times, val)
  }

  ids <- c("STD-1", "STD-2", "STD-3", "QC-1", "UNK-1")
  # Standards prepared at 2x dilution from 20, 50, 100 mg/L stocks -> 10, 25, 50 in-vial
  # QC prepared at 2x dilution from 40 mg/L stock -> 20 in-vial
  # Unknown injected neat (1x) at 30 mg/L -> 30 in-vial
  in_vial <- c(10, 25, 50, 20, 30)
  # Small noise avoids stats::summary.lm()'s "essentially perfect fit" warning
  peak_areas <- c(20.15, 49.80, 100.10, 40.00, 60.00)
  rec <- measure_record(
    samples = tibble::tibble(sample_id = ids),
    injections = tibble::tibble(injection_id = ids, sample_id = ids),
    channels = tibble::tibble(channel_id = "uv", channel_name = "UV"),
    curves = tibble::tibble(
      curve_id = paste0("C-", ids),
      injection_id = ids,
      channel_id = rep("uv", length(ids)),
      .measures = lapply(peak_areas, make_trace)
    )
  )
  manifest <- tibble::tibble(
    injection_id = ids,
    injection_type = c("standard", "standard", "standard", "qc", "unknown"),
    nominal_conc = c(20, 50, 100, 40, NA_real_),
    dilution_factor = c(2, 2, 2, 2, 1)
  )

  batch <- measure_quantify_batch(
    rec,
    manifest,
    window = c(4.5, 5.5),
    min_prominence = 1.0
  )
  res <- summary(batch)

  expect_equal(batch$method$lloq, 10)
  expect_equal(batch$method$uloq, 50)
  expect_equal(
    unname(stats::coef(batch$calibration$model)[[2L]]),
    2.0,
    tolerance = 0.02
  )
  expect_equal(res$estimated_conc, in_vial, tolerance = 0.02)
  expect_equal(
    res$reported_conc,
    c(20, 50, 100, 40, 30),
    tolerance = 0.02
  )
  expect_equal(
    res$outcome,
    c("calibrated", "calibrated", "calibrated", "qc_pass", "ok")
  )
  expect_equal(
    res$qc_status,
    c("pass", "pass", "pass", "pass", "reported")
  )
  expect_true(attr(batch$verification, "overall_pass"))
})

test_that("measure_quantify_batch preserves peak source row spans for descending locations", {
  fixture <- .load_lc_control_batch()
  asc_batch <- measure_quantify_batch(
    fixture$record,
    fixture$manifest,
    window = c(4.8, 5.6),
    min_prominence = 1.0
  )

  raw_df <- utils::read.csv(fixture$data_path, stringsAsFactors = FALSE)
  split_df <- split(
    raw_df,
    factor(raw_df$injection_id, levels = unique(raw_df$injection_id))
  )
  desc_df <- do.call(
    rbind,
    lapply(split_df, function(d) d[rev(seq_len(nrow(d))), , drop = FALSE])
  )
  rownames(desc_df) <- NULL

  tmp_csv <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(desc_df, tmp_csv, row.names = FALSE)
  desc_rec <- read_measure_record_delim(
    tmp_csv,
    .lc_control_columns(),
    source_id = "lc-batch-desc"
  )

  desc_batch <- measure_quantify_batch(
    desc_rec,
    fixture$manifest,
    window = c(4.8, 5.6),
    min_prominence = 1.0
  )

  asc_res <- summary(asc_batch)
  desc_res <- summary(desc_batch)
  unique_idx <- which(desc_res$peak_status == "unique")

  expect_false(anyNA(desc_res$peak_source_row_start[unique_idx]))
  expect_false(anyNA(desc_res$peak_source_row_end[unique_idx]))
  expect_true(all(
    desc_res$peak_source_row_start[unique_idx] >=
      desc_res$source_row_start[unique_idx]
  ))
  expect_true(all(
    desc_res$peak_source_row_end[unique_idx] <=
      desc_res$source_row_end[unique_idx]
  ))
  expect_equal(
    desc_res$area[unique_idx],
    asc_res$area[unique_idx],
    tolerance = 1e-9
  )
  expect_equal(
    desc_res$reported_conc,
    asc_res$reported_conc,
    tolerance = 1e-9
  )
})

test_that("measure_quantify_batch marks non-finite quadratic standard predictions as fail", {
  times <- seq(3, 7, by = 0.05)
  make_trace <- function(peak_area) {
    val <- 0.2 +
      (peak_area / (0.12 * sqrt(2 * pi))) *
        exp(-0.5 * ((times - 5.0) / 0.12)^2)
    new_measure_tbl(times, val)
  }

  ids <- c("STD-1", "STD-2", "STD-3", "STD-4", "STD-5", "UNK-1")
  # Areas c(9.9, 11, 14, 19, 26) for conc 1:5 place STD-1 below the fitted
  # parabola's vertex, yielding NA from .inverse_predict_quadratic().
  areas <- c(9.9, 11, 14, 19, 26, 16)
  rec <- measure_record(
    samples = tibble::tibble(sample_id = ids),
    injections = tibble::tibble(injection_id = ids, sample_id = ids),
    channels = tibble::tibble(channel_id = "uv", channel_name = "UV"),
    curves = tibble::tibble(
      curve_id = paste0("C-", ids),
      injection_id = ids,
      channel_id = rep("uv", length(ids)),
      .measures = lapply(areas, make_trace)
    )
  )
  manifest <- tibble::tibble(
    injection_id = ids,
    injection_type = c(rep("standard", 5L), "unknown"),
    nominal_conc = c(1, 2, 3, 4, 5, NA_real_),
    dilution_factor = rep(1, 6L)
  )

  batch <- measure_quantify_batch(
    rec,
    manifest,
    window = c(4.5, 5.5),
    min_prominence = 1.0,
    model = "quadratic"
  )
  res <- summary(batch)

  expect_true(is.na(res$estimated_conc[[1L]]))
  expect_true(is.na(res$deviation_pct[[1L]]))
  expect_equal(res$outcome[[1L]], "calibrated")
  expect_equal(res$qc_status[[1L]], "fail")
  expect_equal(res$outcome[[6L]], "ok")
  expect_equal(res$qc_status[[6L]], "reported")
  expect_true(is.finite(res$reported_conc[[6L]]))
})

test_that("measure_quantify_batch rejects incompatible axis or signal units across batch curves", {
  fixture <- .load_lc_control_batch()

  bad_sig <- fixture$record
  bad_sig$curves$value_unit[[9L]] <- "AU"
  expect_error(
    measure_quantify_batch(
      bad_sig,
      fixture$manifest,
      window = c(4.8, 5.6),
      min_prominence = 1.0
    ),
    "incompatible signal units"
  )

  bad_axis <- fixture$record
  bad_axis$curves$axis_unit[[9L]] <- "s"
  expect_error(
    measure_quantify_batch(
      bad_axis,
      fixture$manifest,
      window = c(4.8, 5.6),
      min_prominence = 1.0
    ),
    "incompatible axis units"
  )

  partial_sig <- fixture$record
  partial_sig$curves$value_unit[[9L]] <- NA_character_
  expect_error(
    measure_quantify_batch(
      partial_sig,
      fixture$manifest,
      window = c(4.8, 5.6),
      min_prominence = 1.0
    ),
    "incompatible signal units"
  )
})

# ==============================================================================
# Internal-standard quantitation & candidate diagnostics (#84)
# ==============================================================================

.make_istd_trace <- function(
  times,
  analyte_area = 0,
  istd_area = 0,
  analyte_rt = 5.0,
  istd_rt = 7.5,
  extra_peaks = list(),
  baseline = 0.2,
  sigma = 0.12
) {
  val <- rep(baseline, length(times))
  add_gauss <- function(area_i, rt_i, sd_i = sigma) {
    if (is.finite(area_i) && area_i != 0) {
      (area_i / (sd_i * sqrt(2 * pi))) * exp(-0.5 * ((times - rt_i) / sd_i)^2)
    } else {
      0
    }
  }
  val <- val + add_gauss(analyte_area, analyte_rt)
  val <- val + add_gauss(istd_area, istd_rt)
  for (pk in extra_peaks) {
    val <- val + add_gauss(pk$area, pk$rt, pk$sd %||% sigma)
  }
  new_measure_tbl(times, val)
}

test_that("measure_quantify_batch supports ISTD area-ratio quantitation and explicit ISTD outcomes", {
  times <- seq(3, 9.5, by = 0.04)

  # Response factor = 2.0 (analyte_area / istd_area = 0.05 * in_vial_conc)
  # Drift factors vary from 0.70x to 1.35x across injections; ISTD cancels drift
  rf <- 0.05

  specs <- list(
    list(
      id = "BLK-SPIKED",
      type = "blank",
      nom = NA_real_,
      dil = 1,
      a = 0,
      i = 40.0
    ),
    list(
      id = "BLK-SOLV",
      type = "blank",
      nom = NA_real_,
      dil = 1,
      a = 0,
      i = 0
    ),
    list(
      id = "BLK-INTF",
      type = "blank",
      nom = NA_real_,
      dil = 1,
      a = 6.0,
      i = 40.0
    ),
    list(
      id = "STD-1",
      type = "standard",
      nom = 10,
      dil = 1,
      a = rf * 10 * 32.0 + 0.15,
      i = 32.0
    ),
    list(
      id = "STD-2",
      type = "standard",
      nom = 25,
      dil = 1,
      a = rf * 25 * 52.0 - 0.10,
      i = 52.0
    ),
    list(
      id = "STD-3",
      type = "standard",
      nom = 50,
      dil = 1,
      a = rf * 50 * 28.0 + 0.20,
      i = 28.0
    ),
    list(
      id = "STD-4",
      type = "standard",
      nom = 100,
      dil = 1,
      a = rf * 100 * 48.0 - 0.15,
      i = 48.0
    ),
    list(
      id = "QC-PASS",
      type = "qc",
      nom = 40,
      dil = 1,
      a = rf * 40 * 54.0,
      i = 54.0
    ),
    list(
      id = "QC-FAIL",
      type = "qc",
      nom = 40,
      dil = 1,
      a = rf * 52 * 40.0,
      i = 40.0
    ),
    list(
      id = "QC-NO-IS",
      type = "qc",
      nom = 40,
      dil = 1,
      a = rf * 40 * 40.0,
      i = 0
    ),
    list(
      id = "UNK-OK-DIL",
      type = "unknown",
      nom = NA_real_,
      dil = 2,
      a = rf * 30 * 30.0,
      i = 30.0
    ),
    list(
      id = "UNK-LOW",
      type = "unknown",
      nom = NA_real_,
      dil = 1,
      a = rf * 4 * 40.0,
      i = 40.0
    ),
    list(
      id = "UNK-HIGH",
      type = "unknown",
      nom = NA_real_,
      dil = 1,
      a = rf * 130 * 40.0,
      i = 40.0
    ),
    list(
      id = "UNK-NO-A",
      type = "unknown",
      nom = NA_real_,
      dil = 1,
      a = 0,
      i = 40.0
    ),
    list(
      id = "UNK-INTF-A",
      type = "unknown",
      nom = NA_real_,
      dil = 1,
      a = rf * 30 * 40.0,
      i = 40.0,
      extra = list(list(area = 25.0, rt = 5.35, sd = 0.08))
    ),
    list(
      id = "UNK-NO-IS",
      type = "unknown",
      nom = NA_real_,
      dil = 1,
      a = rf * 30 * 40.0,
      i = 0
    ),
    list(
      id = "UNK-INTF-IS",
      type = "unknown",
      nom = NA_real_,
      dil = 1,
      a = rf * 30 * 40.0,
      i = 40.0,
      extra = list(list(area = 30.0, rt = 7.85, sd = 0.08))
    )
  )

  ids <- vapply(specs, `[[`, character(1), "id")
  curves <- lapply(specs, function(s) {
    .make_istd_trace(
      times,
      analyte_area = s$a,
      istd_area = s$i,
      extra_peaks = s$extra %||% list()
    )
  })
  row_offsets <- seq(0L, by = length(times), length.out = length(ids))
  src_rows <- lapply(row_offsets, function(off) off + seq_along(times))

  rec <- measure_record(
    samples = tibble::tibble(sample_id = ids),
    injections = tibble::tibble(injection_id = ids, sample_id = ids),
    channels = tibble::tibble(channel_id = "uv254", channel_name = "UV 254 nm"),
    sources = tibble::tibble(
      source_id = "istd-sim",
      source_name = "istd_sim.csv",
      source_sha256 = strrep("a", 64L)
    ),
    curves = tibble::tibble(
      curve_id = paste0("C-", ids),
      injection_id = ids,
      channel_id = rep("uv254", length(ids)),
      source_id = rep("istd-sim", length(ids)),
      axis_name = rep("retention_time", length(ids)),
      axis_unit = rep("min", length(ids)),
      value_name = rep("absorbance", length(ids)),
      value_unit = rep("mAU", length(ids)),
      .measures = curves,
      .source_rows = src_rows
    )
  )

  manifest <- tibble::tibble(
    injection_id = ids,
    injection_type = vapply(specs, `[[`, character(1), "type"),
    nominal_conc = vapply(specs, `[[`, double(1), "nom"),
    dilution_factor = vapply(specs, `[[`, double(1), "dil")
  )

  batch <- measure_quantify_batch(
    rec,
    manifest,
    window = c(4.6, 5.6),
    istd_window = c(7.1, 8.1),
    analyte = "caffeine",
    istd_name = "caffeine_d9",
    conc_unit = "mg/L",
    calibration_revision = "cal-istd-v1",
    min_prominence = 1.0
  )

  res <- summary(batch)
  expect_true(all(res$result_type == "istd_calibrated_concentration"))
  expect_identical(batch$method$result_type, "istd_calibrated_concentration")
  expect_identical(batch$method$response_mode, "area_ratio")
  expect_identical(batch$method$istd_name, "caffeine_d9")
  expect_true(all(res$istd_name == "caffeine_d9"))

  expected_outcomes <- c(
    "blank_ok",
    "blank_ok",
    "blank_interference",
    "calibrated",
    "calibrated",
    "calibrated",
    "calibrated",
    "qc_pass",
    "qc_fail",
    "missing_istd",
    "ok",
    "below_lloq",
    "above_uloq",
    "missing_peak",
    "interfered_peak",
    "missing_istd",
    "interfered_istd"
  )
  expected_qc <- c(
    "pass",
    "pass",
    "fail",
    "pass",
    "pass",
    "pass",
    "pass",
    "pass",
    "fail",
    "fail",
    "reported",
    "out_of_range",
    "out_of_range",
    "not_quantified",
    "not_quantified",
    "not_quantified",
    "not_quantified"
  )
  expect_equal(res$outcome, expected_outcomes)
  expect_equal(res$qc_status, expected_qc)

  # Exact algebraic verification against direct lm(response_ratio ~ nominal_conc)
  std_idx <- which(res$injection_type == "standard")
  direct_ratio <- res$area[std_idx] / res$istd_area[std_idx]
  expect_equal(res$response_ratio[std_idx], direct_ratio, tolerance = 1e-12)
  direct_lm <- stats::lm(direct_ratio ~ res$nominal_conc[std_idx])
  expect_equal(
    unname(stats::coef(batch$calibration$model)),
    unname(stats::coef(direct_lm)),
    tolerance = 1e-12
  )

  # Drift-cancelled QC-PASS and 2x-diluted UNK-OK-DIL recover true values
  expect_equal(
    res$estimated_conc[res$injection_id == "QC-PASS"],
    40,
    tolerance = 0.2
  )
  expect_equal(
    res$estimated_conc[res$injection_id == "UNK-OK-DIL"],
    30,
    tolerance = 0.2
  )
  expect_equal(
    res$reported_conc[res$injection_id == "UNK-OK-DIL"],
    60,
    tolerance = 0.4
  )
  expect_true(is.na(res$reported_conc[res$injection_id == "UNK-LOW"]))
  expect_true(is.na(res$reported_conc[res$injection_id == "UNK-HIGH"]))
  expect_true(is.na(res$estimated_conc[res$injection_id == "UNK-NO-IS"]))
  expect_true(is.na(res$estimated_conc[res$injection_id == "UNK-INTF-IS"]))

  # Candidate diagnostics capture both analyte and ISTD ambiguous candidates
  cands <- batch$candidates
  expect_s3_class(cands, "tbl_df")
  intf_a <- cands[
    cands$injection_id == "UNK-INTF-A" & cands$window_role == "analyte",
    ,
    drop = FALSE
  ]
  expect_equal(nrow(intf_a), 2L)
  expect_true(!any(intf_a$selected))
  expect_true(all(intf_a$selection_reason == "ambiguous_multiple_in_window"))

  intf_is <- cands[
    cands$injection_id == "UNK-INTF-IS" & cands$window_role == "istd",
    ,
    drop = FALSE
  ]
  expect_equal(nrow(intf_is), 2L)
  expect_true(!any(intf_is$selected))
  expect_true(all(intf_is$selection_reason == "ambiguous_multiple_in_window"))

  # S3 print, autoplot, and report sections work in ISTD mode
  expect_output(print(batch), "istd_calibrated_concentration")
  expect_output(print(batch), "caffeine_d9")

  skip_if_not_installed("ggplot2")
  p_chrom <- ggplot2::autoplot(batch, type = "chromatograms")
  p_cal <- ggplot2::autoplot(batch, type = "calibration")
  expect_s3_class(p_chrom, "ggplot")
  expect_s3_class(p_cal, "ggplot")

  sections <- measure_report_sections(batch)
  expect_identical(
    names(sections),
    c(
      "Method & Provenance",
      "Batch Quantitation",
      "Calibration Curve",
      "Chromatograms"
    )
  )
  expect_true("Internal standard" %in% sections[["Method & Provenance"]]$Field)
  expect_true(all(
    c("istd_peak_count", "istd_area", "response_ratio") %in%
      names(sections[["Batch Quantitation"]])
  ))

  # Record-linked lineage in ISTD mode captures both analyte and ISTD assignments
  istd_lin <- measure_batch_lineage(batch, record = rec)
  expect_true(istd_lin$method$record_verified)
  expect_identical(istd_lin$method$istd_name, "caffeine_d9")
  expect_equal(nrow(istd_lin$assignments), 2L * nrow(manifest))
  expect_setequal(
    unique(istd_lin$assignments$window_role),
    c("analyte", "istd")
  )
  expect_output(print(istd_lin), "Internal standard: caffeine_d9")
})

test_that("measure_quantify_batch supports concentration-normalized ISTD ratio (manifest and scalar)", {
  times <- seq(3, 9.5, by = 0.04)

  # Response ratio = 1.5 * (in_vial_conc / istd_conc)
  # Varying ISTD spike concentrations across injections test conc_ratio scaling
  rrf <- 1.5
  ids <- c("BLK-1", "STD-1", "STD-2", "STD-3", "STD-4", "QC-1", "UNK-1")
  types <- c(
    "blank",
    "standard",
    "standard",
    "standard",
    "standard",
    "qc",
    "unknown"
  )
  nom <- c(NA_real_, 10, 40, 100, 200, 60, NA_real_)
  dil <- c(1, 1, 2, 2, 2, 2, 2)
  istd_c <- c(10, 10, 20, 10, 25, 15, 20)
  true_in_vial <- c(0, 10, 20, 50, 100, 30, 40)
  drift <- c(1.0, 0.85, 1.25, 0.90, 1.15, 1.30, 0.75)

  istd_areas <- 2.0 * istd_c * drift
  # Tiny deterministic perturbations on standards avoid lm() perfect-fit warning
  eps <- c(0, 0.04, -0.05, 0.06, -0.04, 0, 0)
  analyte_areas <- ifelse(
    true_in_vial > 0,
    rrf * (true_in_vial / istd_c) * istd_areas + eps,
    0
  )

  curves <- lapply(seq_along(ids), function(k) {
    .make_istd_trace(
      times,
      analyte_area = analyte_areas[[k]],
      istd_area = istd_areas[[k]]
    )
  })
  rec <- measure_record(
    samples = tibble::tibble(sample_id = ids),
    injections = tibble::tibble(injection_id = ids, sample_id = ids),
    channels = tibble::tibble(channel_id = "ms1", channel_name = "MS1"),
    curves = tibble::tibble(
      curve_id = paste0("C-", ids),
      injection_id = ids,
      channel_id = rep("ms1", length(ids)),
      .measures = curves
    )
  )
  manifest <- tibble::tibble(
    injection_id = ids,
    injection_type = types,
    nominal_conc = nom,
    dilution_factor = dil,
    istd_conc = istd_c
  )

  batch <- measure_quantify_batch(
    rec,
    manifest,
    window = c(4.6, 5.6),
    istd_window = c(7.1, 8.1),
    analyte = "ibuprofen",
    istd_name = "ibuprofen_d3",
    conc_unit = "ug/L",
    min_prominence = 1.0
  )
  res <- summary(batch)

  expect_identical(batch$method$response_mode, "concentration_normalized_ratio")
  expect_identical(batch$method$istd_conc_source, "manifest")
  expect_equal(batch$method$lloq, 10)
  expect_equal(batch$method$uloq, 100)
  expect_equal(
    unname(stats::coef(batch$calibration$model)[[2L]]),
    rrf,
    tolerance = 0.02
  )
  expect_equal(res$estimated_conc[2:7], true_in_vial[2:7], tolerance = 0.25)
  expect_equal(
    res$reported_conc[res$injection_id == "UNK-1"],
    80,
    tolerance = 0.5
  )
  expect_equal(res$outcome[res$injection_id == "QC-1"], "qc_pass")
  expect_true(attr(batch$verification, "overall_pass"))

  # Scalar istd_conc works identically when ISTD concentration is constant
  manifest_no_col <- manifest[setdiff(names(manifest), "istd_conc")]
  istd_areas_const <- 2.0 * 10 * drift
  analyte_areas_const <- ifelse(
    true_in_vial > 0,
    rrf * (true_in_vial / 10) * istd_areas_const + eps,
    0
  )
  rec_const <- measure_record(
    samples = tibble::tibble(sample_id = ids),
    injections = tibble::tibble(injection_id = ids, sample_id = ids),
    channels = tibble::tibble(channel_id = "ms1", channel_name = "MS1"),
    curves = tibble::tibble(
      curve_id = paste0("C-", ids),
      injection_id = ids,
      channel_id = rep("ms1", length(ids)),
      .measures = lapply(seq_along(ids), function(k) {
        .make_istd_trace(
          times,
          analyte_area = analyte_areas_const[[k]],
          istd_area = istd_areas_const[[k]]
        )
      })
    )
  )

  batch_scalar <- measure_quantify_batch(
    rec_const,
    manifest_no_col,
    window = c(4.6, 5.6),
    istd_window = c(7.1, 8.1),
    istd_conc = 10,
    conc_unit = "ug/L",
    min_prominence = 1.0
  )
  expect_identical(batch_scalar$method$istd_conc_source, "scalar")
  expect_equal(batch_scalar$method$istd_conc, 10)
  expect_equal(
    summary(batch_scalar)$reported_conc[
      summary(batch_scalar)$injection_id == "UNK-1"
    ],
    80,
    tolerance = 0.5
  )

  skip_if_not_installed("ggplot2")
  expect_s3_class(ggplot2::autoplot(batch, type = "calibration"), "ggplot")
})

test_that("measure_quantify_batch flags invalid_istd_area on non-positive ISTD denominator", {
  times <- seq(3, 9.5, by = 0.04)
  ids <- c("STD-1", "STD-2", "STD-3", "UNK-NEG-IS")

  # Make UNK-NEG-IS have an ISTD peak sitting below 0 with baseline = "none"
  # so its integrated area is negative, exercising non-positive denominator guard
  std_areas <- c(8.05, 19.92, 40.08)
  std_curves <- lapply(std_areas, function(a) {
    .make_istd_trace(
      times,
      analyte_area = a,
      istd_area = 40,
      baseline = 0
    )
  })
  bad_istd <- .make_istd_trace(
    times,
    analyte_area = 20,
    istd_area = 2.0,
    baseline = 0
  )
  # Shift signal inside ISTD region below zero while keeping peak prominence > 1
  in_istd_reg <- times >= 7.0 & times <= 8.0
  bad_istd$value[in_istd_reg] <- bad_istd$value[in_istd_reg] - 50

  rec <- measure_record(
    samples = tibble::tibble(sample_id = ids),
    injections = tibble::tibble(injection_id = ids, sample_id = ids),
    channels = tibble::tibble(channel_id = "uv", channel_name = "UV"),
    curves = tibble::tibble(
      curve_id = paste0("C-", ids),
      injection_id = ids,
      channel_id = rep("uv", length(ids)),
      .measures = c(std_curves, list(bad_istd))
    )
  )
  manifest <- tibble::tibble(
    injection_id = ids,
    injection_type = c("standard", "standard", "standard", "unknown"),
    nominal_conc = c(10, 25, 50, NA_real_)
  )

  batch <- measure_quantify_batch(
    rec,
    manifest,
    window = c(4.6, 5.6),
    istd_window = c(7.1, 8.1),
    baseline = "none",
    min_prominence = 1.0
  )
  res <- summary(batch)

  expect_equal(res$outcome[[4L]], "invalid_istd_area")
  expect_equal(res$qc_status[[4L]], "not_quantified")
  expect_true(is.na(res$response_ratio[[4L]]))
  expect_true(is.na(res$estimated_conc[[4L]]))
  expect_true(is.na(res$reported_conc[[4L]]))
})

test_that("measure_quantify_batch validates ISTD arguments and manifest columns strictly", {
  fixture <- .load_lc_control_batch()

  expect_error(
    measure_quantify_batch(
      fixture$record,
      fixture$manifest,
      window = c(4.8, 5.6),
      istd_window = c(5.2, 6.0)
    ),
    "overlap"
  )
  expect_error(
    measure_quantify_batch(
      fixture$record,
      fixture$manifest,
      window = c(4.8, 5.6),
      istd_window = c(6.5, 6.0)
    ),
    "istd_window"
  )
  expect_error(
    measure_quantify_batch(
      fixture$record,
      fixture$manifest,
      window = c(4.8, 5.6),
      istd_name = "d9"
    ),
    "requires.*istd_window"
  )
  expect_error(
    measure_quantify_batch(
      fixture$record,
      fixture$manifest,
      window = c(4.8, 5.6),
      istd_conc = 10
    ),
    "requires.*istd_window"
  )

  with_col <- fixture$manifest
  with_col$istd_conc <- 10
  expect_error(
    measure_quantify_batch(
      fixture$record,
      with_col,
      window = c(4.8, 5.6)
    ),
    "requires.*istd_window"
  )
  expect_error(
    measure_quantify_batch(
      fixture$record,
      with_col,
      window = c(4.8, 5.6),
      istd_window = c(6.0, 6.8),
      istd_conc = 10
    ),
    "not both"
  )

  bad_col <- with_col
  bad_col$istd_conc[bad_col$injection_type == "standard"][[1L]] <- 0
  expect_error(
    measure_quantify_batch(
      fixture$record,
      bad_col,
      window = c(4.8, 5.6),
      istd_window = c(6.0, 6.8)
    ),
    "finite positive"
  )

  bad_blank_col <- with_col
  bad_blank_col$istd_conc[bad_blank_col$injection_type == "blank"][[1L]] <- -1
  expect_error(
    measure_quantify_batch(
      fixture$record,
      bad_blank_col,
      window = c(4.8, 5.6),
      istd_window = c(6.0, 6.8)
    ),
    "Blank injections"
  )
})

# ==============================================================================
# Record-linked batch lineage (#81)
# ==============================================================================

test_that("measure_batch_lineage links batch outcomes to record provenance and source rows", {
  fixture <- .load_lc_control_batch()
  batch <- measure_quantify_batch(
    fixture$record,
    fixture$manifest,
    window = c(4.8, 5.6),
    analyte = "caffeine_control",
    conc_unit = "mg/L",
    calibration_revision = "cal-control-v1",
    min_prominence = 1.0
  )

  expect_true(all(
    summary(batch)$result_type == "external_calibrated_concentration"
  ))

  # Candidate table captures INJ-13's two interfering peaks
  cands_13 <- batch$candidates[
    batch$candidates$injection_id == "INJ-13",
    ,
    drop = FALSE
  ]
  expect_equal(nrow(cands_13), 2L)
  expect_true(!any(cands_13$selected))
  expect_true(all(cands_13$selection_reason == "ambiguous_multiple_in_window"))

  # Unverified lineage (record = NULL)
  lin_unverified <- measure_batch_lineage(batch)
  expect_s3_class(lin_unverified, "measure_batch_lineage")
  expect_true(is_measure_batch_lineage(lin_unverified))
  expect_false(is_measure_batch_lineage(list()))
  expect_false(lin_unverified$method$record_verified)
  expect_output(print(lin_unverified), "Record verified: no")

  # Verified lineage against source measure_record
  lin <- measure_batch_lineage(batch, record = fixture$record)
  expect_true(lin$method$record_verified)
  expect_identical(lin$method$result_type, "external_calibrated_concentration")
  expect_identical(lin$method$calibration_revision, "cal-control-v1")
  expect_equal(lin$method$n_injections, 13L)
  expect_equal(lin$method$n_sources, 1L)
  expect_output(print(lin), "Record verified: yes")

  # Sources table
  expect_equal(nrow(lin$sources), 1L)
  expect_identical(lin$sources$source_id, "lc-batch-control")
  expect_identical(
    lin$sources$source_sha256,
    "8a9f439a1e4c413d0e6abc138ff8bc26e36282d2210a7f0573c116c3e8769949"
  )
  expect_equal(lin$sources$n_curves, 13L)
  expect_equal(lin$sources$source_row_start, 1L)
  expect_equal(lin$sources$source_row_end, 2938L)

  # Assignments carry exact .source_rows integer vectors for unique peaks
  assign <- tidy(lin, type = "assignments")
  expect_equal(nrow(assign), 13L)
  expect_identical(assign$window_role, rep("analyte", 13L))
  std1_rows <- assign$.source_rows[[2L]]
  expect_type(std1_rows, "integer")
  expect_equal(min(std1_rows), 282L)
  expect_equal(max(std1_rows), 362L)
  expect_equal(length(std1_rows), assign$n_peak_points[[2L]])
  expect_equal(length(assign$.source_rows[[1L]]), 0L)
  expect_equal(length(assign$.source_rows[[13L]]), 0L)

  # tidy() supports all five lineage tables
  expect_identical(tidy(lin, type = "results"), batch$results)
  expect_identical(tidy(lin, type = "candidates"), batch$candidates)
  expect_identical(tidy(lin, type = "sources"), lin$sources)
  expect_identical(tidy(lin, type = "method"), lin$method)
})

test_that("measure_batch_lineage rejects tampered or mismatched records", {
  fixture <- .load_lc_control_batch()
  batch <- measure_quantify_batch(
    fixture$record,
    fixture$manifest,
    window = c(4.8, 5.6),
    analyte = "caffeine_control",
    min_prominence = 1.0
  )

  expect_error(measure_batch_lineage(list()), "measure_batch_results")

  # Tampered source SHA-256
  bad_sha_rec <- fixture$record
  bad_sha_rec$sources$source_sha256[[1L]] <- strrep("0", 64L)
  expect_error(
    measure_batch_lineage(batch, record = bad_sha_rec),
    "SHA-256 digest mismatch"
  )

  # Tampered sample mapping
  bad_sample_rec <- fixture$record
  bad_sample_rec$samples <- dplyr::bind_rows(
    bad_sample_rec$samples,
    tibble::tibble(sample_id = "OTHER-SAMPLE")
  )
  bad_sample_rec$injections$sample_id[[2L]] <- "OTHER-SAMPLE"
  expect_error(
    measure_batch_lineage(batch, record = bad_sample_rec),
    "Sample ID mismatch"
  )

  # Tampered curve .source_rows
  bad_rows_rec <- fixture$record
  bad_rows_rec$curves$.source_rows[[2L]] <-
    bad_rows_rec$curves$.source_rows[[2L]] + 10000L
  expect_error(
    measure_batch_lineage(batch, record = bad_rows_rec),
    "not contained"
  )

  # Missing injection in record
  sub_rec <- measure_record(
    samples = fixture$record$samples[1:3, , drop = FALSE],
    injections = fixture$record$injections[1:3, , drop = FALSE],
    channels = fixture$record$channels,
    sources = fixture$record$sources,
    curves = fixture$record$curves[1:3, , drop = FALSE]
  )
  expect_error(
    measure_batch_lineage(batch, record = sub_rec),
    "not found"
  )
})

test_that("unspiked blank threshold in ISTD mode honors explicit lloq", {
  times <- seq(3, 9.5, by = 0.04)
  ids <- c("BLK-UNSPIKED", "STD-1", "STD-2", "STD-3")
  # Proportional response: analyte_area ~ 2.0 * conc with ISTD area = 40
  # STD-1 (conc=10 -> area ~ 20); explicit lloq = 20 -> expected LLOQ area ~ 40
  # Blank peak area = 6.0 (30% of STD-1 -> FAIL at default lloq=10, 15% of lloq=20 -> PASS!)
  curves <- list(
    .make_istd_trace(times, analyte_area = 6.0, istd_area = 0),
    .make_istd_trace(times, analyte_area = 20.1, istd_area = 40),
    .make_istd_trace(times, analyte_area = 49.9, istd_area = 40),
    .make_istd_trace(times, analyte_area = 100.1, istd_area = 40)
  )
  rec <- measure_record(
    samples = tibble::tibble(sample_id = ids),
    injections = tibble::tibble(injection_id = ids, sample_id = ids),
    channels = tibble::tibble(channel_id = "uv", channel_name = "UV"),
    curves = tibble::tibble(
      curve_id = paste0("C-", ids),
      injection_id = ids,
      channel_id = rep("uv", length(ids)),
      .measures = curves
    )
  )
  manifest <- tibble::tibble(
    injection_id = ids,
    injection_type = c("blank", "standard", "standard", "standard"),
    nominal_conc = c(NA_real_, 10, 25, 50)
  )

  batch_default <- measure_quantify_batch(
    rec,
    manifest,
    window = c(4.6, 5.6),
    istd_window = c(7.1, 8.1),
    min_prominence = 1.0,
    blank_max_pct_lloq = 20
  )
  expect_equal(summary(batch_default)$outcome[[1L]], "blank_interference")

  batch_explicit_lloq <- measure_quantify_batch(
    rec,
    manifest,
    window = c(4.6, 5.6),
    istd_window = c(7.1, 8.1),
    lloq = 20,
    min_prominence = 1.0,
    blank_max_pct_lloq = 20
  )
  expect_equal(summary(batch_explicit_lloq)$outcome[[1L]], "blank_ok")
  expect_equal(summary(batch_explicit_lloq)$qc_status[[1L]], "pass")
})

test_that("clipped peaks fail a blank and put a sample out of range", {
  x <- seq(4, 6, length.out = 301)
  peak <- function(height) height * exp(-0.5 * ((x - 5) / 0.05)^2)
  signals <- list(
    peak(10),
    peak(20),
    peak(40),
    pmin(peak(30), 25),
    pmin(peak(90), 60)
  )
  ids <- paste0("INJ-", seq_along(signals))
  record <- measure_record(
    samples = tibble::tibble(sample_id = ids),
    injections = tibble::tibble(injection_id = ids, sample_id = ids),
    channels = tibble::tibble(channel_id = "uv", channel_name = "UV"),
    curves = tibble::tibble(
      curve_id = ids,
      injection_id = ids,
      channel_id = "uv",
      .measures = lapply(signals, function(y) new_measure_tbl(x, y))
    )
  )
  manifest <- tibble::tibble(
    injection_id = ids,
    injection_type = c(rep("standard", 3), "blank", "unknown"),
    nominal_conc = c(1, 2, 4, NA, NA)
  )
  # These standards fall exactly on a line, which `summary.lm()` warns about.
  batch <- suppressWarnings(measure_quantify_batch(
    record,
    manifest,
    window = c(4.5, 5.5),
    min_prominence = 1
  ))
  results <- summary(batch)
  expect_equal(results$peak_count, rep(1L, 5))
  expect_equal(results$outcome[4:5], c("blank_interference", "above_uloq"))
  expect_equal(results$qc_status[4:5], c("fail", "out_of_range"))
  expect_true(is.na(results$reported_conc[[5]]))
})
