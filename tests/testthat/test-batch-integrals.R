# ==============================================================================
# Tests for measure_batch_integrals() and measure_reaction_metrics() (#84)
# ==============================================================================

.make_rxn_trace <- function(
  times,
  peaks = list(),
  baseline = 0.2,
  sigma = 0.11
) {
  val <- rep(baseline, length(times))
  for (pk in peaks) {
    a <- pk$area
    rt <- pk$rt
    sd_i <- pk$sd %||% sigma
    if (is.finite(a) && a != 0) {
      val <- val +
        (a / (sd_i * sqrt(2 * pi))) * exp(-0.5 * ((times - rt) / sd_i)^2)
    }
  }
  new_measure_tbl(times, val)
}

.build_rxn_record <- function() {
  times <- seq(2.5, 9.0, by = 0.04)
  # Analytes:
  #   substrate at 4.2 min
  #   product   at 5.8 min
  #   istd      at 7.5 min
  #   unwindowed byproduct at 3.2 min (in INJ-2)
  specs <- list(
    list(
      id = "INJ-1",
      peaks = list(
        list(rt = 4.2, area = 20),
        list(rt = 5.8, area = 60),
        list(rt = 7.5, area = 40)
      )
    ),
    list(
      id = "INJ-2",
      peaks = list(
        list(rt = 3.2, area = 20),
        list(rt = 4.2, area = 10),
        list(rt = 5.8, area = 70),
        list(rt = 7.5, area = 50)
      )
    ),
    list(
      id = "INJ-MISS-SUB",
      peaks = list(
        list(rt = 5.8, area = 60),
        list(rt = 7.5, area = 40)
      )
    ),
    list(
      id = "INJ-INTF-PROD",
      peaks = list(
        list(rt = 4.2, area = 20),
        list(rt = 5.65, area = 30, sd = 0.07),
        list(rt = 6.00, area = 30, sd = 0.07),
        list(rt = 7.5, area = 40)
      )
    ),
    list(
      id = "INJ-NO-IS",
      peaks = list(
        list(rt = 4.2, area = 20),
        list(rt = 5.8, area = 60)
      )
    ),
    list(
      id = "INJ-BLANK",
      peaks = list()
    )
  )

  ids <- vapply(specs, `[[`, character(1), "id")
  curves <- lapply(specs, function(s) .make_rxn_trace(times, s$peaks))
  offsets <- seq(0L, by = length(times), length.out = length(ids))
  src_rows <- lapply(offsets, function(off) off + seq_along(times))

  measure_record(
    samples = tibble::tibble(sample_id = ids),
    injections = tibble::tibble(injection_id = ids, sample_id = ids),
    channels = tibble::tibble(channel_id = "uv254", channel_name = "UV 254 nm"),
    sources = tibble::tibble(
      source_id = "rxn-batch",
      source_name = "rxn_batch.csv",
      source_sha256 = strrep("b", 64L)
    ),
    curves = tibble::tibble(
      curve_id = paste0("C-", ids),
      injection_id = ids,
      channel_id = rep("uv254", length(ids)),
      source_id = rep("rxn-batch", length(ids)),
      axis_name = rep("retention_time", length(ids)),
      axis_unit = rep("min", length(ids)),
      value_name = rep("absorbance", length(ids)),
      value_unit = rep("mAU", length(ids)),
      .measures = curves,
      .source_rows = src_rows
    )
  )
}

# ==============================================================================
# measure_batch_integrals(): three explicit non-calibrated result types
# ==============================================================================

test_that("measure_batch_integrals computes uncalibrated_integral with provenance and candidates", {
  rec <- .build_rxn_record()
  wins <- list(substrate = c(3.8, 4.6), product = c(5.4, 6.2))

  ints <- measure_batch_integrals(
    rec,
    windows = wins,
    result_type = "uncalibrated_integral",
    min_prominence = 1.0
  )

  expect_s3_class(ints, "measure_batch_integrals")
  expect_true(is_measure_batch_integrals(ints))
  expect_false(is_measure_batch_integrals(list()))
  expect_output(print(ints), "uncalibrated_integral")

  res <- tidy(ints)
  expect_identical(summary(ints), res)
  expect_equal(nrow(res), 12L)
  expect_true(all(res$result_type == "uncalibrated_integral"))
  expect_true(all(res$value_unit == "area"))
  expect_true(all(res$source_sha256 == strrep("b", 64L)))

  sub1 <- res[res$injection_id == "INJ-1" & res$analyte == "substrate", ]
  prod1 <- res[res$injection_id == "INJ-1" & res$analyte == "product", ]
  expect_equal(sub1$outcome, "ok")
  expect_equal(sub1$value, sub1$area)
  expect_equal(sub1$area, 20, tolerance = 0.25)
  expect_equal(prod1$area, 60, tolerance = 0.5)
  expect_false(is.na(sub1$peak_source_row_start))

  miss_sub <- res[
    res$injection_id == "INJ-MISS-SUB" & res$analyte == "substrate",
  ]
  expect_equal(miss_sub$outcome, "missing_peak")
  expect_true(is.na(miss_sub$value))

  intf_prod <- res[
    res$injection_id == "INJ-INTF-PROD" & res$analyte == "product",
  ]
  expect_equal(intf_prod$outcome, "interfered_peak")
  expect_true(is.na(intf_prod$value))

  cands <- tidy(ints, type = "candidates")
  cands_intf <- cands[
    cands$injection_id == "INJ-INTF-PROD" & cands$target_name == "product",
  ]
  expect_equal(nrow(cands_intf), 2L)
  expect_false(any(cands_intf$selected))
})

test_that("measure_batch_integrals computes istd_relative_integral and flags ISTD failures", {
  rec <- .build_rxn_record()
  wins <- list(substrate = c(3.8, 4.6), product = c(5.4, 6.2))

  ints <- measure_batch_integrals(
    rec,
    windows = wins,
    result_type = "istd_relative_integral",
    istd_window = c(7.1, 7.9),
    istd_name = "biphenyl",
    min_prominence = 1.0
  )

  expect_output(print(ints), "istd_relative_integral")
  expect_output(print(ints), "biphenyl")

  res <- tidy(ints)
  expect_true(all(res$result_type == "istd_relative_integral"))
  expect_true(all(res$value_unit == "area_ratio"))
  expect_true(all(res$istd_name == "biphenyl"))

  r1 <- res[res$injection_id == "INJ-1", ]
  expect_equal(r1$response_ratio, r1$area / r1$istd_area, tolerance = 1e-12)
  expect_equal(r1$value, r1$response_ratio)
  expect_equal(
    r1$response_ratio[r1$analyte == "substrate"],
    0.5,
    tolerance = 0.02
  )
  expect_equal(
    r1$response_ratio[r1$analyte == "product"],
    1.5,
    tolerance = 0.02
  )

  # Missing ISTD flags both analytes as missing_istd
  no_is <- res[res$injection_id == "INJ-NO-IS", ]
  expect_equal(no_is$outcome, c("missing_istd", "missing_istd"))
  expect_true(all(is.na(no_is$value)))

  # Blank with no ISTD also reports missing_istd rather than 0
  blk <- res[res$injection_id == "INJ-BLANK", ]
  expect_equal(blk$outcome, c("missing_istd", "missing_istd"))
  expect_true(all(is.na(blk$value)))
})

test_that("measure_batch_integrals computes channel_area_fraction under both denominator conventions", {
  rec <- .build_rxn_record()
  wins <- list(substrate = c(3.8, 4.6), product = c(5.4, 6.2))

  frac_all <- measure_batch_integrals(
    rec,
    windows = wins,
    result_type = "channel_area_fraction",
    fraction_denominator = "all_detected_peaks",
    min_prominence = 1.0
  )
  res_all <- tidy(frac_all)
  expect_true(all(res_all$result_type == "channel_area_fraction"))
  expect_true(all(res_all$value_unit == "area_fraction"))

  # INJ-2 has unwindowed peak (20) + substrate (10) + product (70) + istd (50) = 150
  r2_all <- res_all[res_all$injection_id == "INJ-2", ]
  expect_equal(
    r2_all$area_fraction[r2_all$analyte == "substrate"],
    10 / 150,
    tolerance = 0.01
  )
  expect_equal(
    r2_all$area_fraction[r2_all$analyte == "product"],
    70 / 150,
    tolerance = 0.01
  )
  expect_equal(r2_all$area_pct, 100 * r2_all$area_fraction, tolerance = 1e-12)

  # With declared_windows denominator, INJ-2 denominator = 10 + 70 = 80
  frac_win <- measure_batch_integrals(
    rec,
    windows = wins,
    result_type = "channel_area_fraction",
    fraction_denominator = "declared_windows",
    min_prominence = 1.0
  )
  res_win <- tidy(frac_win)
  r2_win <- res_win[res_win$injection_id == "INJ-2", ]
  expect_equal(
    r2_win$area_fraction[r2_win$analyte == "substrate"],
    10 / 80,
    tolerance = 0.01
  )
  expect_equal(
    r2_win$area_fraction[r2_win$analyte == "product"],
    70 / 80,
    tolerance = 0.01
  )
  expect_equal(sum(r2_win$area_fraction), 1.0, tolerance = 1e-12)

  # When one declared window is interfered, declared_windows flags the other analyte as ambiguous_denominator
  intf_sub <- res_win[
    res_win$injection_id == "INJ-INTF-PROD" & res_win$analyte == "substrate",
  ]
  expect_equal(intf_sub$outcome, "ambiguous_denominator")
  expect_true(is.na(intf_sub$area_fraction))
})

test_that("measure_batch_integrals validates windows and ISTD arguments strictly", {
  rec <- .build_rxn_record()

  expect_error(
    measure_batch_integrals(rec, windows = list(c(4, 5))),
    "unique, non-empty names"
  )
  expect_error(
    measure_batch_integrals(rec, windows = list(a = c(4, 5.5), b = c(5.0, 6))),
    "must not overlap"
  )
  expect_error(
    measure_batch_integrals(
      rec,
      windows = list(a = c(4, 5)),
      result_type = "istd_relative_integral"
    ),
    "istd_window"
  )
  expect_error(
    measure_batch_integrals(
      rec,
      windows = list(a = c(4, 5)),
      result_type = "istd_relative_integral",
      istd_window = c(4.8, 5.5)
    ),
    "must not overlap"
  )
  expect_error(
    measure_batch_integrals(
      rec,
      windows = list(a = c(4, 5)),
      result_type = "uncalibrated_integral",
      istd_window = c(7, 8)
    ),
    "only supported"
  )
})

# ==============================================================================
# measure_reaction_metrics(): conversion, selectivity, yield + strict guardrails
# ==============================================================================

test_that("measure_reaction_metrics refuses area fractions and uncalibrated areas without response factors", {
  rec <- .build_rxn_record()
  wins <- list(substrate = c(3.8, 4.6), product = c(5.4, 6.2))

  frac <- measure_batch_integrals(
    rec,
    windows = wins,
    result_type = "channel_area_fraction",
    min_prominence = 1.0
  )
  expect_error(
    measure_reaction_metrics(
      frac,
      product = "product",
      substrate = "substrate",
      starting_conc = 100
    ),
    "channel_area_fraction"
  )

  uncal <- measure_batch_integrals(
    rec,
    windows = wins,
    result_type = "uncalibrated_integral",
    min_prominence = 1.0
  )
  expect_error(
    measure_reaction_metrics(
      uncal,
      product = "product",
      substrate = "substrate",
      starting_conc = 100
    ),
    "response_factors"
  )
  expect_error(
    measure_reaction_metrics(
      uncal,
      product = "product",
      substrate = "substrate",
      starting_conc = 100,
      response_factors = c(product = 0.02)
    ),
    "missing required analyte"
  )
})

test_that("measure_reaction_metrics computes exact conversion, yield, selectivity and preserves failure states", {
  rec <- .build_rxn_record()
  wins <- list(substrate = c(3.8, 4.6), product = c(5.4, 6.2))
  manifest <- tibble::tibble(
    injection_id = c(
      "INJ-1",
      "INJ-2",
      "INJ-MISS-SUB",
      "INJ-INTF-PROD",
      "INJ-NO-IS"
    ),
    dilution_factor = c(1, 2, 1, 1, 1)
  )

  ints <- measure_batch_integrals(
    rec,
    windows = wins,
    result_type = "istd_relative_integral",
    manifest = manifest,
    istd_window = c(7.1, 7.9),
    min_prominence = 1.0
  )

  # Response factors (ratio per mM):
  #   substrate RF = 0.02 -> INJ-1 ratio ~ 0.5 -> sub_conc ~ 25 mM (conv ~ 75%)
  #   product   RF = 0.025 -> INJ-1 ratio ~ 1.5 -> prod_conc ~ 60 mM (yield ~ 60%, sel ~ 80%)
  #   INJ-2 (2x dilution, starting_conc = 160 mM):
  #     ratio_sub ~ 0.2 -> sub_conc ~ (0.2 / 0.02) * 2 = 20 mM -> conv ~ 87.5%
  #     ratio_prod ~ 1.4 -> prod_conc ~ (1.4 / 0.025) * 2 = 112 mM -> yield ~ 70%, sel ~ 80%
  start_df <- tibble::tibble(
    injection_id = manifest$injection_id,
    starting_conc = c(100, 160, 100, 100, 100)
  )
  rxn <- measure_reaction_metrics(
    ints,
    product = "product",
    substrate = "substrate",
    starting_conc = start_df,
    stoichiometry = 1,
    response_factors = c(substrate = 0.02, product = 0.025),
    conc_unit = "mM"
  )

  expect_s3_class(rxn, "measure_reaction_metrics")
  expect_true(is_measure_reaction_metrics(rxn))
  expect_output(print(rxn), "measure_reaction_metrics")

  res <- tidy(rxn)
  expect_identical(summary(rxn), res)

  # Verify exact algebra from observed response ratios
  ints_res <- tidy(ints)
  r1_sub <- ints_res$value[
    ints_res$injection_id == "INJ-1" & ints_res$analyte == "substrate"
  ] /
    0.02
  r1_prod <- ints_res$value[
    ints_res$injection_id == "INJ-1" & ints_res$analyte == "product"
  ] /
    0.025
  expect_equal(
    res$conversion_pct[[1L]],
    100 * (100 - r1_sub) / 100,
    tolerance = 1e-12
  )
  expect_equal(res$yield_pct[[1L]], 100 * r1_prod / 100, tolerance = 1e-12)
  expect_equal(
    res$selectivity_pct[[1L]],
    100 * r1_prod / (100 - r1_sub),
    tolerance = 1e-12
  )
  expect_equal(res$status[[1L]], "ok")
  expect_true(is.na(res$flags[[1L]]))

  # INJ-2 with 2x dilution and 160 mM loading
  expect_equal(res$conversion_pct[[2L]], 87.5, tolerance = 1.0)
  expect_equal(res$yield_pct[[2L]], 70.0, tolerance = 1.0)
  expect_equal(res$selectivity_pct[[2L]], 80.0, tolerance = 1.0)

  # Missing substrate does NOT silently produce 100% conversion
  expect_true(is.na(res$conversion_pct[[3L]]))
  expect_true(is.na(res$selectivity_pct[[3L]]))
  expect_equal(res$yield_pct[[3L]], 60, tolerance = 1.0)
  expect_equal(res$status[[3L]], "substrate_missing_peak")

  # Interfered product does NOT produce 0% yield
  expect_true(is.na(res$yield_pct[[4L]]))
  expect_true(is.na(res$selectivity_pct[[4L]]))
  expect_equal(res$conversion_pct[[4L]], 75, tolerance = 1.0)
  expect_equal(res$status[[4L]], "product_interfered_peak")

  # Missing ISTD leaves all metrics NA
  expect_true(is.na(res$conversion_pct[[5L]]))
  expect_true(is.na(res$yield_pct[[5L]]))
  expect_true(is.na(res$selectivity_pct[[5L]]))
  expect_equal(res$status[[5L]], "substrate_and_product_unquantified")
})

test_that("measure_reaction_metrics handles stoichiometry, calibrated batch results, and physical flags", {
  # Test with calibrated measure_batch_results (lc_batch_control fixture)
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
  cols <- c(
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
  rec <- read_measure_record_delim(
    data_path,
    cols,
    source_id = "lc-batch-control"
  )
  manifest <- utils::read.csv(manifest_path, stringsAsFactors = FALSE)
  batch <- measure_quantify_batch(
    rec,
    manifest,
    window = c(4.8, 5.6),
    analyte = "caffeine_control",
    conc_unit = "mg/L",
    calibration_revision = "cal-control-v1",
    min_prominence = 1.0
  )

  # Mass-basis batch (mg/L) must reject molar stoichiometry without molecular_weights
  expect_error(
    measure_reaction_metrics(
      batch,
      product = "caffeine_control",
      substrate = NULL,
      starting_conc = 100,
      stoichiometry = 0.5
    ),
    "mass concentration unit"
  )

  # Conflicting conc_unit override on calibrated batch must error (never silently relabel)
  expect_error(
    measure_reaction_metrics(
      batch,
      product = "caffeine_control",
      substrate = NULL,
      starting_conc = 100,
      conc_unit = "mM"
    ),
    "conflicts with calibrated batch unit"
  )

  # Mass-conserving dimerization 2 A -> A2 (MW_A = 100, MW_A2 = 200, stoichiometry = 0.5):
  # starting_conc = 50 mg/L of A (0.5 mmol/L) -> theoretical max A2 = 0.25 mmol/L = 50 mg/L!
  # UNK-1 (INJ-09, ~35 mg/L) -> yield ~ 70%
  # UNK-2 (INJ-10, ~80 mg/L) -> yield ~ 160% -> preserved unclipped with exceeds_theoretical_yield flag!
  # UNK-3 (INJ-11, above_uloq) -> NA yield with product_above_uloq status!
  rxn <- measure_reaction_metrics(
    batch,
    product = "caffeine_control",
    substrate = NULL,
    starting_conc = 50,
    stoichiometry = 0.5,
    molecular_weights = c(limiting = 100, caffeine_control = 200)
  )
  res <- tidy(rxn)

  expect_identical(rxn$method$conc_unit, "mg/L")
  expect_identical(rxn$method$molar_basis, "mass_converted_to_molar")
  expect_identical(
    rxn$method$calibration_revisions[["caffeine_control"]],
    "cal-control-v1"
  )

  unk1 <- res[res$injection_id == "INJ-09", ]
  expect_equal(
    unk1$yield_pct,
    100 * (unk1$product_conc / 200) / ((50 / 100) * 0.5),
    tolerance = 1e-12
  )
  expect_equal(unk1$status, "ok")
  expect_true(is.na(unk1$flags))

  unk2 <- res[res$injection_id == "INJ-10", ]
  expect_gt(unk2$yield_pct, 100)
  expect_match(unk2$flags, "exceeds_theoretical_yield")

  unk3 <- res[res$injection_id == "INJ-11", ]
  expect_true(is.na(unk3$yield_pct))
  expect_equal(unk3$status, "product_above_uloq")

  # Disallow response_factors on already-calibrated batch results
  expect_error(
    measure_reaction_metrics(
      batch,
      product = "caffeine_control",
      starting_conc = 100,
      response_factors = c(caffeine_control = 1)
    ),
    "cannot be supplied"
  )
})

test_that("measure_batch_integrals and measure_reaction_metrics validate types and normalize molar units", {
  rec <- .build_rxn_record()
  wins <- list(substrate = c(3.8, 4.6), product = c(5.4, 6.2))

  # Fractional batch_order must be rejected instead of silently truncated
  bad_ord <- tibble::tibble(
    injection_id = c("INJ-1", "INJ-2"),
    batch_order = c(1.0, 1.9)
  )
  expect_error(
    measure_batch_integrals(
      rec,
      windows = wins,
      manifest = bad_ord,
      min_prominence = 1.0
    ),
    "whole numbers"
  )

  ints <- measure_batch_integrals(
    rec,
    windows = wins,
    manifest = tibble::tibble(injection_id = c("INJ-1", "INJ-2")),
    result_type = "istd_relative_integral",
    istd_window = c(7.1, 7.9),
    min_prominence = 1.0
  )

  # Factor starting_conc column in data frame must be rejected (never coerced to level codes)
  factor_df <- tibble::tibble(
    injection_id = c("INJ-1", "INJ-2"),
    starting_conc = factor(c("100", "200"))
  )
  expect_error(
    measure_reaction_metrics(
      ints,
      product = "product",
      substrate = "substrate",
      starting_conc = factor_df,
      response_factors = c(substrate = 0.02, product = 0.025),
      conc_unit = "mmol/l"
    ),
    "must be numeric"
  )

  # Case/micro variants of molar units ("mmol/l", "µmol/l") are recognized consistently
  rxn_ci <- measure_reaction_metrics(
    ints,
    product = "product",
    substrate = "substrate",
    starting_conc = 100,
    response_factors = c(substrate = 0.02, product = 0.025),
    conc_unit = "mmol/l"
  )
  expect_identical(rxn_ci$method$molar_basis, "molar")
  expect_equal(tidy(rxn_ci)$status[[1L]], "ok")
})
