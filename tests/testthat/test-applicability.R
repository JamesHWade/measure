# ==============================================================================
# Step & Pack Applicability Metadata and Evaluation Tests (#233)
# ==============================================================================

test_that("every exported core step is registered with valid applicability metadata", {
  core_steps <- measure_steps(packs = "measure", include_applicability = TRUE)
  expect_gt(nrow(core_steps), 90L)

  # Fail if any core step lacks applicability metadata
  has_app <- vapply(
    core_steps$applicability,
    inherits,
    logical(1),
    "measure_step_applicability"
  )
  expect_true(
    all(has_app),
    info = paste(
      "Core steps missing applicability metadata:",
      paste(core_steps$step_name[!has_app], collapse = ", ")
    )
  )
  expect_false(anyNA(core_steps$effect))
  expect_false(anyNA(core_steps$maturity))

  # Fail if any exported step_measure_* function is unregistered
  exported_steps <- grepv(
    "^step_measure_",
    getNamespaceExports("measure")
  )
  unregistered <- setdiff(exported_steps, core_steps$step_name)
  expect_identical(
    unregistered,
    character(),
    info = paste(
      "Exported step_measure_* functions missing from registry:",
      paste(unregistered, collapse = ", ")
    )
  )

  # Core measure pack also declares pack applicability
  packs <- measure_packs(include_applicability = TRUE)
  measure_pack <- packs[packs$name == "measure", , drop = FALSE]
  expect_s3_class(
    measure_pack$applicability[[1L]],
    "measure_pack_applicability"
  )
})

test_that("applicability declarations validate inputs strictly", {
  expect_error(
    measure_step_applicability(data_format = "invalid_fmt"),
    "Unsupported value"
  )
  expect_error(
    measure_step_applicability(ndim = "3d"),
    "Unsupported value"
  )
  expect_error(
    measure_step_applicability(min_points = 0),
    "positive whole number"
  )
  expect_error(
    measure_step_applicability(required_roles = "made_up_role"),
    "Unsupported value"
  )
  expect_error(
    register_measure_step("step_x", "measure", applicability = list(a = 1)),
    "measure_step_applicability"
  )
  expect_error(
    register_measure_pack("pkg_x", "tech", applicability = list(a = 1)),
    "measure_pack_applicability"
  )
})

test_that("three structurally different inputs return expected applicable sets and exclusion reasons", {
  # 1. Wide-format spectrum set
  wide_spectra <- tibble::tibble(
    sample_id = c("S1", "S2", "S3"),
    wn_1000 = c(0.12, 0.15, 0.11),
    wn_1004 = c(0.24, 0.28, 0.22),
    wn_1008 = c(0.35, 0.40, 0.31),
    wn_1012 = c(0.18, 0.20, 0.16),
    wn_1016 = c(0.10, 0.12, 0.09)
  )
  res_wide <- measure_applicable_steps(wide_spectra, check_packages = FALSE)
  expect_s3_class(res_wide, "measure_applicability_tbl")
  expect_output(print(res_wide), "measure_applicability_tbl")
  expect_s3_class(summary(res_wide), "tbl_df")

  # Wide input accepts step_measure_input_wide, excludes long & measure_list & nD steps
  expect_identical(
    res_wide$status[res_wide$step_name == "step_measure_input_wide"],
    "applicable"
  )
  expect_identical(
    res_wide$status[res_wide$step_name == "step_measure_input_long"],
    "not_applicable"
  )
  expect_identical(
    res_wide$deciding_declaration[
      res_wide$step_name == "step_measure_input_long"
    ],
    "input_structure.data_format"
  )
  expect_identical(
    res_wide$status[res_wide$step_name == "step_measure_baseline_als"],
    "not_applicable"
  )
  expect_identical(
    res_wide$deciding_declaration[
      res_wide$step_name == "step_measure_baseline_als"
    ],
    "input_structure.data_format"
  )
  expect_identical(
    res_wide$status[res_wide$step_name == "step_measure_parafac"],
    "not_applicable"
  )

  # 2. Long-format chromatogram batch with roles (blank, standard, qc, run_order)
  long_chrom <- tibble::tibble(
    sample_id = rep(c("BLK1", "STD1", "QC1", "S1", "QC2", "S2"), each = 6L),
    sample_type = rep(
      c("blank", "standard", "qc", "unknown", "qc", "unknown"),
      each = 6L
    ),
    run_order = rep(1:6, each = 6L),
    retention_time = rep(seq(0, 5, by = 1), times = 6L),
    signal = rep(c(0.05, 0.2, 1.4, 0.8, 0.2, 0.06), times = 6L)
  )
  res_long <- measure_applicable_steps(long_chrom, check_packages = FALSE)
  expect_identical(
    res_long$status[res_long$step_name == "step_measure_input_long"],
    "applicable"
  )
  expect_identical(
    res_long$status[res_long$step_name == "step_measure_input_wide"],
    "not_applicable"
  )

  # Once ingested via a recipe with roles, blank/QC/drift/peak-detect apply;
  # peak integration is excluded until peaks are detected; nD is excluded
  rec_chrom <- recipes::recipe(~., data = long_chrom) |>
    recipes::update_role(sample_id, new_role = "id") |>
    step_measure_input_long(signal, location = dplyr::vars(retention_time))
  res_rec <- measure_applicable_steps(
    rec_chrom,
    axis_spacing = "regular",
    check_packages = FALSE
  )
  expect_identical(
    res_rec$status[res_rec$step_name == "step_measure_subtract_blank"],
    "applicable"
  )
  expect_identical(
    res_rec$status[res_rec$step_name == "step_measure_drift_qc_loess"],
    "applicable"
  )
  expect_identical(
    res_rec$status[res_rec$step_name == "step_measure_qc_bracket"],
    "not_applicable"
  )
  expect_identical(
    res_rec$deciding_declaration[
      res_rec$step_name == "step_measure_qc_bracket"
    ],
    "input_structure.data_format"
  )
  expect_identical(
    res_rec$status[res_rec$step_name == "step_measure_drift_linear"],
    "not_applicable"
  )
  expect_identical(
    res_rec$status[res_rec$step_name == "step_measure_peaks_detect"],
    "applicable"
  )
  expect_identical(
    res_rec$status[res_rec$step_name == "step_measure_peaks_integrate"],
    "not_applicable"
  )
  expect_identical(
    res_rec$deciding_declaration[
      res_rec$step_name == "step_measure_peaks_integrate"
    ],
    "required_context.required_columns"
  )
  expect_identical(
    res_rec$status[res_rec$step_name == "step_measure_parafac"],
    "not_applicable"
  )
  expect_identical(
    res_rec$status[res_rec$step_name == "step_measure_channel_ratio"],
    "not_applicable"
  )
  expect_identical(
    res_rec$deciding_declaration[
      res_rec$step_name == "step_measure_channel_ratio"
    ],
    "input_structure.min_channels"
  )

  # 3. nD measurement (tibble with measure_nd_list column, 2 samples)
  nd_df <- tibble::tibble(
    sample_id = c("S1", "S2"),
    eem = new_measure_nd_list(list(
      new_measure_nd_tbl(
        location_1 = c(1, 1, 2, 2),
        location_2 = c(250, 280, 250, 280),
        value = c(0.1, 0.4, 0.2, 0.8),
        dim_names = c("time", "wavelength"),
        dim_units = c("min", "nm")
      ),
      new_measure_nd_tbl(
        location_1 = c(1, 1, 2, 2),
        location_2 = c(250, 280, 250, 280),
        value = c(0.2, 0.5, 0.3, 0.9),
        dim_names = c("time", "wavelength"),
        dim_units = c("min", "nm")
      )
    ))
  )
  res_nd <- measure_applicable_steps(nd_df, check_packages = FALSE)
  expect_identical(
    res_nd$status[res_nd$step_name == "step_measure_parafac"],
    "applicable"
  )
  expect_identical(
    res_nd$status[res_nd$step_name == "step_measure_tucker"],
    "applicable"
  )
  expect_identical(
    res_nd$status[res_nd$step_name == "step_measure_mcr_als"],
    "applicable"
  )
  expect_identical(
    res_nd$status[res_nd$step_name == "step_measure_map"],
    "applicable"
  )
  expect_identical(
    res_nd$status[res_nd$step_name == "step_measure_savitzky_golay"],
    "not_applicable"
  )
  expect_identical(
    res_nd$deciding_declaration[
      res_nd$step_name == "step_measure_savitzky_golay"
    ],
    "input_structure.data_format"
  )
})

test_that("three-valued cannot_be_determined distinguishes undeclared context from definite exclusion", {
  # Plain measure_list with regular spacing and no role metadata
  df_plain <- tibble::tibble(
    id = c("A", "B"),
    .measures = new_measure_list(list(
      new_measure_tbl(1:6, c(0.1, 0.3, 0.8, 0.5, 0.2, 0.1)),
      new_measure_tbl(1:6, c(0.2, 0.4, 0.9, 0.6, 0.3, 0.2))
    ))
  )

  # Without roles declared -> blank subtraction is cannot_be_determined
  res_unknown <- measure_applicable_steps(df_plain, check_packages = FALSE)
  expect_identical(
    res_unknown$status[res_unknown$step_name == "step_measure_subtract_blank"],
    "cannot_be_determined"
  )
  expect_identical(
    res_unknown$deciding_declaration[
      res_unknown$step_name == "step_measure_subtract_blank"
    ],
    "required_context.required_roles"
  )

  # Explicitly declaring roles = character() -> definitively not_applicable
  res_no_roles <- measure_applicable_steps(
    df_plain,
    roles = character(),
    check_packages = FALSE
  )
  expect_identical(
    res_no_roles$status[
      res_no_roles$step_name == "step_measure_subtract_blank"
    ],
    "not_applicable"
  )

  # Explicitly declaring roles = "blank" -> applicable
  res_with_blank <- measure_applicable_steps(
    df_plain,
    roles = "blank",
    check_packages = FALSE
  )
  expect_identical(
    res_with_blank$status[
      res_with_blank$step_name == "step_measure_subtract_blank"
    ],
    "applicable"
  )

  # Irregular axis excludes regular-spacing steps but allows irregular-tolerant ones
  df_irreg <- tibble::tibble(
    id = c("A", "B"),
    .measures = new_measure_list(list(
      new_measure_tbl(c(1, 1.2, 3.5, 4.0, 9.0), c(0.1, 0.2, 0.5, 0.3, 0.1)),
      new_measure_tbl(c(1, 1.2, 3.5, 4.0, 9.0), c(0.2, 0.3, 0.6, 0.4, 0.2))
    ))
  )
  res_irreg <- measure_applicable_steps(df_irreg, check_packages = FALSE)
  expect_identical(
    res_irreg$status[res_irreg$step_name == "step_measure_savitzky_golay"],
    "not_applicable"
  )
  expect_identical(
    res_irreg$deciding_declaration[
      res_irreg$step_name == "step_measure_savitzky_golay"
    ],
    "input_structure.axis_spacing"
  )
  expect_identical(
    res_irreg$status[res_irreg$step_name == "step_measure_baseline_poly"],
    "applicable"
  )

  # Negative signal values exclude log/absorbance steps
  df_neg <- tibble::tibble(
    id = c("A", "B"),
    .measures = new_measure_list(list(
      new_measure_tbl(1:5, c(-0.2, 0.1, 0.5, 0.2, 0.0)),
      new_measure_tbl(1:5, c(-0.1, 0.2, 0.6, 0.3, 0.1))
    ))
  )
  res_neg <- measure_applicable_steps(df_neg, check_packages = FALSE)
  expect_identical(
    res_neg$status[res_neg$step_name == "step_measure_log"],
    "not_applicable"
  )
  expect_identical(
    res_neg$deciding_declaration[res_neg$step_name == "step_measure_log"],
    "input_structure.value_domain"
  )

  # Output preserves exact registry order (never ranks methods)
  expect_identical(res_unknown$step_name, measure_steps()$step_name)
})

test_that("step declarations match runtime behavior when required context is omitted", {
  df_no_roles <- tibble::tibble(
    id = c("S1", "S2"),
    .measures = new_measure_list(list(
      new_measure_tbl(1:6, c(0.1, 0.4, 0.8, 0.4, 0.2, 0.1)),
      new_measure_tbl(1:6, c(0.2, 0.5, 0.9, 0.5, 0.3, 0.2))
    ))
  )

  # step_measure_subtract_blank declares required_roles = "blank" -> fails without blank
  expect_error(
    recipes::recipe(~., data = df_no_roles) |>
      recipes::update_role(id, new_role = "id") |>
      step_measure_subtract_blank() |>
      recipes::prep()
  )

  # step_measure_osc declares required_roles = "outcome" -> fails without outcome
  expect_error(
    recipes::recipe(~., data = df_no_roles) |>
      recipes::update_role(id, new_role = "id") |>
      step_measure_osc() |>
      recipes::prep()
  )

  # step_measure_peaks_integrate declares required_columns = "peaks" -> fails without peaks
  expect_error(
    recipes::recipe(~., data = df_no_roles) |>
      recipes::update_role(id, new_role = "id") |>
      step_measure_peaks_integrate() |>
      recipes::prep()
  )
})

test_that("measure_record vocabulary annotations inform role applicability and packs evaluate cleanly", {
  rec <- measure_record(
    samples = tibble::tibble(sample_id = c("blk-1", "s-1")),
    injections = tibble::tibble(
      injection_id = c("inj-1", "inj-2"),
      sample_id = c("blk-1", "s-1")
    ),
    channels = tibble::tibble(channel_id = "uv", channel_name = "UV"),
    curves = tibble::tibble(
      curve_id = c("c1", "c2"),
      injection_id = c("inj-1", "inj-2"),
      channel_id = c("uv", "uv"),
      .measures = list(
        new_measure_tbl(1:5, c(0.01, 0.02, 0.01, 0.02, 0.01)),
        new_measure_tbl(1:5, c(0.1, 0.5, 0.9, 0.4, 0.1))
      )
    )
  ) |>
    measure_annotate(
      target_type = "sample",
      target_id = "blk-1",
      element = "sample_role",
      term = measure_term("afo", "AFR_0001122", label = "blank role"),
      declared_by = "analyst"
    )

  res_rec <- measure_applicable_steps(rec, check_packages = FALSE)
  expect_identical(
    res_rec$status[res_rec$step_name == "step_measure_subtract_blank"],
    "applicable"
  )

  pack_res <- measure_applicable_packs(rec, check_packages = FALSE)
  expect_true("measure" %in% pack_res$pack_name)
  expect_identical(
    pack_res$status[pack_res$pack_name == "measure"],
    "applicable"
  )
})

test_that("check_measure_recipe(check_applicability = TRUE) flags inapplicable steps", {
  long_df <- tibble::tibble(
    id = rep(c("S1", "S2"), each = 5L),
    rt = rep(1:5, times = 2L),
    signal = rep(c(0.1, 0.3, 0.8, 0.4, 0.1), times = 2L)
  )
  bad_rec <- recipes::recipe(~., data = long_df) |>
    recipes::update_role(id, new_role = "id") |>
    step_measure_input_long(signal, location = dplyr::vars(rt)) |>
    step_measure_peaks_integrate()

  issues <- check_measure_recipe(bad_rec, check_applicability = TRUE)
  expect_true("step_not_applicable" %in% issues$check)
})

test_that("step registered without applicability metadata reports cannot_be_determined", {
  local_measure_registry()
  register_measure_pack("legacy.pack", "Legacy", version = "0.1.0")
  register_measure_step(
    "step_legacy_custom",
    "legacy.pack",
    category = "processing",
    description = "Legacy step without applicability"
  )

  df <- tibble::tibble(
    id = "S1",
    .measures = new_measure_list(list(new_measure_tbl(1:4, c(1, 2, 3, 4))))
  )
  res <- measure_applicable_steps(df, packs = "legacy.pack")
  expect_identical(res$status, "cannot_be_determined")
  expect_identical(res$deciding_declaration, "applicability")
})

test_that("PR #237 review hardenings: metadata, recipe state propagation, roles, multi-col, and instance checks", {
  # 1. Registry declaration fixes (mcr_als, parafac, output_wide, calibrate_x/y, tabular_features)
  steps_meta <- measure_steps(packs = "measure", include_applicability = TRUE)
  app_of <- function(nm) {
    steps_meta$applicability[[match(nm, steps_meta$step_name)]]
  }
  expect_identical(
    app_of("step_measure_output_wide")$input_structure$ndim,
    "1d"
  )
  expect_identical(
    app_of("step_measure_output_wide")$input_structure$data_format,
    "measure_list"
  )
  expect_true(
    app_of("step_measure_parafac")$input_structure$allow_missing_values
  )
  expect_identical(app_of("step_measure_mcr_als")$input_structure$ndim, "nd")
  expect_identical(
    app_of("step_measure_mcr_als")$required_context$optional_packages,
    character()
  )
  expect_identical(
    app_of("step_measure_calibrate_x")$required_context$required_roles,
    character()
  )
  expect_identical(
    app_of("step_measure_calibrate_y")$required_context$required_roles,
    character()
  )

  # 2. Pack required_roles met supplies non-NULL reason
  local({
    local_measure_registry()
    register_measure_pack(
      "role.pack",
      "Test",
      version = "0.1.0",
      applicability = measure_pack_applicability(
        data_formats = "measure_list",
        ndim = "1d",
        required_roles = "blank"
      )
    )
    register_measure_step(
      "step_role_dummy",
      "role.pack",
      category = "processing",
      description = "Role dummy",
      applicability = measure_step_applicability(
        data_format = "measure_list",
        required_roles = "blank"
      )
    )
    df <- tibble::tibble(
      id = "S1",
      .measures = new_measure_list(list(new_measure_tbl(1:5, c(1, 2, 3, 2, 1))))
    )
    pk <- measure_applicable_packs(df, roles = "blank")
    row <- pk[pk$pack_name == "role.pack", , drop = FALSE]
    expect_identical(row$status, "applicable")
    expect_false(is.na(row$reason))
    expect_true(nzchar(row$reason))
  })

  # 3. Tabular feature tables support QC bracket, drift, dilution, surrogate, std addition, batch ref
  feat_tbl <- tibble::tibble(
    sample_id = paste0("S", 1:6),
    sample_type = c(
      "qc",
      "reference",
      "standard",
      "unknown",
      "qc",
      "reference"
    ),
    run_order = 1:6,
    batch_id = rep(c("B1", "B2"), each = 3L),
    dilution_factor = c(1, 1, 2, 5, 1, 1),
    surrogate = c(95, 102, 98, 101, 99, 97),
    analyte_area = c(100, 105, 110, 95, 102, 104)
  )
  feat_res <- measure_applicable_steps(
    feat_tbl,
    roles = c(
      "qc",
      "run_order",
      "batch",
      "reference",
      "dilution",
      "surrogate",
      "standard"
    )
  )
  for (st in c(
    "step_measure_qc_bracket",
    "step_measure_drift_linear",
    "step_measure_drift_spline",
    "step_measure_drift_qc_loess",
    "step_measure_dilution_correct",
    "step_measure_surrogate_recovery",
    "step_measure_standard_addition",
    "step_measure_batch_reference"
  )) {
    expect_identical(
      feat_res$status[feat_res$step_name == st],
      "applicable",
      info = st
    )
  }

  # 4. Outcome on recipes comes strictly from var_info$role == "outcome"
  pred_named_conc <- tibble::tibble(
    id = c("S1", "S2"),
    concentration = c(1, 2),
    .measures = new_measure_list(list(
      new_measure_tbl(1:5, c(0.1, 0.2, 0.3, 0.2, 0.1)),
      new_measure_tbl(1:5, c(0.2, 0.4, 0.6, 0.4, 0.2))
    ))
  )
  rec_no_outcome <- recipes::recipe(~., data = pred_named_conc) |>
    recipes::update_role(id, new_role = "id")
  res_no_out <- measure_applicable_steps(rec_no_outcome)
  expect_identical(
    res_no_out$status[res_no_out$step_name == "step_measure_osc"],
    "not_applicable"
  )

  # 5. nD selector with starts_with() + multi-channel accumulation + impute clears NA
  nd_long <- tibble::tibble(
    id = rep(c("S1", "S2"), each = 4L),
    location_1 = rep(c(1, 1, 2, 2), times = 2L),
    location_2 = rep(c(250, 280, 250, 280), times = 2L),
    signal = c(0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8)
  )
  rec_nd <- recipes::recipe(~., data = nd_long) |>
    recipes::update_role(id, new_role = "id") |>
    step_measure_input_long(
      signal,
      location = dplyr::vars(dplyr::starts_with("location_"))
    )
  res_nd_rec <- measure_applicable_steps(rec_nd, check_packages = FALSE)
  expect_identical(
    res_nd_rec$status[res_nd_rec$step_name == "step_measure_mcr_als"],
    "applicable"
  )

  two_ch_long <- tibble::tibble(
    id = rep(c("S1", "S2"), each = 5L),
    rt = rep(1:5, times = 2L),
    uv = rep(c(0.1, 0.2, 0.3, 0.2, 0.1), times = 2L),
    ri = rep(c(1.0, NA_real_, 1.2, 1.1, 1.0), times = 2L)
  )
  rec_2ch_imp <- recipes::recipe(~., data = two_ch_long) |>
    recipes::update_role(id, new_role = "id") |>
    step_measure_input_long(uv, location = dplyr::vars(rt), col_name = ".uv") |>
    step_measure_input_long(ri, location = dplyr::vars(rt), col_name = ".ri") |>
    step_measure_impute()
  res_2ch <- measure_applicable_steps(rec_2ch_imp, axis_spacing = "regular")
  expect_identical(
    res_2ch$status[res_2ch$step_name == "step_measure_channel_ratio"],
    "applicable"
  )
  expect_identical(
    res_2ch$status[res_2ch$step_name == "step_measure_savitzky_golay"],
    "applicable"
  )

  # Decomposition removes nD column -> nD steps become not_applicable
  rec_after_mcr <- suppressWarnings(rec_nd |> step_measure_mcr_als())
  res_after_mcr <- measure_applicable_steps(rec_after_mcr)
  expect_identical(
    res_after_mcr$status[res_after_mcr$step_name == "step_measure_mcr_als"],
    "not_applicable"
  )

  # 6. Explicit roles = character() overrides inferred roles (never merged)
  tbl_with_blank <- tibble::tibble(
    id = c("B1", "S1"),
    sample_type = c("blank", "unknown"),
    .measures = new_measure_list(list(
      new_measure_tbl(1:5, c(0.1, 0.2, 0.3, 0.2, 0.1)),
      new_measure_tbl(1:5, c(0.2, 0.4, 0.6, 0.4, 0.2))
    ))
  )
  expect_identical(
    measure_applicable_steps(tbl_with_blank, roles = character())$status[
      measure_applicable_steps(tbl_with_blank, roles = character())$step_name ==
        "step_measure_subtract_blank"
    ],
    "not_applicable"
  )

  # 7. Column order independence across multiple measurement columns
  clean_col <- new_measure_list(list(new_measure_tbl(1:6, c(1, 2, 3, 2, 1, 2))))
  bad_col <- new_measure_list(list(
    new_measure_tbl(c(1, 1.5, 4, 8), c(1, NA_real_, 2, 1))
  ))
  df_ab <- tibble::tibble(id = "S1", a = clean_col, b = bad_col)
  df_ba <- tibble::tibble(id = "S1", b = bad_col, a = clean_col)
  res_ab <- measure_applicable_steps(df_ab, roles = character())
  res_ba <- measure_applicable_steps(df_ba, roles = character())
  expect_identical(res_ab$status, res_ba$status)
  expect_identical(
    res_ab$status[res_ab$step_name == "step_measure_savitzky_golay"],
    "not_applicable"
  )

  # 8. Long format without ID role does not conflate row count with n_samples;
  #    run_order alone does not declare blank absent; unknown doesn't mask definite exclusion
  long_no_id <- tibble::tibble(
    group = rep(c("S1", "S2"), each = 100L),
    run_order = seq_len(200L),
    rt = rep(1:100, times = 2L),
    signal = stats::runif(200L, 1, 2)
  )
  rec_long_noid <- recipes::recipe(~., data = long_no_id) |>
    step_measure_input_long(signal, location = dplyr::vars(rt))
  res_noid <- measure_applicable_steps(rec_long_noid)
  # run_order is present, blank is not inferred -> cannot_be_determined (not false not_applicable)
  expect_identical(
    res_noid$status[res_noid$step_name == "step_measure_subtract_blank"],
    "cannot_be_determined"
  )
  # n_points_min unknown -> min_points > 1 cannot fall through to applicable
  expect_identical(
    res_noid$status[res_noid$step_name == "step_measure_baseline_als"],
    "cannot_be_determined"
  )
  # Unknown spacing must not hide definite absence when roles = character()
  df_no_roles <- tibble::tibble(
    id = "S1",
    .measures = new_measure_list(list(new_measure_tbl(
      1:6,
      c(1, 2, 3, 2, 1, 2)
    )))
  )
  res_def <- measure_applicable_steps(
    df_no_roles,
    roles = character(),
    check_packages = FALSE
  )
  # Definite missing-value or missing-role failure dominates even if axis_spacing were NA
  df_one_pt <- tibble::tibble(
    id = "S1",
    .measures = new_measure_list(list(new_measure_tbl(1, 1)))
  )
  res_one <- measure_applicable_steps(df_one_pt, roles = character())
  expect_identical(
    res_one$status[res_one$step_name == "step_measure_savitzky_golay"],
    "not_applicable"
  )

  # 9. preconditions$requires_before checks recipe history vs unknown on raw df
  local({
    local_measure_registry()
    register_measure_pack("pre.pack", "Pre", version = "0.1.0")
    register_measure_step(
      "step_needs_cal",
      "pre.pack",
      category = "processing",
      description = "Needs prior calibration step",
      applicability = measure_step_applicability(
        data_format = "measure_list",
        requires_before = c("io", "calibration")
      )
    )
    raw_ml <- tibble::tibble(
      id = "S1",
      .measures = new_measure_list(list(new_measure_tbl(1:5, 1:5)))
    )
    expect_identical(
      measure_applicable_steps(raw_ml, packs = "pre.pack")$status,
      "cannot_be_determined"
    )
    rec_no_cal <- recipes::recipe(~., data = raw_ml) |>
      recipes::update_role(id, new_role = "id")
    expect_identical(
      measure_applicable_steps(rec_no_cal, packs = "pre.pack")$status,
      "not_applicable"
    )
    rec_with_cal <- rec_no_cal |> step_measure_calibrate_y(response_factor = 2)
    expect_identical(
      measure_applicable_steps(rec_with_cal, packs = "pre.pack")$status,
      "applicable"
    )
  })

  # 10. check_measure_recipe(check_applicability = TRUE) respects step arguments
  df_zero <- tibble::tibble(
    id = c("S1", "S2"),
    .measures = new_measure_list(list(
      new_measure_tbl(1:5, c(0, 0.2, 0.5, 0.2, 0)),
      new_measure_tbl(1:5, c(0.1, 0.3, 0.6, 0.3, 0.1))
    ))
  )
  ok_rec <- recipes::recipe(~., data = df_zero) |>
    recipes::update_role(id, new_role = "id") |>
    step_measure_subtract_blank(blank = rep(0, 5)) |>
    step_measure_log(offset = 1)
  issues_ok <- check_measure_recipe(
    ok_rec,
    check_applicability = TRUE,
    strict = TRUE
  )
  expect_false("step_not_applicable" %in% issues_ok$check)

  # 11. step_measure_peaks_to_table clears measurement/peak state; output_wide allows scalar corrections
  rec_p2t <- recipes::recipe(~., data = long_no_id) |>
    step_measure_input_long(signal, location = dplyr::vars(rt)) |>
    step_measure_peaks_detect() |>
    step_measure_peaks_to_table()
  res_p2t <- measure_applicable_steps(rec_p2t, check_packages = FALSE)
  expect_identical(
    res_p2t$status[res_p2t$step_name == "step_measure_baseline_als"],
    "not_applicable"
  )
  expect_identical(
    res_p2t$status[res_p2t$step_name == "step_measure_peaks_integrate"],
    "not_applicable"
  )

  wide_with_dil <- tibble::tibble(
    sample_id = c("S1", "S2"),
    dilution_factor = c(1, 2),
    .measures = new_measure_list(list(
      new_measure_tbl(1:4, c(1, 2, 3, 4)),
      new_measure_tbl(1:4, c(2, 4, 6, 8))
    ))
  )
  rec_after_wide <- recipes::recipe(~., data = wide_with_dil) |>
    recipes::update_role(sample_id, new_role = "id") |>
    step_measure_output_wide()
  res_after_wide <- measure_applicable_steps(
    rec_after_wide,
    roles = "dilution"
  )
  expect_identical(
    res_after_wide$status[
      res_after_wide$step_name == "step_measure_dilution_correct"
    ],
    "applicable"
  )

  # 12. step_measure_channel_combine(strategy = "stack") produces nD; integrals produce scalar features
  rec_stacked <- recipes::recipe(~., data = two_ch_long) |>
    recipes::update_role(id, new_role = "id") |>
    step_measure_input_long(uv, location = dplyr::vars(rt), col_name = ".uv") |>
    step_measure_input_long(ri, location = dplyr::vars(rt), col_name = ".ri") |>
    step_measure_impute() |>
    step_measure_channel_combine(strategy = "stack")
  res_stacked <- measure_applicable_steps(rec_stacked)
  expect_identical(
    res_stacked$status[res_stacked$step_name == "step_measure_mcr_als"],
    "applicable"
  )
  expect_identical(
    res_stacked$status[res_stacked$step_name == "step_measure_baseline_als"],
    "not_applicable"
  )
  expect_identical(
    res_stacked$status[res_stacked$step_name == "step_measure_channel_ratio"],
    "not_applicable"
  )

  rec_integrals <- recipes::recipe(~., data = wide_with_dil) |>
    recipes::update_role(sample_id, new_role = "id") |>
    step_measure_integrals(regions = list(peak = c(1, 4))) |>
    step_measure_dilution_correct(dilution_col = "dilution_factor")
  res_int <- measure_applicable_steps(
    recipes::recipe(~., data = wide_with_dil) |>
      recipes::update_role(sample_id, new_role = "id") |>
      step_measure_integrals(regions = list(peak = c(1, 4))),
    roles = "dilution"
  )
  expect_identical(
    res_int$status[res_int$step_name == "step_measure_dilution_correct"],
    "applicable"
  )
  int_issues <- check_measure_recipe(
    rec_integrals,
    check_applicability = TRUE,
    strict = TRUE
  )
  expect_false("step_not_applicable" %in% int_issues$check)

  # 13. Partial imputation preserves remaining missingness in other channels
  na_two_ch <- tibble::tibble(
    sample_id = c("s1", "s2"),
    a = new_measure_list(list(
      new_measure_tbl(seq(0, 10, 2), c(1, NA, 3, 4, 5, 6)),
      new_measure_tbl(seq(0, 10, 2), c(2, 3, 4, 5, 6, 7))
    )),
    b = new_measure_list(list(
      new_measure_tbl(seq(0, 10, 2), c(1, 2, NA, 4, 5, 6)),
      new_measure_tbl(seq(0, 10, 2), c(2, 3, 4, 5, 6, 7))
    ))
  )
  rec_partial_imp <- recipes::recipe(~., data = na_two_ch) |>
    recipes::update_role(sample_id, new_role = "id") |>
    step_measure_impute(measures = "a")
  res_partial_imp <- measure_applicable_steps(rec_partial_imp)
  expect_identical(
    res_partial_imp$status[
      res_partial_imp$step_name == "step_measure_savitzky_golay"
    ],
    "not_applicable"
  )
  partial_issues <- check_measure_recipe(
    rec_partial_imp |> step_measure_savitzky_golay(),
    check_applicability = TRUE,
    strict = TRUE
  )
  expect_true("step_not_applicable" %in% partial_issues$check)

  # 14. Channel ratio with remove_original = TRUE reduces two channels to one
  clean_two_ch <- tibble::tibble(
    sample_id = c("s1", "s2"),
    a = new_measure_list(list(
      new_measure_tbl(seq(0, 10, 2), c(1, 2, 3, 4, 5, 6)),
      new_measure_tbl(seq(0, 10, 2), c(2, 3, 4, 5, 6, 7))
    )),
    b = new_measure_list(list(
      new_measure_tbl(seq(0.5, 10.5, 2), c(1, 2, 3, 4, 5, 6)),
      new_measure_tbl(seq(0.5, 10.5, 2), c(2, 3, 4, 5, 6, 7))
    ))
  )
  rec_ratio_rm <- recipes::recipe(~., data = clean_two_ch) |>
    recipes::update_role(sample_id, new_role = "id") |>
    step_measure_channel_ratio(
      numerator = "a",
      denominator = "b",
      remove_original = TRUE
    )
  res_ratio_rm <- measure_applicable_steps(rec_ratio_rm)
  expect_identical(
    res_ratio_rm$status[
      res_ratio_rm$step_name == "step_measure_channel_combine"
    ],
    "not_applicable"
  )
  ratio_issues <- check_measure_recipe(
    rec_ratio_rm |> step_measure_channel_combine(),
    check_applicability = TRUE,
    strict = TRUE
  )
  expect_true("step_not_applicable" %in% ratio_issues$check)

  # 15. Channel align invalidates regular spacing and point count
  rec_ch_align <- recipes::recipe(~., data = clean_two_ch) |>
    recipes::update_role(sample_id, new_role = "id") |>
    step_measure_channel_align(method = "union")
  res_ch_align <- measure_applicable_steps(rec_ch_align)
  expect_identical(
    res_ch_align$status[
      res_ch_align$step_name == "step_measure_savitzky_golay"
    ],
    "cannot_be_determined"
  )

  # 16. Explicit input selectors work on generic numeric column names
  generic_wide_issues <- check_measure_recipe(
    recipes::recipe(~., data = data.frame(a = 1:2, b = 3:4)) |>
      step_measure_input_wide(a, b) |>
      step_measure_output_wide(),
    check_applicability = TRUE,
    strict = TRUE
  )
  expect_false("step_not_applicable" %in% generic_wide_issues$check)

  generic_long_issues <- check_measure_recipe(
    recipes::recipe(~., data = data.frame(x = 1:4, y = c(2, 4, 6, 8))) |>
      step_measure_input_long(y, location = dplyr::vars(x)) |>
      step_measure_output_long(),
    check_applicability = TRUE,
    strict = TRUE
  )
  expect_false("step_not_applicable" %in% generic_long_issues$check)

  # 17. All-NA spectrum remains missing even after unbounded step_measure_impute()
  all_na_tbl <- tibble::tibble(
    sample_id = c("s1", "s2"),
    .measures = new_measure_list(list(
      new_measure_tbl(seq(0, 10, 2), rep(NA_real_, 6L)),
      new_measure_tbl(seq(0, 10, 2), c(1, 2, 3, 4, 5, 6))
    ))
  )
  rec_all_na_imp <- recipes::recipe(~., data = all_na_tbl) |>
    recipes::update_role(sample_id, new_role = "id") |>
    step_measure_impute()
  res_all_na_imp <- measure_applicable_steps(rec_all_na_imp)
  expect_identical(
    res_all_na_imp$status[
      res_all_na_imp$step_name == "step_measure_savitzky_golay"
    ],
    "not_applicable"
  )
})

test_that("nonlinear time-warping steps are marked not_applicable on FT frequency-domain axes (NMR ppm, FT-IR cm^-1) but remain applicable on chromatographic retention time", {
  # 1. Processed FT-NMR record (axis_name = "chemical_shift", axis_unit = "ppm")
  nmr_rec <- measure_record(
    samples = tibble::tibble(sample_id = c("s1", "s2")),
    injections = tibble::tibble(
      injection_id = c("i1", "i2"),
      sample_id = c("s1", "s2")
    ),
    channels = tibble::tibble(channel_id = "1h", channel_name = "1H NMR"),
    curves = tibble::tibble(
      curve_id = c("c1", "c2"),
      injection_id = c("i1", "i2"),
      channel_id = c("1h", "1h"),
      axis_name = c("chemical_shift", "chemical_shift"),
      axis_unit = c("ppm", "ppm"),
      .measures = list(
        new_measure_tbl(
          seq(10, 0, length.out = 20L),
          stats::dnorm(seq(10, 0, length.out = 20L), 5, 0.5)
        ),
        new_measure_tbl(
          seq(10, 0, length.out = 20L),
          stats::dnorm(seq(10, 0, length.out = 20L), 5, 0.5)
        )
      )
    )
  )
  app_nmr <- measure_applicable_steps(
    nmr_rec,
    categories = "alignment",
    check_packages = FALSE
  )
  for (warp_step in c(
    "step_measure_align_dtw",
    "step_measure_align_ptw",
    "step_measure_align_cow"
  )) {
    expect_identical(
      app_nmr$status[app_nmr$step_name == warp_step],
      "not_applicable",
      info = warp_step
    )
    expect_identical(
      app_nmr$deciding_declaration[app_nmr$step_name == warp_step],
      "input_structure.excluded_axis_domains",
      info = warp_step
    )
  }
  # Rigid shift alignment remains applicable on FT-NMR axes
  expect_identical(
    app_nmr$status[app_nmr$step_name == "step_measure_align_shift"],
    "applicable"
  )

  # 2. FT-IR recipe with wavenumber location column excludes nonlinear warping
  ir_long <- tibble::tibble(
    id = rep(c("S1", "S2"), each = 15L),
    wavenumber = rep(seq(4000, 500, length.out = 15L), times = 2L),
    absorbance = rep(seq(0.1, 0.5, length.out = 15L), times = 2L)
  )
  rec_ir <- recipes::recipe(~., data = ir_long) |>
    recipes::update_role(id, new_role = "id") |>
    step_measure_input_long(absorbance, location = dplyr::vars(wavenumber))
  app_ir <- measure_applicable_steps(
    rec_ir,
    axis_spacing = "regular",
    categories = "alignment",
    check_packages = FALSE
  )
  expect_identical(
    app_ir$status[app_ir$step_name == "step_measure_align_cow"],
    "not_applicable"
  )
  expect_identical(
    app_ir$deciding_declaration[app_ir$step_name == "step_measure_align_cow"],
    "input_structure.excluded_axis_domains"
  )
  expect_identical(
    app_ir$status[app_ir$step_name == "step_measure_align_shift"],
    "applicable"
  )

  # 3. Chromatographic retention-time recipe keeps COW/DTW/PTW applicable
  chrom_long <- tibble::tibble(
    id = rep(c("S1", "S2"), each = 15L),
    retention_time = rep(seq(0, 14, by = 1), times = 2L),
    signal = rep(seq(0.1, 0.5, length.out = 15L), times = 2L)
  )
  rec_chrom <- recipes::recipe(~., data = chrom_long) |>
    recipes::update_role(id, new_role = "id") |>
    step_measure_input_long(signal, location = dplyr::vars(retention_time))
  app_chrom <- measure_applicable_steps(
    rec_chrom,
    axis_spacing = "regular",
    categories = "alignment",
    check_packages = FALSE
  )
  expect_identical(
    app_chrom$status[app_chrom$step_name == "step_measure_align_cow"],
    "applicable"
  )
  expect_identical(
    app_chrom$status[app_chrom$step_name == "step_measure_align_dtw"],
    "applicable"
  )

  # 4. Bundled Bruker Aspirin FID result is directly recognized as ft_frequency
  fid_dir <- system.file("extdata", "aspirin-bruker-1h", package = "measure")
  if (dir.exists(fid_dir)) {
    raw_rec <- measure_read_bruker_fid(
      fid_dir,
      "aspirin",
      "scan-01",
      "1h-fid",
      "bruker-aspirin"
    )
    res <- measure_process_nmr_fid(
      raw_rec,
      acqus = fid_dir,
      zf_size = 16384L,
      phase_method = "manual",
      ph0 = 0
    )
    app_fid <- measure_applicable_steps(
      res,
      categories = "alignment",
      check_packages = FALSE
    )
    expect_identical(
      app_fid$status[app_fid$step_name == "step_measure_align_cow"],
      "not_applicable"
    )
    expect_identical(
      app_fid$deciding_declaration[
        app_fid$step_name == "step_measure_align_cow"
      ],
      "input_structure.excluded_axis_domains"
    )
  }
})
