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
    res_rec$status[res_rec$step_name == "step_measure_qc_bracket"],
    "applicable"
  )
  expect_identical(
    res_rec$status[res_rec$step_name == "step_measure_drift_linear"],
    "applicable"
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
