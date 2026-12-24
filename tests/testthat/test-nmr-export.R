test_that("measure_export_nmr_evidence exports raw Bruker 1D FID and 2D HSQC with digests", {
  fid_dir <- system.file("extdata", "aspirin-bruker-1h", package = "measure")
  hsqc_dir <- system.file(
    "extdata",
    "ibuprofen-bruker-hsqc",
    package = "measure"
  )
  skip_if_not(dir.exists(fid_dir), "Bundled Bruker Aspirin FID not available")
  skip_if_not(
    dir.exists(hsqc_dir),
    "Bundled Bruker Ibuprofen HSQC not available"
  )

  # 1. Process raw Bruker 1D Aspirin FID and export JSON handoff bundle
  acqus <- measure_read_bruker_acqus(fid_dir)
  fid_rec <- measure_read_bruker_fid(
    fid_dir,
    sample_id = "aspirin-cdcl3",
    injection_id = "exp-01",
    source_id = "bruker-aspirin-fid"
  )
  proc_1h <- measure_process_nmr_fid(
    fid_rec,
    acqus,
    lb_hz = 0.3,
    phase_method = "auto",
    baseline_method = "median"
  )

  tmp_json_1d <- withr::local_tempfile(fileext = ".json")
  bundle_1d <- measure_export_nmr_evidence(
    specimen_id = "spec-aspirin-fid-01",
    spectrum_1h = proc_1h,
    solvent = "CDCl3",
    excluded_1h_intervals = list(
      list(lo_ppm = 7.20, hi_ppm = 7.32, label = "CHCl3")
    ),
    downsample_max_points = 8192L,
    path = tmp_json_1d
  )

  expect_s3_class(bundle_1d, "measure_nmr_evidence_bundle")
  expect_identical(bundle_1d$schema, "measure-nmr-evidence/1")
  expect_true(isTRUE(bundle_1d$observed_measurement))
  expect_identical(bundle_1d$specimen_id, "spec-aspirin-fid-01")
  expect_equal(length(bundle_1d$spectra_1d[["1H"]]$ppm), 8192L)
  expect_true(all(diff(bundle_1d$spectra_1d[["1H"]]$ppm) < 0))
  expect_identical(
    bundle_1d$spectra_1d[["1H"]]$processing_settings$decision_sha256,
    proc_1h$decision_sha256
  )
  expect_true(nzchar(bundle_1d$spectra_1d[["1H"]]$source_sha256))
  expect_false(is.null(bundle_1d$spectra_1d[["1H"]]$parser_declaration))
  expect_true(file.exists(tmp_json_1d))

  reloaded_1d <- jsonlite::fromJSON(tmp_json_1d, simplifyVector = FALSE)
  expect_identical(reloaded_1d$schema, "measure-nmr-evidence/1")
  expect_identical(reloaded_1d$bundle_sha256, bundle_1d$bundle_sha256)
  expect_equal(length(reloaded_1d$spectra_1d[["1H"]]$excluded_intervals), 1L)

  # 2. Export real Bruker 2D edited HSQC plane with cross-peaks and sign convention
  pl_2d <- measure_read_bruker_2d(
    hsqc_dir,
    sample_id = "ibuprofen-cdcl3",
    injection_id = "exp-04",
    source_id = "bruker-ibuprofen-hsqc",
    experiment = "HSQC",
    sign_convention = "edited_ch_neg_ch2_pos"
  )
  tmp_json_2d <- withr::local_tempfile(fileext = ".json")
  bundle_2d <- measure_export_nmr_evidence(
    specimen_id = "spec-ibuprofen-hsqc-01",
    planes_2d = pl_2d,
    aliquot_id = "aliquot-nmr-01",
    material_label = "Ibuprofen Bruker 600 MHz",
    peaks_2d_threshold = 0.05,
    path = tmp_json_2d
  )

  expect_equal(length(bundle_2d$planes_2d), 1L)
  p0 <- bundle_2d$planes_2d[[1L]]
  expect_identical(p0$experiment, "HSQC")
  expect_identical(p0$f2_nucleus, "1H")
  expect_identical(p0$f1_nucleus, "13C")
  expect_identical(p0$sign_convention, "edited_ch_neg_ch2_pos")
  expect_equal(length(p0$cross_peaks), 7L)
  expect_false(is.null(p0$parser_declaration))
  expect_true(nzchar(p0$source_sha256))
  expect_output(print(bundle_2d), "measure_nmr_evidence_bundle")

  # 3. Validation errors fail cleanly
  expect_error(
    measure_export_nmr_evidence(specimen_id = "spec-empty"),
    "At least one"
  )
  expect_error(
    measure_export_nmr_evidence(specimen_id = "", planes_2d = pl_2d),
    "non-empty"
  )
  expect_error(
    measure_export_nmr_evidence(
      specimen_id = "spec-bad-pts",
      spectrum_1h = proc_1h,
      downsample_max_points = 50000L
    ),
    "between 5 and 32768"
  )
})
