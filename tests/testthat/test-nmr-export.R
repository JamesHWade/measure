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
  # Original raw FID source_sha256 is preserved regardless of processing settings
  expect_identical(
    bundle_1d$spectra_1d[["1H"]]$source_sha256,
    proc_1h$record$sources$source_sha256[1L]
  )
  proc_1h_lb1 <- measure_process_nmr_fid(
    fid_rec,
    acqus,
    lb_hz = 1.0,
    phase_method = "auto",
    baseline_method = "median"
  )
  bundle_1d_lb1 <- measure_export_nmr_evidence(
    specimen_id = "spec-aspirin-fid-01",
    spectrum_1h = proc_1h_lb1,
    solvent = "CDCl3"
  )
  expect_identical(
    bundle_1d_lb1$spectra_1d[["1H"]]$source_sha256,
    bundle_1d$spectra_1d[["1H"]]$source_sha256
  )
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
  expect_identical(
    p0$source_sha256,
    pl_2d$acquisition$record$sources$source_sha256[1L]
  )
  # Changing peak threshold does not mutate the preserved raw 2D source_sha256
  bundle_2d_hi <- measure_export_nmr_evidence(
    specimen_id = "spec-ibuprofen-hsqc-01",
    planes_2d = pl_2d,
    peaks_2d_threshold = 0.25
  )
  expect_identical(bundle_2d_hi$planes_2d[[1L]]$source_sha256, p0$source_sha256)
  # Named list of planes_2d still serializes as a JSON array (not an object)
  tmp_json_named <- withr::local_tempfile(fileext = ".json")
  bundle_2d_named <- measure_export_nmr_evidence(
    specimen_id = "spec-ibuprofen-named",
    planes_2d = list(hsqc = pl_2d),
    path = tmp_json_named
  )
  expect_null(names(bundle_2d_named$planes_2d))
  raw_named_json <- paste(
    readLines(tmp_json_named, warn = FALSE),
    collapse = ""
  )
  expect_true(grepl('"planes_2d"\\s*:\\s*\\[', raw_named_json))
  expect_output(print(bundle_2d), "measure_nmr_evidence_bundle")

  # 3. Bare 1D spectra require explicit spectrometer frequency (never invent 600 MHz)
  bare_13c <- data.frame(
    location = seq(200, 10, length.out = 20),
    value = rep(1.0, 20)
  )
  expect_error(
    measure_export_nmr_evidence(
      specimen_id = "spec-bare-13c",
      spectrum_13c = bare_13c
    ),
    "frequency_13c_mhz"
  )
  bundle_13c <- measure_export_nmr_evidence(
    specimen_id = "spec-bare-13c",
    spectrum_13c = bare_13c,
    frequency_13c_mhz = 150.9
  )
  expect_equal(bundle_13c$spectra_1d[["13C"]]$frequency_mhz, 150.9)

  # 4. Validation errors and peak-preserving downsampling
  # Single-point impulse at index 2 of a 65,536-point spectrum must survive reduction
  y_imp <- numeric(65536L)
  y_imp[2L] <- 42.5
  imp_tbl <- data.frame(
    location = seq(12, 0, length.out = 65536L),
    value = y_imp
  )
  bundle_imp <- measure_export_nmr_evidence(
    specimen_id = "spec-impulse",
    spectrum_1h = imp_tbl,
    frequency_1h_mhz = 600.0,
    downsample_max_points = 32768L
  )
  expect_lte(length(bundle_imp$spectra_1d[["1H"]]$ppm), 32768L)
  expect_true(all(diff(bundle_imp$spectra_1d[["1H"]]$ppm) < 0))
  expect_equal(max(bundle_imp$spectra_1d[["1H"]]$intensity), 42.5)

  # Downsampling with downsample_max_points = 5 preserves at least 5 points even on flat spectra
  flat_tbl <- data.frame(
    location = seq(10, 0, length.out = 20L),
    value = rep(0.0, 20L)
  )
  bundle_flat5 <- measure_export_nmr_evidence(
    specimen_id = "spec-flat5",
    spectrum_1h = flat_tbl,
    frequency_1h_mhz = 600.0,
    downsample_max_points = 5L
  )
  expect_equal(length(bundle_flat5$spectra_1d[["1H"]]$ppm), 5L)
  expect_true(all(diff(bundle_flat5$spectra_1d[["1H"]]$ppm) < 0))

  expect_error(
    measure_export_nmr_evidence(
      specimen_id = "spec-bad-thresh",
      planes_2d = pl_2d,
      peaks_2d_threshold = 1
    ),
    "\\(0, 1\\)"
  )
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
