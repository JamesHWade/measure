gcms_example <- function() {
  system.file("extdata", "gcms-ei.cdf", package = "measure", mustWork = TRUE)
}

test_that("measure_read_andi_ms reads GC-MS EI CDF, links to traces/targets/RI, and round-trips through native bundles", {
  path <- gcms_example()
  run <- measure_read_andi_ms(
    path,
    sample_id = "alkane-mix",
    injection_id = "inj-1",
    channel_id = "gcms",
    stream_id = "ei-1",
    source_id = "cdf-1",
    technique = "gc-ms"
  )

  expect_true(is_measure_acquisition(run))
  expect_identical(nrow(run$scans), 8L)
  expect_identical(run$scans$scan_id, paste0("scan=", 1:8))
  expect_identical(run$scans$source_scan_id, paste0("scan=", 1:8))
  expect_identical(run$scans$polarity, rep("positive", 8L))
  expect_identical(run$scans$ms_level, rep(1L, 8L))
  expect_identical(run$scans$spectrum_type, rep("centroid", 8L))
  expect_identical(
    run$scans$retention_time,
    c(110, 120, 150, 175, 180, 185, 240, 260)
  )
  expect_identical(run$streams$time_unit, "s")
  expect_identical(run$streams$mz_unit, "m/z")
  expect_identical(run$streams$value_unit, "Arbitrary Intensity Units")

  # Acquired-empty scan 1 preserved cleanly
  expect_identical(nrow(run$scans$.measures[[1L]]), 0L)
  expect_identical(run$scans$.source_rows[[1L]], integer())

  # Provenance and MS metadata sidecar
  sha <- digest::digest(file = path, algo = "sha256")
  expect_identical(run$record$sources$source_sha256, sha)
  parser <- measure_parser(run)
  expect_identical(parser$parser_name, "measure_read_andi_ms")
  expect_identical(parser$source_format, "ANDI-MS NetCDF-3 (v1)")
  expect_identical(parser$source_digests$source_sha256, sha)

  meta <- measure_get_ms_metadata(run)
  expect_true(is_measure_ms_metadata(meta))
  expect_identical(meta$stream_context$technique, "gc-ms")
  expect_identical(meta$stream_context$ionization_mode, "ei")
  expect_identical(
    meta$stream_context$instrument_model,
    "Synthetic EI Quadrupole"
  )

  # TIC and XIC extraction + GC Van den Dool-Kratz retention index
  tic <- measure_ms_trace(run, "ei-1", "positive", 1L)
  expect_identical(tic$status[[1L]], "empty_scan")
  expect_equal(
    tic$value,
    c(0, 2030, 25, 500, 2500, 535, 2230, 20),
    tolerance = 1e-6
  )

  xic91 <- measure_ms_trace(run, "ei-1", "positive", 1L, c(90.5, 91.5))
  expect_equal(xic91$value, c(0, 0, 0, 300, 1500, 320, 0, 0), tolerance = 1e-6)

  targets <- data.frame(
    candidate_id = "alkylbenzene",
    ion_id = "m91",
    mz = 91
  )
  tgt <- measure_ms_targets(
    run,
    "ei-1",
    "positive",
    targets,
    time_range = c(170, 190),
    tolerance = 0.5,
    tolerance_unit = "mz"
  )
  expect_identical(tgt$summary$status, "detected")
  expect_identical(tgt$summary$apex_time, 180)

  alkanes <- data.frame(carbon = c(10, 12), location = c(120, 240))
  ri <- measure_retention_index(
    tgt$summary$apex_time,
    standards = alkanes,
    method = "linear"
  )
  expect_equal(ri$retention_index, 1100)

  # Native acquisition bundle round-trip + conformance
  bundle <- file.path(withr::local_tempdir(), "gcms-bundle")
  write_measure_acquisition(run, bundle)
  restored <- read_measure_acquisition(bundle)
  expect_identical(restored, run)
  chk <- check_measure_bundle(bundle)
  expect_true(chk$valid)
  expect_true(chk$has_parser_declaration)
  expect_true(chk$has_ms_metadata)
})

test_that("measure_read_andi_ms rejects NetCDF-4/HDF5, truncated files, and malformed inputs", {
  # HDF5 / NetCDF-4 magic rejected with guidance
  hdf5 <- withr::local_tempfile(fileext = ".cdf")
  writeBin(as.raw(c(0x89, 0x48, 0x44, 0x46, 0x0d, 0x0a, 0x1a, 0x0a)), hdf5)
  expect_error(
    measure_read_andi_ms(hdf5, "s", "i", "c", "st", "src"),
    "NetCDF-4/HDF5"
  )

  # Non-CDF file rejected
  bad <- withr::local_tempfile(fileext = ".cdf")
  writeBin(charToRaw("NOT_A_NETCDF_FILE"), bad)
  expect_error(
    measure_read_andi_ms(bad, "s", "i", "c", "st", "src"),
    "NetCDF-3 magic"
  )

  # Truncated CDF rejected cleanly
  raw_ok <- readBin(
    gcms_example(),
    what = "raw",
    n = file.info(gcms_example())$size
  )
  trunc <- withr::local_tempfile(fileext = ".cdf")
  writeBin(raw_ok[1:120], trunc)
  expect_error(
    measure_read_andi_ms(trunc, "s", "i", "c", "st", "src"),
    "Truncated"
  )

  # URL rejected
  expect_error(
    measure_read_andi_ms(
      "https://example.org/run.cdf",
      "s",
      "i",
      "c",
      "st",
      "src"
    ),
    "local"
  )
})
