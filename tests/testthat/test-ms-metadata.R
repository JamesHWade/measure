ms_meta_fixture_acquisition <- function() {
  record <- measure_record(
    samples = tibble::tibble(sample_id = "mix-1"),
    injections = tibble::tibble(injection_id = "inj-1", sample_id = "mix-1"),
    channels = tibble::tibble(
      channel_id = c("dad", "ms"),
      channel_name = c("DAD", "MS")
    ),
    sources = tibble::tibble(
      source_id = "src-1",
      source_name = "paired-run.mzML"
    )
  )
  streams <- tibble::tibble(
    stream_id = c("dad-1", "ms-1"),
    injection_id = "inj-1",
    channel_id = c("dad", "ms"),
    kind = c("nd", "ms"),
    source_id = "src-1",
    time_unit = c(NA_character_, "min"),
    mz_unit = c(NA_character_, "m/z"),
    value_name = c("absorbance", "intensity"),
    value_unit = c("mAU", "counts")
  )
  scans <- tibble::tibble(
    scan_id = c("scan=1", "scan=2"),
    stream_id = "ms-1",
    scan_index = 1:2,
    scan_status = "acquired",
    retention_time = c(1.0, 1.05),
    polarity = "positive",
    ms_level = 1:2,
    spectrum_type = "centroid",
    source_scan_id = c("scan=1", "scan=2"),
    .measures = list(
      new_measure_tbl(c(200.1, 415.211), c(500, 12000)),
      new_measure_tbl(c(120.05, 250.12), c(3200, 4800))
    )
  )
  arrays <- tibble::tibble(
    array_id = "dad-arr-1",
    stream_id = "dad-1",
    .measures = list(
      new_measure_nd_tbl(
        location_1 = c(1.0, 1.0, 1.1, 1.1),
        location_2 = c(210, 280, 210, 280),
        value = c(0.12, 0.45, 0.15, 0.50),
        dim_names = c("retention_time", "wavelength"),
        dim_units = c("min", "nm")
      )
    )
  )
  measure_acquisition(record, streams, scans, arrays)
}

test_that("measure_ms_metadata constructs, validates, prints, and tidies paired DAD/MS and MS/MS metadata", {
  acq <- ms_meta_fixture_acquisition()
  expect_null(measure_get_ms_metadata(acq))

  meta <- measure_ms_metadata(
    stream_context = tibble::tibble(
      stream_id = c("dad-1", "ms-1"),
      technique = c("lc-dad", "lc-ms"),
      ionization_mode = c(NA_character_, "esi"),
      mass_resolution_mode = c(NA_character_, "high_resolution"),
      detector_offset = c(0, 0.08),
      detector_offset_unit = c("min", "min"),
      instrument_model = c("DAD-1260", "micrOTOF-Q"),
      analyzer = c(NA_character_, "quadrupole-tof"),
      method_id = c("grad-v1", "grad-v1")
    ),
    precursors = tibble::tibble(
      scan_id = "scan=2",
      precursor_scan_id = "scan=1",
      selected_ion_mz = 415.211,
      selected_ion_intensity = 12000,
      selected_ion_charge = 1L,
      isolation_target_mz = 415.2,
      isolation_lower_offset = 0.5,
      isolation_upper_offset = 0.5,
      activation_method = "CID",
      collision_energy = 20,
      collision_energy_unit = "eV"
    )
  )

  expect_true(is_measure_ms_metadata(meta))
  expect_invisible(validate_measure_ms_metadata(meta, target = acq))
  expect_output(print(meta), "<measure_ms_metadata>")
  expect_identical(
    generics::tidy(meta, "stream_context"),
    meta$stream_context
  )
  expect_identical(generics::tidy(meta, "precursors"), meta$precursors)
  expect_identical(meta$precursors$precursor_index, 1L)

  linked <- measure_set_ms_metadata(acq, meta)
  expect_identical(measure_get_ms_metadata(linked), meta)
  expect_output(print(linked), "MS metadata: 2 streams, 1 precursor")
  expect_invisible(validate_measure_acquisition(linked))

  cleared <- measure_set_ms_metadata(linked, NULL)
  expect_null(measure_get_ms_metadata(cleared))
  empty_cleared <- measure_set_ms_metadata(linked, measure_ms_metadata())
  expect_null(measure_get_ms_metadata(empty_cleared))
})

test_that("measure_ms_metadata enforces unit pairing, numeric bounds, uniqueness, and foreign keys", {
  acq <- ms_meta_fixture_acquisition()

  expect_error(
    measure_ms_metadata(
      stream_context = tibble::tibble(
        stream_id = "ms-1",
        detector_offset = 0.08
      )
    ),
    "detector_offset_unit"
  )
  expect_error(
    measure_ms_metadata(
      stream_context = tibble::tibble(
        stream_id = "ms-1",
        ionization_energy = 70
      )
    ),
    "ionization_energy_unit"
  )
  expect_error(
    measure_ms_metadata(
      stream_context = tibble::tibble(
        stream_id = "ms-1",
        mass_resolution_mode = "ultra"
      )
    ),
    "mass_resolution_mode"
  )
  expect_error(
    measure_ms_metadata(
      precursors = tibble::tibble(
        scan_id = "scan=2",
        collision_energy = 25
      )
    ),
    "collision_energy_unit"
  )
  expect_error(
    measure_ms_metadata(
      precursors = tibble::tibble(
        scan_id = "scan=2",
        selected_ion_mz = 0
      )
    ),
    "strictly positive"
  )
  expect_error(
    measure_ms_metadata(
      precursors = tibble::tibble(
        scan_id = c("scan=2", "scan=2"),
        selected_ion_mz = c(200, 300)
      )
    ),
    "precursor_index"
  )
  expect_error(
    measure_ms_metadata(
      precursors = tibble::tibble(
        scan_id = c("scan=2", "scan=2"),
        precursor_index = c(1L, 1L),
        selected_ion_mz = c(200, 300)
      )
    ),
    "unique"
  )

  bad_stream <- measure_ms_metadata(
    stream_context = tibble::tibble(stream_id = "missing-stream")
  )
  expect_error(
    measure_set_ms_metadata(acq, bad_stream),
    "unknown stream"
  )

  bad_scan <- measure_ms_metadata(
    precursors = tibble::tibble(scan_id = "scan=999", selected_ion_mz = 200)
  )
  expect_error(
    measure_set_ms_metadata(acq, bad_scan),
    "unknown scan"
  )

  # Windowed MS2 subsets can preserve an opaque precursor_scan_id not in scans
  windowed_meta <- measure_ms_metadata(
    precursors = tibble::tibble(
      scan_id = "scan=2",
      precursor_scan_id = "scan=0-outside-window",
      selected_ion_mz = 415.211
    )
  )
  expect_no_error(measure_set_ms_metadata(acq, windowed_meta))
})

test_that("measure_ms_metadata roundtrips through CSV and TSV native bundles without altering unattached v1 bundles", {
  acq <- ms_meta_fixture_acquisition()

  # Unattached acquisition writes zero sidecar files
  plain_dir <- file.path(withr::local_tempdir(), "plain")
  write_measure_acquisition(acq, plain_dir, delim = ",")
  expect_false(file.exists(file.path(plain_dir, "ms-metadata-manifest.dcf")))
  expect_false(file.exists(file.path(plain_dir, "ms_stream_context.csv")))
  expect_false(file.exists(file.path(plain_dir, "ms_precursors.csv")))

  # Attached metadata round-trips identically in both CSV and TSV
  meta <- measure_ms_metadata(
    stream_context = tibble::tibble(
      stream_id = c("dad-1", "ms-1"),
      technique = c("lc-dad", "gc-ms"),
      ionization_mode = c(NA_character_, "ei"),
      ionization_energy = c(NA_real_, 70),
      ionization_energy_unit = c(NA_character_, "eV"),
      mass_resolution_mode = c(NA_character_, "nominal"),
      detector_offset = c(-0.0, 0.125),
      detector_offset_unit = c("min", "min"),
      instrument_model = c(NA_character_, "5977B"),
      analyzer = c(NA_character_, "quadrupole"),
      method_id = c("m1", "m1")
    ),
    precursors = tibble::tibble(
      scan_id = c("scan=2", "scan=2"),
      precursor_index = 1:2,
      precursor_scan_id = c("scan=1", NA_character_),
      selected_ion_mz = c(415.21100000000001, 416.214),
      selected_ion_intensity = c(12000, 0),
      selected_ion_charge = c(1L, 2L),
      isolation_target_mz = c(415.2, 416.2),
      isolation_lower_offset = c(0.5, 0),
      isolation_upper_offset = c(0.5, 1.0),
      activation_method = c("CID", "HCD"),
      collision_energy = c(20, 35.5),
      collision_energy_unit = c("eV", "%")
    )
  )
  linked <- measure_set_ms_metadata(acq, meta)

  for (delim in c(",", "\t")) {
    ext <- if (identical(delim, ",")) "csv" else "tsv"
    bundle <- file.path(withr::local_tempdir(), paste0("bundle-", ext))
    write_measure_acquisition(linked, bundle, delim = delim)
    expect_true(file.exists(file.path(bundle, "ms-metadata-manifest.dcf")))
    expect_true(file.exists(file.path(
      bundle,
      paste0("ms_stream_context.", ext)
    )))
    expect_true(file.exists(file.path(bundle, paste0("ms_precursors.", ext))))

    restored <- read_measure_acquisition(bundle)
    expect_identical(restored, linked)
    expect_identical(measure_get_ms_metadata(restored), meta)

    chk <- check_measure_bundle(bundle)
    expect_true(chk$valid)
    expect_true(chk$has_ms_metadata)
  }

  # Sidecar round-trip succeeds regardless of attachment order with parser declaration
  decl <- measure_parser_declaration(
    parser_name = "test-parser",
    parser_version = "0.1.0",
    source_format = "synthetic",
    profile = "measure-acquisition"
  )
  meta_first <- measure_set_parser(linked, decl)
  order_dir <- file.path(withr::local_tempdir(), "order-test")
  write_measure_acquisition(meta_first, order_dir)
  order_restored <- read_measure_acquisition(order_dir)
  expect_identical(measure_get_ms_metadata(order_restored), meta)
  expect_identical(measure_parser(order_restored), decl)
})

test_that("corrupt, partial, or misplaced MS metadata sidecars are rejected by reader and conformance checker", {
  acq <- ms_meta_fixture_acquisition()
  meta <- measure_ms_metadata(
    stream_context = tibble::tibble(
      stream_id = "ms-1",
      ionization_mode = "esi"
    )
  )
  linked <- measure_set_ms_metadata(acq, meta)

  # 1. Missing payload table with manifest present
  missing_tbl <- file.path(withr::local_tempdir(), "missing-tbl")
  write_measure_acquisition(linked, missing_tbl)
  unlink(file.path(missing_tbl, "ms_precursors.csv"))
  expect_error(read_measure_acquisition(missing_tbl), "without matching")
  chk <- check_measure_bundle(missing_tbl)
  expect_false(chk$valid)

  # 2. Orphan payload table without manifest
  orphan_tbl <- file.path(withr::local_tempdir(), "orphan-tbl")
  write_measure_acquisition(linked, orphan_tbl)
  unlink(file.path(orphan_tbl, "ms-metadata-manifest.dcf"))
  expect_error(
    read_measure_acquisition(orphan_tbl),
    "ms-metadata-manifest.dcf"
  )
  chk <- check_measure_bundle(orphan_tbl)
  expect_false(chk$valid)

  # 3. Payload hash mismatch
  bad_hash <- file.path(withr::local_tempdir(), "bad-hash")
  write_measure_acquisition(linked, bad_hash)
  p <- file.path(bad_hash, "ms_stream_context.csv")
  txt <- readLines(p)
  writeLines(sub("esi", "apci", txt, fixed = TRUE), p)
  expect_error(read_measure_acquisition(bad_hash), "hash")
  chk <- check_measure_bundle(bad_hash)
  expect_false(chk$valid)
  expect_true("ms_metadata_hash_mismatch" %in% chk$violations$rule)

  # 4. Sidecar placed in a scalar record bundle is rejected by check_measure_bundle()
  rec_dir <- file.path(withr::local_tempdir(), "scalar-rec")
  write_measure_record(acq$record, rec_dir)
  for (f in c(
    "ms-metadata-manifest.dcf",
    "ms_stream_context.csv",
    "ms_precursors.csv"
  )) {
    file.copy(file.path(bad_hash, f), file.path(rec_dir, f))
  }
  chk_rec <- check_measure_bundle(rec_dir)
  expect_false(chk_rec$valid)
  expect_true("ms_metadata_unsupported_profile" %in% chk_rec$violations$rule)
})
