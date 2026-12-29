mzml_example <- function() {
  system.file(
    "extdata",
    "centroid-ms1.mzML",
    package = "measure",
    mustWork = TRUE
  )
}

mzml_ms2_example <- function() {
  system.file(
    "extdata",
    "lc-ms2-mixed.mzML",
    package = "measure",
    mustWork = TRUE
  )
}

read_ms1 <- function(path, ...) {
  measure_read_mzml(path, "mixture", "inj", "detector", "ms1", "input", ...)
}

test_that("the reader checks the schema digest before parsing any XSD", {
  skip_if_not_installed("xml2")
  path <- mzml_example()
  expect_false(any(grepl("XSD", measure_parser(read_ms1(path))$assumptions)))
  expect_error(read_ms1(path, schema = path), "SHA-256")
  expect_error(
    read_ms1(path, schema = "https://example.org/schema.xsd"),
    "local"
  )
})

test_that("the pinned XSD and the centroid_ms1 profile check different properties", {
  skip_if_not_installed("xml2")
  schema <- Sys.getenv("MEASURE_MZML_XSD")
  skip_if(!nzchar(schema), "An offline mzML 1.1.0 XSD is needed")
  path <- mzml_example()
  run <- read_ms1(path, schema = schema)
  digest <- digest::digest(file = schema, algo = "sha256")
  expect_true(any(grepl(digest, measure_parser(run)$assumptions, fixed = TRUE)))
  expect_identical(run$scans, read_ms1(path)$scans)

  xml <- readLines(path)
  bad <- withr::local_tempfile(fileext = ".mzML")
  writeLines(sub('softwareRef="generator"', 'softwareRef="absent"', xml), bad)
  expect_identical(read_ms1(bad)$scans, run$scans)
  expect_error(read_ms1(bad, schema = schema), "mzML 1.1.0 schema")

  writeLines(sub("MS:1000127", "MS:1000128", xml), bad)
  expect_error(
    read_ms1(bad, schema = schema, profile = "centroid_ms1"),
    "centroid spectrum"
  )
  # General profile keeps the profile scan raw and refuses centroid tracing
  prof_run <- read_ms1(bad, schema = schema, profile = "general")
  expect_identical(prof_run$scans$spectrum_type[[1L]], "profile")
  expect_error(
    measure_ms_trace(prof_run, "ms1", "positive", 1L),
    "centroid"
  )

  # Indexed mzML inner document validates against the same pinned XSD
  idx_run <- read_ms1(mzml_ms2_example(), schema = schema)
  expect_identical(nrow(idx_run$scans), 4L)
})

test_that("mzML centroids retain ordering and provenance through native exchange", {
  skip_if_not_installed("xml2")
  path <- mzml_example()
  run <- read_ms1(path)
  expect_null(measure_get_ms_metadata(run))
  expect_identical(run$scans$source_scan_id, paste0("scan=", 11:15))
  expect_identical(run$scans$scan_index, 1:5)
  expect_identical(run$scans$retention_time, c(0, 1, 2, 4, 5))
  expect_identical(run$streams$time_unit, "s")
  expect_identical(run$streams$value_unit, "counts")
  expect_identical(run$scans$.measures[[3]]$location, c(100, 120, 100))
  expect_identical(run$scans$.source_rows[[3]], 4:6)
  sha <- digest::digest(file = path, algo = "sha256")
  expect_identical(run$record$sources$source_sha256, sha)
  expect_identical(measure_parser(run)$source_digests$source_sha256, sha)
  expect_identical(measure_parser(run)$parser_name, "measure_read_mzml")

  bundle <- file.path(withr::local_tempdir(), "bundle")
  write_measure_acquisition(run, bundle)
  copy <- read_measure_acquisition(bundle)
  expect_identical(measure_parser(copy), measure_parser(run))
  expect_identical(copy$scans, run$scans)
  tic <- measure_ms_trace(copy, "ms1", "positive", 1)
  xic <- measure_ms_trace(copy, "ms1", "positive", 1, c(100, 100))
  expect_identical(tic$value, c(3, 7, 13, 5, 3))
  expect_identical(xic$value, c(0, 4, 10, 2, 0))
  expect_identical(xic$.point_indices[[3]], c(1L, 3L))
  expect_identical(xic$saturation_unknown, c(FALSE, TRUE, TRUE, TRUE, FALSE))
  expect_identical(attr(xic, "processing")$source_sha256, sha)
})

test_that("mzML rejects mixed modes, invalid declarations and malformed files", {
  skip_if_not_installed("xml2")
  path <- withr::local_tempfile(fileext = ".mzML")
  original <- paste(readLines(mzml_example()), collapse = "\n")
  replace_first <- function(before, after, profile = "centroid_ms1") {
    edited <- sub(before, after, original, fixed = TRUE)
    expect_false(identical(edited, original))
    writeLines(edited, path)
    read_ms1(path, profile = profile)
  }
  expect_snapshot(error = TRUE, replace_first("MS:1000130", "MS:1000129"))
  expect_snapshot(error = TRUE, replace_first("UO:0000010", "UO:0000031"))
  expect_snapshot(error = TRUE, replace_first("MS:1000511", "MS:1000128"))
  expect_snapshot(error = TRUE, replace_first('value="1"', 'value="2"'))
  expect_snapshot(error = TRUE, replace_first('index="0"', 'index="1"'))
  expect_snapshot(error = TRUE, replace_first("scan=12", "scan=11"))
  expect_snapshot(error = TRUE, replace_first('count="5"', 'count="4"'))
  expect_snapshot(error = TRUE, replace_first('value="0"', 'value="NaN"'))
  expect_snapshot(
    error = TRUE,
    replace_first("<scan>", '<scan><referenceableParamGroupRef ref="missing"/>')
  )
  expect_snapshot(
    error = TRUE,
    replace_first("<mzML ", "<!DOCTYPE mzML><mzML ")
  )
  expect_snapshot(
    error = TRUE,
    replace_first('version="1.1.0"', 'version="1.0.0"')
  )
})

test_that("general mzML profile reads indexedmzML, param groups, mixed polarity, profile scans, MS2 precursors, and instrument context", {
  skip_if_not_installed("xml2")
  path <- mzml_ms2_example()

  # Strict centroid_ms1 rejects indexedmzML
  expect_error(
    read_ms1(path, profile = "centroid_ms1"),
    "unindexed mzML"
  )

  run <- read_ms1(path)
  expect_identical(run$scans$scan_id, paste0("scan=", 1:4))
  expect_identical(run$scans$ms_level, c(1L, 2L, 1L, 1L))
  expect_identical(
    run$scans$polarity,
    c("positive", "positive", "negative", "positive")
  )
  expect_identical(
    run$scans$spectrum_type,
    c("centroid", "centroid", "centroid", "profile")
  )
  expect_identical(run$scans$retention_time, c(10, 10.5, 11, 12))
  expect_identical(run$scans$.measures[[1L]]$location, c(200, 415.211))
  expect_identical(run$scans$.measures[[1L]]$value, c(64, 4000))
  expect_identical(run$scans$.measures[[2L]]$location, c(120, 250))
  expect_identical(run$scans$.measures[[2L]]$value, c(400, 512))
  expect_identical(run$scans$.measures[[3L]]$location, 299.1)
  expect_identical(run$scans$.measures[[3L]]$value, 288)
  expect_identical(run$scans$.measures[[4L]]$location, c(99.9, 100, 100.1))
  expect_identical(run$scans$.measures[[4L]]$value, c(1, 10, 1))
  expect_identical(run$scans$.source_rows[[4L]], 6:8)

  meta <- measure_get_ms_metadata(run)
  expect_true(is_measure_ms_metadata(meta))
  expect_identical(meta$stream_context$stream_id, "ms1")
  expect_identical(meta$stream_context$ionization_mode, "esi")
  expect_identical(meta$stream_context$instrument_model, "micrOTOF-Q")
  expect_identical(meta$stream_context$analyzer, "quadrupole")

  expect_identical(nrow(meta$precursors), 1L)
  expect_identical(meta$precursors$scan_id, "scan=2")
  expect_identical(meta$precursors$precursor_scan_id, "scan=1")
  expect_identical(meta$precursors$selected_ion_mz, 415.211)
  expect_identical(meta$precursors$selected_ion_intensity, 4000)
  expect_identical(meta$precursors$selected_ion_charge, 1L)
  expect_identical(meta$precursors$isolation_target_mz, 415.2)
  expect_identical(meta$precursors$isolation_lower_offset, 0.5)
  expect_identical(meta$precursors$isolation_upper_offset, 0.5)
  expect_identical(
    meta$precursors$activation_method,
    "collision-induced dissociation"
  )
  expect_identical(meta$precursors$collision_energy, 20)
  expect_identical(meta$precursors$collision_energy_unit, "eV")

  parser <- measure_parser(run)
  expect_identical(parser$source_format, "indexedmzML 1.1.0")
  expect_true(any(grepl("Chromatogram list", parser$omitted_fields)))
  expect_true(any(grepl("Indexed mzML wrapper", parser$assumptions)))

  # Centroid traces work on centroid subsets and reject the profile scan
  neg_tic <- measure_ms_trace(run, "ms1", "negative", 1L)
  expect_identical(neg_tic$value, 288)
  ms2_tic <- measure_ms_trace(run, "ms1", "positive", 2L)
  expect_identical(ms2_tic$value, 912)
  expect_error(measure_ms_trace(run, "ms1", "positive", 1L), "centroid")

  # Native bundle round-trip preserves MS metadata sidecar and passes conformance
  bundle <- file.path(withr::local_tempdir(), "ms2-bundle")
  write_measure_acquisition(run, bundle)
  restored <- read_measure_acquisition(bundle)
  expect_identical(restored, run)
  chk <- check_measure_bundle(bundle)
  expect_true(chk$valid)
  expect_true(chk$has_ms_metadata)
})

test_that("general mzML handles broadband zero selected ion, missing polarity/representation, and rejects chromatogram-only or unknown param groups", {
  skip_if_not_installed("xml2")
  path <- withr::local_tempfile(fileext = ".mzML")
  original <- paste(readLines(mzml_ms2_example()), collapse = "\n")

  # Broadband zero selected ion m/z -> NA_real_ + parser assumption
  broadband <- sub(
    'name="selected ion m/z" value="415.211"',
    'name="selected ion m/z" value="0"',
    original,
    fixed = TRUE
  )
  writeLines(broadband, path)
  bb_run <- read_ms1(path)
  expect_true(is.na(measure_get_ms_metadata(bb_run)$precursors$selected_ion_mz))
  expect_true(any(grepl(
    "selected ion m/z = 0",
    measure_parser(bb_run)$assumptions
  )))

  # Unknown referenceableParamGroupRef is rejected
  bad_ref <- sub(
    'ref="mz_f64_raw"',
    'ref="no_such_group"',
    original,
    fixed = TRUE
  )
  writeLines(bad_ref, path)
  expect_error(read_ms1(path), "Unknown mzML referenceableParamGroupRef")

  # Chromatogram-only mzML (no spectrumList) gives an actionable error
  no_spec <- sub(
    "<spectrumList[\\s\\S]*?</spectrumList>",
    "",
    original,
    perl = TRUE
  )
  writeLines(no_spec, path)
  expect_error(read_ms1(path), "Chromatogram-only")
})

test_that("normalized collision energy (MS:1000138) is preserved with a normalized unit", {
  skip_if_not_installed("xml2")
  path <- withr::local_tempfile(fileext = ".mzML")
  original <- paste(readLines(mzml_ms2_example()), collapse = "\n")

  # Unitless MS:1000138 fallback
  nce_unitless <- sub(
    '<cvParam cvRef="MS" accession="MS:1000045" name="collision energy" value="20" unitCvRef="UO" unitAccession="UO:0000266" unitName="electronvolt"/>',
    '<cvParam cvRef="MS" accession="MS:1000138" name="normalized collision energy" value="30"/>',
    original,
    fixed = TRUE
  )
  writeLines(nce_unitless, path)
  run_nce <- read_ms1(path)
  prec <- measure_get_ms_metadata(run_nce)$precursors
  expect_identical(prec$collision_energy, 30)
  expect_identical(prec$collision_energy_unit, "normalized")

  # Percent-annotated MS:1000138 fallback
  nce_pct <- sub(
    '<cvParam cvRef="MS" accession="MS:1000045" name="collision energy" value="20" unitCvRef="UO" unitAccession="UO:0000266" unitName="electronvolt"/>',
    '<cvParam cvRef="MS" accession="MS:1000138" name="normalized collision energy" value="28" unitCvRef="UO" unitAccession="UO:0000187" unitName="percent"/>',
    original,
    fixed = TRUE
  )
  writeLines(nce_pct, path)
  prec_pct <- measure_get_ms_metadata(read_ms1(path))$precursors
  expect_identical(prec_pct$collision_energy, 28)
  expect_identical(prec_pct$collision_energy_unit, "normalized (%)")
})

test_that("scan instrumentConfigurationRef overrides and conflicts are respected for stream context", {
  skip_if_not_installed("xml2")
  path <- withr::local_tempfile(fileext = ".mzML")
  original <- paste(readLines(mzml_ms2_example()), collapse = "\n")

  two_configs <- sub(
    '<instrumentConfigurationList count="1">',
    '<instrumentConfigurationList count="2">',
    original,
    fixed = TRUE
  )
  second_cfg <- paste0(
    '</instrumentConfiguration>\n',
    '      <instrumentConfiguration id="orbi">\n',
    '        <cvParam cvRef="MS" accession="MS:1001911" name="Q Exactive"/>\n',
    '        <componentList count="3">\n',
    '          <source order="1">\n',
    '            <cvParam cvRef="MS" accession="MS:1000073" name="electrospray ionization"/>\n',
    '          </source>\n',
    '          <analyzer order="2">\n',
    '            <cvParam cvRef="MS" accession="MS:1000484" name="orbitrap"/>\n',
    '          </analyzer>\n',
    '          <detector order="3">\n',
    '            <cvParam cvRef="MS" accession="MS:1000624" name="inductive detector"/>\n',
    '          </detector>\n',
    '        </componentList>\n',
    '      </instrumentConfiguration>'
  )
  two_configs <- sub(
    "</instrumentConfiguration>",
    second_cfg,
    two_configs,
    fixed = TRUE
  )

  # 1. All scans override run default to "orbi" -> stream context uses "orbi"
  all_orbi <- gsub(
    "<scan>",
    '<scan instrumentConfigurationRef="orbi">',
    two_configs,
    fixed = TRUE
  )
  writeLines(all_orbi, path)
  run_orbi <- read_ms1(path)
  ctx_orbi <- measure_get_ms_metadata(run_orbi)$stream_context
  expect_identical(ctx_orbi$ionization_mode, "esi")
  expect_identical(ctx_orbi$instrument_model, "Q Exactive")
  expect_identical(ctx_orbi$analyzer, "orbitrap")

  # 2. Only first scan overrides to "orbi" while others use default "qtof" ->
  # shared ionization_mode is kept; conflicting model & analyzer stay NA and noted
  mixed_cfg <- sub(
    "<scan>",
    '<scan instrumentConfigurationRef="orbi">',
    two_configs,
    fixed = TRUE
  )
  writeLines(mixed_cfg, path)
  run_mixed <- read_ms1(path)
  ctx_mixed <- measure_get_ms_metadata(run_mixed)$stream_context
  expect_identical(ctx_mixed$ionization_mode, "esi")
  expect_true(is.na(ctx_mixed$instrument_model))
  expect_true(is.na(ctx_mixed$analyzer))
  expect_true(any(grepl(
    "Conflicting scan instrumentConfigurationRef",
    measure_parser(run_mixed)$omitted_fields
  )))
})

test_that("mzML preserves binary64 scan times and rejects underflow", {
  skip_if_not_installed("xml2")
  xml <- readLines(mzml_example())
  path <- withr::local_tempfile(fileext = ".mzML")
  times <- function(values) {
    rows <- grep('name="scan start time"', xml, fixed = TRUE)
    for (i in seq_along(values)) {
      xml[rows[i]] <- sub(
        'value="[^"]+"',
        paste0('value="', values[i], '"'),
        xml[rows[i]]
      )
    }
    writeLines(xml, path)
    read_ms1(path)$scans$retention_time
  }

  # Two start times from MM8 scans 166 and 172, with 17-digit equivalents.
  expect_identical(
    times(c(
      "0.93355",
      "0.93354999999999999",
      "0.967217",
      "0.96721699999999999",
      "+.5e1"
    )),
    c(0.93355, 0.93355, 0.967217, 0.967217, 5)
  )
  expect_error(times("1e-999"), "underflows to zero")
  expect_error(times("1e999"), "finite")
  expect_error(times("-1"), "nonnegative")
})

test_that("a negative-polarity run keeps minute coordinates and empty spectra", {
  skip_if_not_installed("xml2")
  path <- withr::local_tempfile(fileext = ".mzML")
  xml <- paste(readLines(mzml_example()), collapse = "\n")
  xml <- gsub("MS:1000130", "MS:1000129", xml, fixed = TRUE)
  xml <- gsub("positive scan", "negative scan", xml, fixed = TRUE)
  xml <- gsub("UO:0000010", "UO:0000031", xml, fixed = TRUE)
  xml <- gsub('unitName="second"', 'unitName="minute"', xml, fixed = TRUE)
  xml <- sub(
    'defaultArrayLength="1"',
    'defaultArrayLength="0"',
    xml,
    fixed = TRUE
  )
  xml <- sub('encodedLength="12"', 'encodedLength="0"', xml, fixed = TRUE)
  xml <- sub("<binary>[^<]+</binary>", "<binary/>", xml)
  xml <- sub('encodedLength="16"', 'encodedLength="12"', xml, fixed = TRUE)
  xml <- sub("<binary>[^<]+</binary>", "<binary>eJwDAAAAAAE=</binary>", xml)
  writeLines(xml, path)
  run <- read_ms1(path)
  expect_identical(run$streams$time_unit, "min")
  expect_identical(run$scans$.source_rows[[2]], 1:2)
  tic <- measure_ms_trace(run, "ms1", "negative", 1)
  expect_identical(tic$status[[1]], "empty_scan")
  expect_identical(tic$retention_time, c(0, 1, 2, 4, 5))
})
