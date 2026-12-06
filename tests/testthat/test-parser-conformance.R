# ==============================================================================
# External Parser Declaration & Bundle Conformance Tests (#232)
# ==============================================================================

test_that("measure_parser_declaration() validates fields, terms, digests, and profile versions", {
  sha <- paste(rep("b", 64), collapse = "")
  decl <- measure_parser_declaration(
    parser_name = "lab-ftir-parser",
    parser_version = "2.1.0",
    source_format = measure_term(
      "local",
      "local:vendor-ftir-bin",
      label = "Vendor FTIR Binary"
    ),
    instrument_family = measure_term(
      "chmo",
      "CHMO:0000630",
      label = "Fourier transform infrared spectroscopy"
    ),
    profile = "measure-record",
    source_digests = c("src-1" = sha),
    omitted_fields = c("operator", "serial_no"),
    assumptions = c("Used nominal 4 cm-1 resolution"),
    declared_at = "2026-12-05T12:00:00Z"
  )

  expect_true(is_measure_parser_declaration(decl))
  expect_identical(decl$parser_name, "lab-ftir-parser")
  expect_identical(decl$source_format_term$term_id, "local:vendor-ftir-bin")
  expect_identical(decl$instrument_family_term$term_id, "CHMO:0000630")
  expect_identical(nrow(decl$source_digests), 1L)
  expect_output(print(decl), "lab-ftir-parser 2\\.1\\.0")

  flat <- generics::tidy(decl)
  expect_s3_class(flat, "tbl_df")
  expect_named(flat, c("field", "key", "value"))
  expect_true("parser_name" %in% flat$field)
  expect_true("source_digest" %in% flat$field)

  expect_error(
    measure_parser_declaration("p", "1.0", "csv", profile_version = "99"),
    "Unsupported"
  )
  expect_error(
    measure_parser_declaration(
      "p",
      "1.0",
      "csv",
      source_digests = c("s1" = "not-sha")
    ),
    "64-character lowercase hexadecimal"
  )
  expect_error(
    measure_parser_declaration(" ", "1.0", "csv"),
    "empty or blank"
  )
})

test_that("parser declarations roundtrip across scalar, nD, and acquisition bundles", {
  sha <- paste(rep("c", 64), collapse = "")
  rec <- measure_record(
    samples = tibble::tibble(sample_id = "s1"),
    injections = tibble::tibble(injection_id = "inj1", sample_id = "s1"),
    channels = tibble::tibble(channel_id = "uv", channel_name = "UV"),
    curves = tibble::tibble(
      curve_id = "c1",
      injection_id = "inj1",
      channel_id = "uv",
      source_id = "src1",
      .measures = list(new_measure_tbl(c(1, 2), c(0.1, 0.2)))
    ),
    sources = tibble::tibble(
      source_id = "src1",
      source_name = "raw.dat",
      source_sha256 = sha
    )
  )

  # Profile mismatch rejected
  expect_error(
    measure_set_parser(
      rec,
      measure_parser_declaration("p", "1.0", "fmt", profile = "measure-nd")
    ),
    "does not match"
  )

  # Digest mismatch against record$sources rejected
  expect_error(
    measure_set_parser(
      rec,
      measure_parser_declaration(
        "p",
        "1.0",
        "fmt",
        profile = "measure-record",
        source_digests = c("src1" = paste(rep("d", 64), collapse = ""))
      )
    ),
    "does not match"
  )

  decl_scalar <- measure_parser_declaration(
    parser_name = "my-lc-parser",
    parser_version = "0.5.0",
    source_format = measure_term("local", "local:lc-raw", label = "LC raw"),
    instrument_family = "LC Family Z",
    profile = "measure-record",
    source_digests = c("src1" = sha),
    omitted_fields = c("tray_temp"),
    assumptions = c("Baseline not subtracted")
  )
  rec_with_parser <- measure_set_parser(rec, decl_scalar)
  expect_output(print(rec_with_parser), "Parser: my-lc-parser 0\\.5\\.0")

  tmp <- withr::local_tempdir()
  for (delim in c(",", "\t")) {
    ext <- if (identical(delim, ",")) "csv" else "tsv"
    bundle <- file.path(tmp, paste0("scalar-", ext))
    write_measure_record(rec_with_parser, bundle, delim = delim)
    restored <- read_measure_record(bundle)
    expect_identical(restored, rec_with_parser)
    expect_identical(measure_parser(restored), decl_scalar)
    chk <- check_measure_bundle(bundle, require_parser = TRUE)
    expect_true(chk$valid)
    expect_true(chk$has_parser_declaration)
    expect_identical(nrow(chk$violations), 0L)
  }

  # nD roundtrip
  nd_obj <- new_measure_nd_tbl(
    location_1 = c(1, 2),
    location_2 = c(254, 280),
    value = c(0.1, 0.4),
    dim_names = c("time", "wavelength"),
    dim_units = c("min", "nm")
  ) |>
    measure_set_parser(
      measure_parser_declaration(
        parser_name = "my-dad-parser",
        parser_version = "0.1.0",
        source_format = "DAD matrix",
        profile = "measure-nd"
      )
    )
  nd_bundle <- file.path(tmp, "nd-with-parser")
  write_measure_nd(nd_obj, nd_bundle, delim = ",")
  nd_restored <- read_measure_nd(nd_bundle)
  expect_true(.nd_io_fidelity_equal(nd_restored, nd_obj))
  expect_identical(measure_parser(nd_restored)$parser_name, "my-dad-parser")
  expect_true(check_measure_bundle(nd_bundle, require_parser = TRUE)$valid)

  # Acquisition roundtrip
  acq <- measure_acquisition(
    rec,
    streams = tibble::tibble(
      stream_id = "ms-1",
      injection_id = "inj1",
      channel_id = "uv",
      kind = "ms",
      time_unit = "s",
      mz_unit = "m/z"
    ),
    scans = tibble::tibble(
      scan_id = "scan-1",
      stream_id = "ms-1",
      scan_index = 1L,
      scan_status = "acquired",
      retention_time = 5.0,
      polarity = "positive",
      ms_level = 1L,
      spectrum_type = "centroid",
      .measures = list(new_measure_tbl(c(100, 200), c(10, 20)))
    )
  ) |>
    measure_set_parser(
      measure_parser_declaration(
        parser_name = "my-ms-parser",
        parser_version = "1.0.0",
        source_format = "MS binary",
        profile = "measure-acquisition",
        source_digests = c("src1" = sha)
      )
    )
  acq_bundle <- file.path(tmp, "acq-with-parser")
  write_measure_acquisition(acq, acq_bundle, delim = "\t")
  acq_restored <- read_measure_acquisition(acq_bundle)
  expect_identical(acq_restored, acq)
  expect_true(check_measure_bundle(acq_bundle, require_parser = TRUE)$valid)
})

test_that("reference conformance fixtures validate as expected and invalid fixtures name their rules", {
  fixture_root <- system.file("extdata", "conformance", package = "measure")
  if (!nzchar(fixture_root)) {
    fixture_root <- testthat::test_path(
      "..",
      "..",
      "inst",
      "extdata",
      "conformance"
    )
  }
  expect_true(dir.exists(fixture_root))

  for (valid_name in c("valid-scalar", "valid-nd", "valid-acquisition")) {
    chk <- check_measure_bundle(
      file.path(fixture_root, valid_name),
      require_parser = TRUE
    )
    expect_true(is_measure_bundle_check(chk))
    expect_true(chk$valid)
    expect_true(chk$has_parser_declaration)
    expect_identical(nrow(chk$violations), 0L)
    expect_identical(summary(chk)$n_errors, 0L)
  }

  invalid_expectations <- list(
    "invalid-bad-hash" = list(
      rule = "payload_hash_mismatch",
      require_parser = FALSE
    ),
    "invalid-unsupported-version" = list(
      rule = "unsupported_profile_version",
      require_parser = FALSE
    ),
    "invalid-bad-columns" = list(
      rule = "unexpected_columns",
      require_parser = FALSE
    ),
    "invalid-orphan-fk" = list(
      rule = "foreign_key_violation",
      require_parser = FALSE
    ),
    "invalid-missing-parser" = list(
      rule = "missing_parser_declaration",
      require_parser = TRUE
    ),
    "invalid-bad-annotation" = list(
      rule = "invalid_annotations",
      require_parser = FALSE
    )
  )

  for (name in names(invalid_expectations)) {
    spec <- invalid_expectations[[name]]
    chk <- check_measure_bundle(
      file.path(fixture_root, name),
      require_parser = spec$require_parser
    )
    expect_false(chk$valid)
    expect_true(spec$rule %in% chk$violations$rule)
    expect_output(print(chk), "FAIL")
    expect_s3_class(generics::tidy(chk), "tbl_df")
  }
})

test_that("zero-R Python producer bundle passes conformance check, reads intact, and carries parser provenance into measure_results()", {
  python <- Sys.which("python3")
  skip_if(!nzchar(python), "python3 is not available")

  producer <- testthat::test_path(
    "..",
    "..",
    "tools",
    "parser-conformance",
    "produce_scalar_bundle.py"
  )
  skip_if(
    !file.exists(producer),
    "Python reference producer script not present in source checkout"
  )

  bundle <- file.path(withr::local_tempdir(), "python-produced-bundle")
  status <- system2(python, c(producer, bundle))
  expect_identical(status, 0L)

  # 1. Conformance check passes with require_parser = TRUE
  chk <- check_measure_bundle(bundle, require_parser = TRUE)
  expect_true(chk$valid)
  expect_identical(chk$profile, "measure-record")
  expect_true(chk$has_annotations)
  expect_true(chk$has_parser_declaration)
  expect_identical(chk$parser$parser_name, "python-stdlib-demo-parser")
  expect_identical(chk$parser$parser_version, "1.2.3")

  # 2. read_measure_record() preserves parser declaration and annotations intact
  rec <- read_measure_record(bundle)
  parser <- measure_parser(rec)
  expect_true(is_measure_parser_declaration(parser))
  expect_identical(parser$parser_name, "python-stdlib-demo-parser")
  expect_identical(parser$parser_version, "1.2.3")
  expect_identical(
    parser$source_format_term$term_id,
    "local:vendor-ftir-ascii-v1"
  )
  expect_identical(
    parser$omitted_fields,
    c("instrument_serial_number", "bench_temperature_c")
  )
  expect_identical(nrow(measure_annotations(rec)), 2L)

  # 3. Processing through recipes + measure_results() preserves parser provenance
  df <- tibble::tibble(
    sample_id = rec$samples$sample_id,
    spectrum = rec$curves$.measures
  )
  baked <- recipes::recipe(~., data = df) |>
    recipes::update_role(sample_id, new_role = "id") |>
    step_measure_normalize_max(measures = "spectrum") |>
    recipes::prep() |>
    recipes::bake(new_data = NULL)

  res <- measure_results(
    baked,
    measures = "spectrum",
    id_cols = "sample_id",
    source_record = rec
  )
  expect_identical(measure_parser(res), parser)
  expect_identical(res$provenance$parser$parser_version, "1.2.3")
  expect_identical(res$provenance$sources, rec$sources)
  expect_output(print(res), "Parser: python-stdlib-demo-parser 1\\.2\\.3")

  sections <- measure_report_sections(res)
  expect_true("Parser provenance" %in% names(sections))
  expect_true(any(
    sections[["Parser provenance"]]$field == "parser_version" &
      sections[["Parser provenance"]]$value == "1.2.3"
  ))
})

test_that("CLI checker script exits 0 on valid bundle and 1 on invalid bundle", {
  script <- measure_bundle_checker_script()
  expect_true(file.exists(script))
  expect_no_error(parse(file = script))

  # Subprocess Rscript requires measure to be installed in a library on .libPaths()
  installed_libs <- .libPaths()[file.exists(file.path(
    .libPaths(),
    "measure",
    "Meta",
    "package.rds"
  ))]
  skip_if(
    length(installed_libs) == 0L,
    "measure is not installed in a library on .libPaths()"
  )

  fixture_root <- system.file("extdata", "conformance", package = "measure")
  rscript <- file.path(R.home("bin"), "Rscript")

  out_valid <- system2(
    rscript,
    c(
      script,
      file.path(fixture_root, "valid-scalar"),
      "--require-parser",
      "--json"
    ),
    stdout = TRUE,
    stderr = TRUE
  )
  expect_null(attr(out_valid, "status"))
  parsed_json <- jsonlite::fromJSON(paste(out_valid, collapse = "\n"))
  expect_true(parsed_json$valid)
  expect_identical(parsed_json$parser$parser_name, "reference-fixture-parser")

  out_invalid <- suppressWarnings(system2(
    rscript,
    c(script, file.path(fixture_root, "invalid-bad-hash"), "--json"),
    stdout = TRUE,
    stderr = TRUE
  ))
  expect_identical(attr(out_invalid, "status"), 1L)
  parsed_bad <- jsonlite::fromJSON(paste(out_invalid, collapse = "\n"))
  expect_false(parsed_bad$valid)
  expect_true("payload_hash_mismatch" %in% parsed_bad$violations$rule)

  # Invalid CLI flags must exit with status 2
  suppressWarnings(
    bad_prof <- system2(
      rscript,
      c(script, file.path(fixture_root, "valid-scalar"), "--profile=unknown"),
      stdout = TRUE,
      stderr = TRUE
    )
  )
  expect_identical(attr(bad_prof, "status"), 2L)

  suppressWarnings(
    bad_mb <- system2(
      rscript,
      c(script, file.path(fixture_root, "valid-scalar"), "--max-bytes=1.5"),
      stdout = TRUE,
      stderr = TRUE
    )
  )
  expect_identical(attr(bad_mb, "status"), 2L)
})

test_that("PR #236 review hardenings: budget pre-check, labels/notes, keys, -0, FK location, and independent sidecars", {
  # 1. Missing labels and term notes roundtrip across scalar & nD bundles identically
  rec <- measure_record(
    samples = tibble::tibble(sample_id = "s1"),
    injections = tibble::tibble(injection_id = "i1", sample_id = "s1"),
    channels = tibble::tibble(channel_id = "c1"),
    curves = tibble::tibble(
      curve_id = "k1",
      injection_id = "i1",
      channel_id = "c1",
      .measures = list(new_measure_tbl(c(1, 2, 3), c(0.1, 0.2, 0.1)))
    )
  )
  unlabeled_decl <- measure_parser_declaration(
    parser_name = "p",
    parser_version = "1.0.0",
    source_format = measure_term("local", "local:raw", note = "fmt note"),
    instrument_family = measure_term("local", "local:ftir", note = "inst note"),
    profile = "measure-record"
  )
  rec_p <- measure_set_parser(rec, unlabeled_decl)
  b_dir <- file.path(withr::local_tempdir(), "unlabeled-notes")
  write_measure_record(rec_p, b_dir, delim = ",")
  restored <- read_measure_record(b_dir)
  expect_identical(
    measure_parser(restored)$source_format_term$label,
    NA_character_
  )
  expect_identical(measure_parser(restored)$source_format_term$note, "fmt note")
  expect_identical(
    measure_parser(restored)$instrument_family_term$label,
    NA_character_
  )
  expect_identical(
    measure_parser(restored)$instrument_family_term$note,
    "inst note"
  )
  expect_identical(measure_parser(restored), unlabeled_decl)

  # 2. Parser table rejects non-empty scalar key or gapped/duplicate indexed keys
  flat <- .parser_to_flat_table(unlabeled_decl)
  bad_scalar_key <- flat
  bad_scalar_key$key[bad_scalar_key$field == "parser_name"] <- "extra"
  expect_error(.parser_from_flat_table(bad_scalar_key), "empty key")

  gapped <- dplyr::bind_rows(
    flat,
    tibble::tibble(field = "assumption", key = "2", value = "gap")
  )
  expect_error(.parser_from_flat_table(gapped), "contiguous")

  # 3. Cumulative max_bytes budget rejects oversized payload before reading
  chk_small <- check_measure_bundle(b_dir, max_bytes = 250L)
  expect_false(chk_small$valid)
  expect_true("max_bytes_exceeded" %in% chk_small$violations$rule)

  # 4. Orphan FK fixture identifies exact table and key (not generic bundle/NA)
  fixture_root <- system.file("extdata", "conformance", package = "measure")
  if (!nzchar(fixture_root)) {
    fixture_root <- testthat::test_path(
      "..",
      "..",
      "inst",
      "extdata",
      "conformance"
    )
  }
  orphan_chk <- check_measure_bundle(file.path(
    fixture_root,
    "invalid-orphan-fk"
  ))
  fk_rows <- orphan_chk$violations[
    orphan_chk$violations$rule == "foreign_key_violation",
  ]
  expect_true(nrow(fk_rows) >= 1L)
  expect_true(all(!is.na(fk_rows$key) & fk_rows$table != "bundle"))

  # Helper to recompute SHA-256 and Rows in manifest after mutating a CSV
  update_manifest_table <- function(
    dir,
    table_title,
    filename,
    manifest_file = "manifest.dcf"
  ) {
    raw <- readBin(
      file.path(dir, filename),
      what = "raw",
      n = file.info(file.path(dir, filename))$size
    )
    sha <- digest::digest(raw, algo = "sha256", serialize = FALSE)
    lines <- strsplit(rawToChar(raw), "\n", fixed = TRUE)[[1L]]
    nrows <- max(0L, length(lines[nzchar(lines)]) - 1L)
    mpath <- file.path(dir, manifest_file)
    mlines <- readLines(mpath, warn = FALSE)
    mlines <- sub(
      paste0("^", table_title, "-Rows:.*$"),
      paste0(table_title, "-Rows: ", nrows),
      mlines
    )
    mlines <- sub(
      paste0("^", table_title, "-SHA256:.*$"),
      paste0(table_title, "-SHA256: ", sha),
      mlines
    )
    writeBin(charToRaw(paste0(paste(mlines, collapse = "\n"), "\n")), mpath)
  }

  # 5. Scalar negative zero in Points$location is rejected even with valid hash
  neg_dir <- file.path(withr::local_tempdir(), "neg-zero")
  dir.create(neg_dir)
  for (f in list.files(b_dir, full.names = TRUE)) {
    file.copy(f, file.path(neg_dir, basename(f)))
  }
  pts <- readLines(file.path(neg_dir, "points.csv"), warn = FALSE)
  pts[[2L]] <- sub(
    "\"k1\",\"1\",\"1\",",
    "\"k1\",\"1\",\"-0\",",
    pts[[2L]],
    fixed = TRUE
  )
  writeBin(
    charToRaw(paste0(paste(pts, collapse = "\n"), "\n")),
    file.path(neg_dir, "points.csv")
  )
  update_manifest_table(neg_dir, "Points", "points.csv")
  neg_chk <- check_measure_bundle(neg_dir)
  expect_false(neg_chk$valid)
  expect_true("negative_zero" %in% neg_chk$violations$rule)

  # 6. Bad primary payload + invalid/missing sidecars report accurate flags and phase errors
  bad_combo <- file.path(withr::local_tempdir(), "bad-combo")
  dir.create(bad_combo)
  for (f in list.files(b_dir, full.names = TRUE)) {
    file.copy(f, file.path(bad_combo, basename(f)))
  }
  # Break primary hash AND break parser term vocabulary -> should classify under Parser, not Annotations
  writeBin(charToRaw("corrupt\n"), file.path(bad_combo, "samples.csv"))
  plines <- readLines(file.path(bad_combo, "parser.csv"), warn = FALSE)
  plines <- sub(
    "\"source_format_vocabulary\",\"\",\"local\"",
    "\"source_format_vocabulary\",\"\",\"badvocab\"",
    plines,
    fixed = TRUE
  )
  plines <- sub(
    "\"source_format_term_id\",\"\",\"local:raw\"",
    "\"source_format_term_id\",\"\",\"BAD:1\"",
    plines,
    fixed = TRUE
  )
  writeBin(
    charToRaw(paste0(paste(plines, collapse = "\n"), "\n")),
    file.path(bad_combo, "parser.csv")
  )
  update_manifest_table(
    bad_combo,
    "Parser",
    "parser.csv",
    manifest_file = "parser-manifest.dcf"
  )
  combo_chk <- check_measure_bundle(bad_combo, require_parser = TRUE)
  expect_false(combo_chk$valid)
  expect_false(combo_chk$has_parser_declaration)
  expect_true("payload_hash_mismatch" %in% combo_chk$violations$rule)
  expect_true("invalid_parser_declaration" %in% combo_chk$violations$rule)
  expect_false("invalid_annotations" %in% combo_chk$violations$rule)

  # 7. Unsupported parser profile_version classifies as unsupported_profile_version
  bad_ver <- file.path(withr::local_tempdir(), "bad-parser-ver")
  dir.create(bad_ver)
  for (f in list.files(b_dir, full.names = TRUE)) {
    file.copy(f, file.path(bad_ver, basename(f)))
  }
  vlines <- readLines(file.path(bad_ver, "parser.csv"), warn = FALSE)
  vlines <- sub(
    "\"profile_version\",\"\",\"1\"",
    "\"profile_version\",\"\",\"99\"",
    vlines,
    fixed = TRUE
  )
  writeBin(
    charToRaw(paste0(paste(vlines, collapse = "\n"), "\n")),
    file.path(bad_ver, "parser.csv")
  )
  update_manifest_table(
    bad_ver,
    "Parser",
    "parser.csv",
    manifest_file = "parser-manifest.dcf"
  )
  ver_chk <- check_measure_bundle(bad_ver)
  expect_false(ver_chk$valid)
  expect_true("unsupported_profile_version" %in% ver_chk$violations$rule)

  # 8. Native measure-nd allows signed zero (-0) and nD subsetting preserves measure_parser
  nd_signed <- new_measure_nd_list(list(
    new_measure_nd_tbl(
      location_1 = c(-0.0, 1.0),
      location_2 = c(250, 280),
      value = c(0.1, 0.2)
    ),
    new_measure_nd_tbl(
      location_1 = c(0.0, 1.0),
      location_2 = c(250, 280),
      value = c(0.3, 0.4)
    )
  ))
  nd_decl <- measure_parser_declaration(
    parser_name = "nd-parser",
    parser_version = "1.0.0",
    source_format = measure_term("local", "local:nd-raw"),
    profile = "measure-nd"
  )
  nd_with_parser <- measure_set_parser(nd_signed, nd_decl)
  expect_identical(measure_parser(nd_with_parser[1L]), nd_decl)
  expect_identical(measure_parser(nd_with_parser[0L]), nd_decl)

  nd_dir <- file.path(withr::local_tempdir(), "nd-signed-zero")
  write_measure_nd(nd_with_parser, nd_dir)
  nd_chk <- check_measure_bundle(nd_dir, require_parser = TRUE)
  expect_true(nd_chk$valid)
})
