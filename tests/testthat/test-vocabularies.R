# ==============================================================================
# Vocabulary Annotation Tests (#231)
# ==============================================================================

local_vocab_registry <- function(env = parent.frame()) {
  snapshot <- .measure_vocab_registry$vocabularies
  withr::defer(
    {
      .measure_vocab_registry$vocabularies <- snapshot
    },
    envir = env
  )
}

vocab_sample_record <- function() {
  measure_record(
    samples = tibble::tibble(sample_id = "s1"),
    injections = tibble::tibble(injection_id = "inj1", sample_id = "s1"),
    channels = tibble::tibble(channel_id = "ir", channel_name = "FTIR"),
    curves = tibble::tibble(
      curve_id = "c1",
      injection_id = "inj1",
      channel_id = "ir",
      source_id = "src1",
      axis_name = "wavenumber",
      axis_unit = "1/cm",
      value_name = "absorbance",
      value_unit = "AU",
      .measures = list(new_measure_tbl(c(1700, 1740, 1780), c(0.1, 0.6, 0.1)))
    ),
    sources = tibble::tibble(
      source_id = "src1",
      source_name = "demo.jdx",
      source_sha256 = paste(rep("a", 64), collapse = "")
    )
  )
}

test_that("measure_vocabularies() lists curated core and pack vocabularies", {
  vocabs <- measure_vocabularies()
  expect_s3_class(vocabs, "tbl_df")
  expect_named(
    vocabs,
    c(
      "vocabulary",
      "name",
      "license",
      "default_version",
      "id_pattern",
      "owner",
      "url",
      "description"
    )
  )
  expect_true(all(
    c("chmo", "qudt", "ucum", "afo", "prov", "psi-ms", "nmrcv", "local") %in%
      vocabs$vocabulary
  ))
  expect_identical(vocabs$owner[vocabs$vocabulary == "ucum"], "core")
  expect_identical(vocabs$owner[vocabs$vocabulary == "psi-ms"], "pack")
})

test_that("register_measure_vocabulary() supports idempotent pack registration", {
  local_vocab_registry()
  register_measure_vocabulary(
    vocabulary = "obi",
    name = "Ontology for Biomedical Investigations",
    license = "CC BY 4.0",
    default_version = "2024-07-01",
    id_pattern = "^OBI:[0-9]{7}$",
    owner = "pack:measure.bio",
    description = "Assay and specimen terms"
  )
  register_measure_vocabulary(
    vocabulary = "obi",
    name = "Ontology for Biomedical Investigations",
    license = "CC BY 4.0",
    default_version = "2025-01-01",
    id_pattern = "^OBI:[0-9]{7}$",
    owner = "pack:measure.bio"
  )

  vocabs <- measure_vocabularies()
  obi_rows <- vocabs[vocabs$vocabulary == "obi", ]
  expect_identical(nrow(obi_rows), 1L)
  expect_identical(obi_rows$default_version, "2025-01-01")

  term <- measure_term("obi", "OBI:0000070", label = "assay")
  expect_true(is_measure_term(term))
  expect_identical(term$vocabulary_version, "2025-01-01")
})

test_that("measure_term() validates vocabularies and identifier patterns strictly", {
  expect_true(is_measure_term(measure_term("chmo", "CHMO:0000630")))
  expect_true(is_measure_term(measure_term("qudt", "quantitykind:Wavenumber")))
  expect_true(is_measure_term(measure_term("qudt", "unit:PER-CentiM")))
  expect_true(is_measure_term(measure_term("ucum", "cm-1")))
  expect_true(is_measure_term(measure_term("ucum", "{AU}")))
  expect_true(is_measure_term(measure_term("afo", "AFR_0001122")))
  expect_true(is_measure_term(measure_term("prov", "prov:Activity")))
  expect_true(is_measure_term(measure_term("psi-ms", "MS:1000127")))
  expect_true(is_measure_term(measure_term("nmrcv", "NMR:1000001")))
  expect_true(is_measure_term(measure_term("local", "local:band-area.v1")))

  expect_output(
    print(measure_term("ucum", "cm-1", label = "reciprocal centimeter")),
    "<measure_term> \\[ucum@2\\.1\\] cm-1 \\(reciprocal centimeter\\)"
  )

  expect_error(
    measure_term("unknown-vocab", "X:1"),
    "Unknown vocabulary"
  )
  expect_error(
    measure_term("chmo", "CHMO:123"),
    "Malformed identifier"
  )
  expect_error(
    measure_term("qudt", "Wavenumber"),
    "Malformed identifier"
  )
  expect_error(
    measure_term("ucum", "cm -1"),
    "Malformed identifier"
  )
  expect_error(
    measure_term("ucum", "{AU"),
    "balanced braces"
  )
  expect_error(
    measure_term("psi-ms", "MS:12345"),
    "Malformed identifier"
  )
  expect_error(
    measure_term("local", "not-prefixed"),
    "Malformed identifier"
  )
  expect_error(
    measure_term("chmo", "CHMO:0000630", vocabulary_version = "  "),
    "empty or blank"
  )
})

test_that("measure_role_vocabulary_map() covers all core sample roles with valid terms", {
  role_map <- measure_role_vocabulary_map()
  expect_s3_class(role_map, "tbl_df")
  expect_setequal(
    role_map$role,
    c("blank", "standard", "qc", "reference", "sample")
  )
  for (i in seq_len(nrow(role_map))) {
    term <- measure_term(
      vocabulary = role_map$vocabulary[[i]],
      term_id = role_map$term_id[[i]],
      vocabulary_version = role_map$vocabulary_version[[i]],
      label = role_map$label[[i]]
    )
    expect_true(is_measure_term(term))
  }
})

test_that("measure_annotate() validates references, rejects duplicates, and preserves unannotated records", {
  rec <- vocab_sample_record()
  expect_identical(nrow(measure_annotations(rec)), 0L)
  expect_null(attr(rec, "measure_annotations", exact = TRUE))

  annotated <- rec |>
    measure_annotate(
      target_type = "record",
      element = "technique",
      term = measure_term("chmo", "CHMO:0000630", label = "FTIR"),
      declared_by = "analyst"
    ) |>
    measure_annotate(
      target_type = "sample",
      target_id = "s1",
      element = "sample_role",
      vocabulary = "afo",
      term_id = "AFR_0001119",
      label = "sample role",
      declared_by = "analyst"
    )

  ann <- measure_annotations(annotated)
  expect_true(is_measure_annotations(ann))
  expect_identical(nrow(ann), 2L)
  expect_output(print(annotated), "Annotations: 2")

  # Duplicate rejected
  expect_error(
    measure_annotate(
      annotated,
      target_type = "record",
      element = "technique",
      vocabulary = "chmo",
      term_id = "CHMO:0000630",
      declared_by = "analyst"
    ),
    "Duplicate annotation"
  )

  # Unknown entity reference rejected
  expect_error(
    measure_annotate(
      rec,
      target_type = "sample",
      target_id = "does-not-exist",
      element = "sample_role",
      vocabulary = "afo",
      term_id = "AFR_0001119",
      declared_by = "analyst"
    ),
    "unknown sample"
  )

  # Acquisition-only target type rejected on scalar measure_record
  expect_error(
    measure_annotate(
      rec,
      target_type = "scan",
      target_id = "scan-1",
      element = "scan_property",
      vocabulary = "psi-ms",
      term_id = "MS:1000127",
      declared_by = "analyst"
    ),
    "not valid on a"
  )

  # Clearing annotations restores unannotated state identically
  cleared <- measure_annotate(annotated, replace = TRUE)
  expect_identical(cleared, rec)
})

test_that("scalar measure_record bundle roundtrip preserves annotations and rejects invalid sidecars", {
  rec <- vocab_sample_record() |>
    measure_annotate(
      target_type = "record",
      element = "technique",
      term = measure_term("chmo", "CHMO:0000630", label = "FTIR spectroscopy"),
      declared_by = "analyst"
    ) |>
    measure_annotate(
      target_type = "curve",
      target_id = "c1",
      element = "axis_unit",
      term = measure_term("ucum", "cm-1", label = "reciprocal centimeter"),
      declared_by = "analyst",
      note = "Declared from spectrometer header"
    )

  tmp <- withr::local_tempdir()
  for (delim in c(",", "\t")) {
    ext <- if (identical(delim, ",")) "csv" else "tsv"
    bundle <- file.path(tmp, paste0("annotated-", ext))
    write_measure_record(rec, bundle, delim = delim)

    expect_true(file.exists(file.path(bundle, paste0("annotations.", ext))))
    expect_true(file.exists(file.path(bundle, "annotations-manifest.dcf")))

    # Primary manifest.dcf retains exact v1 fields for older readers
    core_manifest <- read.dcf(file.path(bundle, "manifest.dcf"))
    expect_identical(ncol(core_manifest), 21L)

    restored <- read_measure_record(bundle)
    expect_identical(restored, rec)
    expect_identical(measure_annotations(restored), measure_annotations(rec))
  }

  # Unknown vocabulary mutated onto record is rejected on write (never dropped)
  bad_rec <- rec
  attr(bad_rec, "measure_annotations")$vocabulary[[1L]] <- "nonexistent"
  expect_error(
    write_measure_record(bad_rec, file.path(tmp, "bad-vocab")),
    "Unknown vocabulary"
  )

  # Malformed identifier mutated onto record is rejected on write
  bad_id_rec <- rec
  attr(bad_id_rec, "measure_annotations")$term_id[[1L]] <- "CHMO:bad"
  expect_error(
    write_measure_record(bad_id_rec, file.path(tmp, "bad-id")),
    "Malformed identifier"
  )

  # Tampered annotations hash rejected on read
  tampered <- file.path(tmp, "tampered")
  write_measure_record(rec, tampered, delim = ",")
  con <- file(file.path(tampered, "annotations.csv"), open = "ab")
  writeBin(charToRaw("\n"), con)
  close(con)
  expect_error(read_measure_record(tampered), "hash")

  # Missing annotations-manifest.dcf rejected on read
  missing_manifest <- file.path(tmp, "missing-manifest")
  write_measure_record(rec, missing_manifest, delim = ",")
  unlink(file.path(missing_manifest, "annotations-manifest.dcf"))
  expect_error(
    read_measure_record(missing_manifest),
    "annotations-manifest.dcf"
  )

  # Missing annotations.csv rejected on read
  missing_payload <- file.path(tmp, "missing-payload")
  write_measure_record(rec, missing_payload, delim = ",")
  unlink(file.path(missing_payload, "annotations.csv"))
  expect_error(read_measure_record(missing_payload), "annotations.csv")

  # max_bytes includes annotations sidecar bytes
  sized <- file.path(tmp, "sized")
  write_measure_record(rec, sized, delim = ",")
  all_files <- list.files(sized, full.names = TRUE)
  total_bytes <- sum(file.info(all_files)$size)
  expect_identical(read_measure_record(sized, max_bytes = total_bytes), rec)
  expect_error(
    read_measure_record(sized, max_bytes = total_bytes - 1L),
    "max_bytes"
  )
})

test_that("nD measurements (tbl and list) preserve vocabulary annotations across bundle roundtrips", {
  nd_tbl <- new_measure_nd_tbl(
    location_1 = c(1, 2, 3),
    location_2 = c(254, 280, 310),
    value = c(0.1, 0.5, 0.2),
    dim_names = c("time", "wavelength"),
    dim_units = c("min", "nm")
  ) |>
    measure_annotate(
      target_type = "record",
      element = "technique",
      term = measure_term("chmo", "CHMO:0001009", label = "HPLC-DAD"),
      declared_by = "analyst"
    ) |>
    measure_annotate(
      target_type = "axis",
      target_id = "wavelength",
      element = "axis_unit",
      term = measure_term("ucum", "nm", label = "nanometer"),
      declared_by = "analyst"
    )

  tmp <- withr::local_tempdir()
  bundle_tbl <- file.path(tmp, "nd-tbl-bundle")
  write_measure_nd(nd_tbl, bundle_tbl, delim = "\t")
  restored_tbl <- read_measure_nd(bundle_tbl)
  expect_identical(
    measure_annotations(restored_tbl),
    measure_annotations(nd_tbl)
  )
  expect_true(.nd_io_fidelity_equal(restored_tbl, nd_tbl))

  # List root with annotations
  nd_plain <- new_measure_nd_tbl(
    location_1 = c(1, 2),
    location_2 = c(254, 280),
    value = c(0.1, 0.2),
    dim_names = c("time", "wavelength"),
    dim_units = c("min", "nm")
  )
  nd_list <- new_measure_nd_list(list(run1 = nd_plain)) |>
    measure_annotate(
      target_type = "record",
      element = "technique",
      term = measure_term("chmo", "CHMO:0001009", label = "HPLC-DAD"),
      declared_by = "analyst"
    )
  bundle_list <- file.path(tmp, "nd-list-bundle")
  write_measure_nd(nd_list, bundle_list, delim = ",")
  restored_list <- read_measure_nd(bundle_list)
  expect_identical(
    measure_annotations(restored_list),
    measure_annotations(nd_list)
  )
  expect_true(.nd_io_fidelity_equal(restored_list, nd_list))
})

test_that("measure_acquisition preserves vocabulary annotations and lifts embedded record annotations", {
  rec <- vocab_sample_record() |>
    measure_annotate(
      target_type = "record",
      element = "technique",
      term = measure_term("chmo", "CHMO:0000524", label = "LC-MS"),
      declared_by = "analyst"
    )

  acq <- measure_acquisition(
    rec,
    streams = tibble::tibble(
      stream_id = "ms-1",
      injection_id = "inj1",
      channel_id = "ir",
      kind = "ms",
      time_unit = "s",
      mz_unit = "m/z"
    ),
    scans = tibble::tibble(
      scan_id = "scan-1",
      stream_id = "ms-1",
      scan_index = 1L,
      scan_status = "acquired",
      retention_time = 1.5,
      polarity = "positive",
      ms_level = 1L,
      spectrum_type = "centroid",
      .measures = list(new_measure_tbl(c(100, 150), c(1000, 2500)))
    )
  ) |>
    measure_annotate(
      target_type = "scan",
      target_id = "scan-1",
      element = "scan_property",
      term = measure_term("psi-ms", "MS:1000127", label = "centroid spectrum"),
      declared_by = "pack:measure.ms"
    ) |>
    measure_annotate(
      target_type = "scan",
      target_id = "scan-1",
      element = "scan_property",
      term = measure_term("psi-ms", "MS:1000130", label = "positive scan"),
      declared_by = "pack:measure.ms"
    )

  expect_identical(nrow(measure_annotations(acq)), 3L)
  expect_output(print(acq), "Annotations: 3")

  bundle <- file.path(withr::local_tempdir(), "acq-annotated")
  write_measure_acquisition(acq, bundle, delim = ",")
  restored <- read_measure_acquisition(bundle)
  expect_identical(restored, acq)
  expect_identical(measure_annotations(restored), measure_annotations(acq))
})

test_that("end-to-end infrared spectrum (SBO.jdx) annotates technique, axes, units, and reported band", {
  sbo_path <- system.file(
    "extdata",
    "SBO.jdx",
    package = "measure",
    mustWork = TRUE
  )
  record <- measure_read_jcamp(
    sbo_path,
    sample_id = "sbo-original",
    injection_id = "ftir-2016-11-22",
    channel_id = "ir",
    curve_id = "sbo-ftir",
    source_id = "SBO.jdx"
  )

  annotated <- record |>
    measure_annotate(
      target_type = "record",
      element = "technique",
      term = measure_term(
        "chmo",
        "CHMO:0000630",
        vocabulary_version = "2024-06-01",
        label = "Fourier transform infrared spectroscopy"
      ),
      declared_by = "analyst"
    ) |>
    measure_annotate(
      target_type = "sample",
      target_id = "sbo-original",
      element = "sample_role",
      term = measure_term(
        "afo",
        "AFR_0001119",
        vocabulary_version = "2024-09",
        label = "sample role"
      ),
      declared_by = "analyst"
    ) |>
    measure_annotate(
      target_type = "curve",
      target_id = "sbo-ftir",
      element = "axis_quantity_kind",
      term = measure_term(
        "qudt",
        "quantitykind:Wavenumber",
        vocabulary_version = "2.1.40",
        label = "Wavenumber"
      ),
      declared_by = "importer:measure_read_jcamp"
    ) |>
    measure_annotate(
      target_type = "curve",
      target_id = "sbo-ftir",
      element = "axis_unit",
      term = measure_term(
        "ucum",
        "cm-1",
        vocabulary_version = "2.1",
        label = "reciprocal centimeter"
      ),
      declared_by = "importer:measure_read_jcamp"
    ) |>
    measure_annotate(
      target_type = "curve",
      target_id = "sbo-ftir",
      element = "value_quantity_kind",
      term = measure_term(
        "qudt",
        "quantitykind:Transmittance",
        vocabulary_version = "2.1.40",
        label = "Transmittance"
      ),
      declared_by = "importer:measure_read_jcamp"
    ) |>
    measure_annotate(
      target_type = "curve",
      target_id = "sbo-ftir",
      element = "value_unit",
      term = measure_term(
        "ucum",
        "1",
        vocabulary_version = "2.1",
        label = "unity"
      ),
      declared_by = "importer:measure_read_jcamp"
    )

  bundle <- file.path(withr::local_tempdir(), "sbo-ir-bundle")
  write_measure_record(annotated, bundle, delim = ",")
  restored <- read_measure_record(bundle)

  expect_identical(restored, annotated)
  expect_identical(
    measure_annotations(restored),
    measure_annotations(annotated)
  )

  # Carry restored record through the IR absorbance band workflow (#202)
  sample_tbl <- tibble::tibble(
    sample_id = restored$samples$sample_id,
    spectrum = restored$curves$.measures
  )
  processed <- recipes::recipe(~., data = sample_tbl) |>
    recipes::update_role(sample_id, new_role = "id") |>
    step_measure_absorbance(measures = "spectrum") |>
    recipes::prep() |>
    recipes::bake(new_data = NULL)

  spec <- processed$spectrum[[1L]]
  trace <- spec[spec$location >= 1710 & spec$location <= 1775, ]
  trace <- trace[order(trace$location), ]
  baseline <- stats::approx(
    range(trace$location),
    c(trace$value[[1L]], trace$value[[nrow(trace)]]),
    trace$location
  )$y
  corrected <- new_measure_tbl(trace$location, trace$value - baseline)
  integrator <- recipes::recipe(
    ~.,
    data = tibble::tibble(signal = new_measure_list(list(corrected)))
  ) |>
    step_measure_integrals(
      regions = list(band = c(1710, 1775)),
      measures = "signal",
      prefix = "area_"
    ) |>
    recipes::prep()
  area <- recipes::bake(integrator, new_data = NULL)$area_band[[1L]]
  expect_equal(area, 5.651018156303961, tolerance = 1e-12)
  processed$area_band <- area

  # Annotate the processed measure_results object with reported band semantics
  res <- measure_results(
    processed,
    measures = "spectrum",
    id_cols = c("sample_id", "area_band")
  ) |>
    measure_annotate(
      target_type = "result",
      target_id = "area_band",
      element = "quantity_kind",
      term = measure_term(
        "local",
        "local:endpoint-baseline-band-area",
        vocabulary_version = "local",
        label = "Absorbance area above straight endpoint baseline",
        note = "Integrated across observed endpoints within 1710-1775 cm-1"
      ),
      declared_by = "analyst"
    ) |>
    measure_annotate(
      target_type = "result",
      target_id = "area_band",
      element = "unit",
      term = measure_term(
        "ucum",
        "cm-1",
        vocabulary_version = "2.1",
        label = "reciprocal centimeter"
      ),
      declared_by = "analyst"
    ) |>
    measure_annotate(
      target_type = "processing",
      element = "processing_step",
      term = measure_term(
        "prov",
        "prov:Activity",
        vocabulary_version = "2013-04-30",
        label = "Activity"
      ),
      declared_by = "analyst",
      note = "step_measure_absorbance -> endpoint baseline -> step_measure_integrals"
    )

  res_ann <- measure_annotations(res)
  expect_identical(nrow(res_ann), 3L)
  expect_true("local:endpoint-baseline-band-area" %in% res_ann$term_id)
  expect_true("area_band" %in% names(res$data))
})

test_that("trailing newlines, empty/invalid acquisition tables, and dangling targets are rejected", {
  # Trailing newlines are rejected in both vocabulary registration and built-in term IDs
  expect_error(
    register_measure_vocabulary(
      vocabulary = "obi\n",
      name = "Bad",
      license = "CC0",
      default_version = "1",
      id_pattern = "\\AOBI:[0-9]{7}\\z"
    ),
    "lowercase letters"
  )
  expect_error(
    measure_term("chmo", "CHMO:0000630\n"),
    "Malformed identifier"
  )
  expect_error(
    measure_term("ucum", "cm-1\n"),
    "Malformed identifier|whitespace"
  )

  # Invalid zero-row annotation table on record is rejected before lifting in measure_acquisition
  rec <- measure_record(
    samples = tibble::tibble(sample_id = "s1"),
    injections = tibble::tibble(injection_id = "i1", sample_id = "s1"),
    channels = tibble::tibble(channel_id = "c1"),
    curves = tibble::tibble(
      curve_id = "k1",
      injection_id = "i1",
      channel_id = "c1",
      .measures = list(new_measure_tbl(1:3, c(1, 2, 1)))
    )
  )
  attr(rec, "measure_annotations") <- tibble::tibble(wrong = character())
  expect_error(measure_acquisition(rec), "unknown column")
  attr(rec, "measure_annotations") <- tibble::tibble(target_type = character())
  expect_error(measure_acquisition(rec), "missing required column")

  # Dangling axis/value references on measure_acquisition (including deleted curve) are rejected
  rec_ok <- measure_record(
    samples = tibble::tibble(sample_id = "s1"),
    injections = tibble::tibble(injection_id = "i1", sample_id = "s1"),
    channels = tibble::tibble(channel_id = "c1"),
    curves = tibble::tibble(
      curve_id = "k1",
      injection_id = "i1",
      channel_id = "c1",
      .measures = list(new_measure_tbl(1:3, c(1, 2, 1)))
    )
  )
  acq <- measure_acquisition(rec_ok)
  expect_error(
    measure_annotate(
      acq,
      target_type = "axis",
      target_id = "missing-curve",
      element = "axis_unit",
      term = measure_term("ucum", "min"),
      declared_by = "tester"
    ),
    "unknown curve/stream/array"
  )
  expect_no_error(
    measure_annotate(
      acq,
      target_type = "value",
      target_id = "k1",
      element = "value_unit",
      term = measure_term("ucum", "mAU"),
      declared_by = "tester"
    )
  )

  # measure_nd_tbl & measure_nd_list reject unsupported target types and missing axes
  nd_tbl <- new_measure_nd_tbl(
    location_1 = c(1, 1, 2, 2),
    location_2 = c(10, 20, 10, 20),
    value = c(1, 2, 3, 4),
    dim_names = c("time", "wavelength"),
    dim_units = c("min", "nm")
  )
  nd_list <- new_measure_nd_list(list(nd_tbl))
  nd_empty <- nd_list[0L]

  expect_error(
    measure_annotate(
      nd_tbl,
      target_type = "scan",
      target_id = "scan-1",
      element = "custom",
      term = measure_term("local", "local:test"),
      declared_by = "tester"
    ),
    "not valid on a"
  )
  expect_error(
    measure_annotate(
      nd_list,
      target_type = "axis",
      target_id = "nonexistent_axis",
      element = "axis_unit",
      term = measure_term("ucum", "nm"),
      declared_by = "tester"
    ),
    "unknown nD axis"
  )
  expect_error(
    measure_annotate(
      nd_empty,
      target_type = "axis",
      target_id = "nonexistent_axis",
      element = "axis_unit",
      term = measure_term("ucum", "nm"),
      declared_by = "tester"
    ),
    "unknown nD axis"
  )
  expect_no_error(
    measure_annotate(
      nd_empty,
      target_type = "axis",
      target_id = "axis_2",
      element = "axis_unit",
      term = measure_term("ucum", "nm"),
      declared_by = "tester"
    )
  )
  nd_named_empty <- vctrs::new_list_of(
    list(),
    ptype = nd_tbl[0L, ],
    class = c("measure_nd_list", "measure_list")
  )
  expect_no_error(
    measure_annotate(
      nd_named_empty,
      target_type = "axis",
      target_id = "wavelength",
      element = "axis_unit",
      term = measure_term("ucum", "nm"),
      declared_by = "tester"
    )
  )

  # measure_results validates target_type and retained result IDs while preserving missing target_id
  tbl_df <- tibble::tibble(
    sample_id = "s1",
    signal = new_measure_list(list(new_measure_tbl(1:3, c(1, 2, 1)))),
    peak_area = 2.0
  )
  res <- measure_results(
    tbl_df,
    measures = "signal",
    id_cols = c("sample_id", "peak_area")
  )
  expect_error(
    measure_annotate(
      res,
      target_type = "scan",
      target_id = "scan-1",
      element = "custom",
      term = measure_term("local", "local:test"),
      declared_by = "tester"
    ),
    "not valid on a"
  )
  expect_error(
    measure_annotate(
      res,
      target_type = "result",
      target_id = "absent_result",
      element = "quantity_kind",
      term = measure_term("local", "local:test"),
      declared_by = "tester"
    ),
    "unknown result"
  )
  expect_no_error(
    measure_annotate(
      res,
      target_type = "result",
      target_id = NA_character_,
      element = "quantity_kind",
      term = measure_term("local", "local:whole-result"),
      declared_by = "tester"
    )
  )
})

test_that("measure_list preserves custom extension attributes across subsetting", {
  df <- tibble::tibble(
    sample_id = c("a", "b"),
    sig = new_measure_list(list(
      new_measure_tbl(1:3, c(1, 2, 1)),
      new_measure_tbl(1:3, c(2, 4, 2))
    ))
  )
  attr(df$sig, "sec_concentration_unit") <- "mg/mL"
  reordered <- df[c(2L, 1L), ]
  expect_identical(
    attr(reordered$sig, "sec_concentration_unit", exact = TRUE),
    "mg/mL"
  )
  expect_identical(
    attr(df$sig[2:1], "sec_concentration_unit", exact = TRUE),
    "mg/mL"
  )

  nd_ann <- new_measure_nd_list(list(
    new_measure_nd_tbl(
      location_1 = c(1, 2),
      location_2 = c(250, 280),
      value = c(0.1, 0.2)
    ),
    new_measure_nd_tbl(
      location_1 = c(1, 2),
      location_2 = c(250, 280),
      value = c(0.3, 0.4)
    )
  )) |>
    measure_annotate(
      target_type = "record",
      element = "technique",
      term = measure_term(
        "chmo",
        "CHMO:0000630",
        label = "fluorescence spectroscopy"
      ),
      declared_by = "analyst"
    )
  expect_identical(measure_annotations(nd_ann[1L]), measure_annotations(nd_ann))
  expect_identical(measure_annotations(nd_ann[0L]), measure_annotations(nd_ann))

  # measure_nd_tbl reconstruction preserves annotations; named axis on empty slice normalizes
  nd_named_tbl <- new_measure_nd_tbl(
    location_1 = c(1, 2),
    location_2 = c(250, 280),
    value = c(0.1, 0.2),
    dim_names = c("time", "wavelength"),
    dim_units = c("min", "nm")
  ) |>
    measure_annotate(
      target_type = "axis",
      target_id = "wavelength",
      element = "unit",
      term = measure_term("ucum", "nm", label = "nanometer"),
      declared_by = "analyst"
    )
  nd_filtered <- dplyr::filter(nd_named_tbl, location_1 == 1)
  expect_identical(
    measure_annotations(nd_filtered),
    measure_annotations(nd_named_tbl)
  )

  nd_named_list <- new_measure_nd_list(list(nd_named_tbl)) |>
    measure_annotate(
      target_type = "axis",
      target_id = "wavelength",
      element = "unit",
      term = measure_term("ucum", "nm", label = "nanometer"),
      declared_by = "analyst"
    )
  empty_named <- nd_named_list[0L]
  expect_identical(measure_annotations(empty_named)$target_id, "axis_2")
  empty_dir <- file.path(withr::local_tempdir(), "empty-nd-ann")
  write_measure_nd(empty_named, empty_dir)
  expect_identical(
    measure_annotations(read_measure_nd(empty_dir))$target_id,
    "axis_2"
  )

  # Empty subset deduplicates collisions between named axis and axis_<i> aliases
  nd_both <- nd_named_list |>
    measure_annotate(
      target_type = "axis",
      target_id = "axis_2",
      element = "unit",
      term = measure_term("ucum", "nm", label = "nanometer"),
      declared_by = "analyst"
    )
  expect_identical(nrow(measure_annotations(nd_both)), 2L)
  expect_identical(nrow(measure_annotations(nd_both[0L])), 1L)
  expect_identical(measure_annotations(nd_both[0L])$target_id, "axis_2")
})

test_that("measure_results validates nD axis references across all column members", {
  nd1 <- new_measure_nd_tbl(
    location_1 = c(1, 2),
    location_2 = c(250, 280),
    value = c(0.1, 0.2),
    dim_names = c("time", "wavelength"),
    dim_units = c("min", "nm")
  )
  nd2 <- new_measure_nd_tbl(
    location_1 = c(1, 2),
    location_2 = c(100, 200),
    value = c(10, 20),
    dim_names = c("time", "mz"),
    dim_units = c("min", "m/z")
  )
  res_df <- tibble::tibble(
    sample_id = c("s1", "s2"),
    spec = new_measure_nd_list(list(nd1, nd2))
  )
  res <- measure_results(res_df, measures = "spec", id_cols = "sample_id")

  expect_error(
    measure_annotate(
      res,
      target_type = "axis",
      target_id = "wavelength",
      element = "unit",
      term = measure_term("ucum", "nm", label = "nanometer"),
      declared_by = "analyst"
    ),
    "unknown axis"
  )

  res_ok <- res |>
    measure_annotate(
      target_type = "axis",
      target_id = "time",
      element = "unit",
      term = measure_term("ucum", "min", label = "minute"),
      declared_by = "analyst"
    ) |>
    measure_annotate(
      target_type = "axis",
      target_id = "axis_2",
      element = "unit",
      term = measure_term("ucum", "1", label = "second axis"),
      declared_by = "analyst"
    )
  expect_identical(nrow(measure_annotations(res_ok)), 2L)
})
