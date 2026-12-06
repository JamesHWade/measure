# Generate minimal valid and deliberately invalid reference conformance bundles
# under inst/extdata/conformance/ (#232).

generate_conformance_fixtures <- function(pkg_root = ".") {
  devtools::load_all(pkg_root, quiet = TRUE)
  out_root <- file.path(pkg_root, "inst", "extdata", "conformance")
  if (dir.exists(out_root)) {
    unlink(out_root, recursive = TRUE, force = TRUE)
  }
  dir.create(out_root, recursive = TRUE)

  sha <- paste(rep("a", 64), collapse = "")

  # 1. valid-scalar (with parser declaration + vocabulary annotation)
  scalar_rec <- measure_record(
    samples = tibble::tibble(sample_id = "sample-01"),
    injections = tibble::tibble(
      injection_id = "inj-01",
      sample_id = "sample-01"
    ),
    channels = tibble::tibble(channel_id = "uv", channel_name = "UV 254 nm"),
    curves = tibble::tibble(
      curve_id = "curve-01",
      injection_id = "inj-01",
      channel_id = "uv",
      source_id = "src-01",
      axis_name = "retention time",
      axis_unit = "min",
      value_name = "absorbance",
      value_unit = "mAU",
      .measures = list(new_measure_tbl(c(0, 1, 2), c(0.1, 1.5, 0.2))),
      .source_rows = list(c(1L, 2L, 3L))
    ),
    sources = tibble::tibble(
      source_id = "src-01",
      source_name = "example-run.csv",
      source_sha256 = sha
    )
  ) |>
    measure_annotate(
      target_type = "curve",
      target_id = "curve-01",
      element = "axis_unit",
      term = measure_term(
        "ucum",
        "min",
        vocabulary_version = "2.1",
        label = "minute"
      ),
      declared_by = "parser:reference-fixture/1.0.0"
    ) |>
    measure_set_parser(
      measure_parser_declaration(
        parser_name = "reference-fixture-parser",
        parser_version = "1.0.0",
        source_format = measure_term(
          "local",
          "local:reference-lc-csv",
          label = "Reference LC CSV"
        ),
        instrument_family = "Reference LC System",
        profile = "measure-record",
        source_digests = c("src-01" = sha),
        omitted_fields = c("instrument_serial"),
        assumptions = c("Retained declared retention time in minutes verbatim"),
        declared_at = "2026-12-05T00:00:00Z"
      )
    )
  write_measure_record(
    scalar_rec,
    file.path(out_root, "valid-scalar"),
    delim = ","
  )

  # 2. valid-nd (with parser declaration)
  nd_obj <- new_measure_nd_tbl(
    location_1 = c(1, 2),
    location_2 = c(254, 280),
    value = c(0.2, 0.8),
    dim_names = c("time", "wavelength"),
    dim_units = c("min", "nm")
  ) |>
    measure_set_parser(
      measure_parser_declaration(
        parser_name = "reference-nd-parser",
        parser_version = "1.0.0",
        source_format = "Reference 2D DAD CSV",
        profile = "measure-nd"
      )
    )
  write_measure_nd(nd_obj, file.path(out_root, "valid-nd"), delim = ",")

  # 3. valid-acquisition (with parser declaration)
  acq_ctx <- measure_record(
    samples = tibble::tibble(sample_id = "sample-01"),
    injections = tibble::tibble(
      injection_id = "inj-01",
      sample_id = "sample-01"
    ),
    channels = tibble::tibble(channel_id = "ms", channel_name = "MS1"),
    sources = tibble::tibble(
      source_id = "src-01",
      source_name = "run.mzml",
      source_sha256 = sha
    )
  )
  acq_obj <- measure_acquisition(
    acq_ctx,
    streams = tibble::tibble(
      stream_id = "ms-1",
      injection_id = "inj-01",
      channel_id = "ms",
      kind = "ms",
      source_id = "src-01",
      time_unit = "s",
      mz_unit = "m/z"
    ),
    scans = tibble::tibble(
      scan_id = "scan-1",
      stream_id = "ms-1",
      scan_index = 1L,
      scan_status = "acquired",
      retention_time = 10.5,
      polarity = "positive",
      ms_level = 1L,
      spectrum_type = "centroid",
      .measures = list(new_measure_tbl(c(100.1, 200.2), c(500, 1200)))
    )
  ) |>
    measure_set_parser(
      measure_parser_declaration(
        parser_name = "reference-ms-parser",
        parser_version = "1.0.0",
        source_format = "Reference MS export",
        profile = "measure-acquisition",
        source_digests = c("src-01" = sha)
      )
    )
  write_measure_acquisition(
    acq_obj,
    file.path(out_root, "valid-acquisition"),
    delim = ","
  )

  # 4. invalid-bad-hash: tampered points.csv without updating manifest SHA-256
  bad_hash_dir <- file.path(out_root, "invalid-bad-hash")
  write_measure_record(
    measure_set_parser(scalar_rec, NULL),
    bad_hash_dir,
    delim = ","
  )
  con <- file(file.path(bad_hash_dir, "points.csv"), open = "ab")
  writeBin(charToRaw("\n"), con)
  close(con)

  # 5. invalid-unsupported-version: Version: 99 in manifest.dcf
  bad_ver_dir <- file.path(out_root, "invalid-unsupported-version")
  write_measure_record(
    measure_set_parser(scalar_rec, NULL),
    bad_ver_dir,
    delim = ","
  )
  mpath <- file.path(bad_ver_dir, "manifest.dcf")
  mlines <- readLines(mpath, warn = FALSE)
  mlines <- sub("^Version: 1$", "Version: 99", mlines)
  writeLines(mlines, mpath, useBytes = TRUE)

  # 6. invalid-bad-columns: renamed column in curves.csv with matching hash
  bad_col_dir <- file.path(out_root, "invalid-bad-columns")
  write_measure_record(
    measure_set_parser(scalar_rec, NULL),
    bad_col_dir,
    delim = ","
  )
  cpath <- file.path(bad_col_dir, "curves.csv")
  clines <- readLines(cpath, warn = FALSE)
  clines[[1L]] <- sub('"value_unit"', '"wrong_col"', clines[[1L]], fixed = TRUE)
  writeLines(clines, cpath, useBytes = TRUE)
  cbytes <- readBin(cpath, "raw", file.info(cpath)$size)
  csha <- digest::digest(cbytes, algo = "sha256", serialize = FALSE)
  mpath <- file.path(bad_col_dir, "manifest.dcf")
  mlines <- readLines(mpath, warn = FALSE)
  mlines <- sub("^Curves-SHA256: .*$", paste0("Curves-SHA256: ", csha), mlines)
  writeLines(mlines, mpath, useBytes = TRUE)

  # 7. invalid-orphan-fk: curve references unknown injection_id with valid hash
  bad_fk_dir <- file.path(out_root, "invalid-orphan-fk")
  write_measure_record(
    measure_set_parser(scalar_rec, NULL),
    bad_fk_dir,
    delim = ","
  )
  cpath <- file.path(bad_fk_dir, "curves.csv")
  clines <- readLines(cpath, warn = FALSE)
  clines[[2L]] <- sub('"inj-01"', '"inj-missing"', clines[[2L]], fixed = TRUE)
  writeLines(clines, cpath, useBytes = TRUE)
  cbytes <- readBin(cpath, "raw", file.info(cpath)$size)
  csha <- digest::digest(cbytes, algo = "sha256", serialize = FALSE)
  mpath <- file.path(bad_fk_dir, "manifest.dcf")
  mlines <- readLines(mpath, warn = FALSE)
  mlines <- sub("^Curves-SHA256: .*$", paste0("Curves-SHA256: ", csha), mlines)
  writeLines(mlines, mpath, useBytes = TRUE)

  # 8. invalid-missing-parser: valid scalar bundle without parser sidecar
  write_measure_record(
    measure_set_parser(measure_annotate(scalar_rec, replace = TRUE), NULL),
    file.path(out_root, "invalid-missing-parser"),
    delim = ","
  )

  # 9. invalid-bad-annotation: unknown vocabulary in annotations.csv with matching hash
  bad_ann_dir <- file.path(out_root, "invalid-bad-annotation")
  write_measure_record(scalar_rec, bad_ann_dir, delim = ",")
  apath <- file.path(bad_ann_dir, "annotations.csv")
  alines <- readLines(apath, warn = FALSE)
  alines[[2L]] <- sub('"ucum"', '"not-a-vocab"', alines[[2L]], fixed = TRUE)
  writeLines(alines, apath, useBytes = TRUE)
  abytes <- readBin(apath, "raw", file.info(apath)$size)
  asha <- digest::digest(abytes, algo = "sha256", serialize = FALSE)
  ampath <- file.path(bad_ann_dir, "annotations-manifest.dcf")
  amlines <- readLines(ampath, warn = FALSE)
  amlines <- sub(
    "^Annotations-SHA256: .*$",
    paste0("Annotations-SHA256: ", asha),
    amlines
  )
  writeLines(amlines, ampath, useBytes = TRUE)

  invisible(out_root)
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  root <- if (length(args) >= 1L) args[[1L]] else "."
  generate_conformance_fixtures(root)
}
