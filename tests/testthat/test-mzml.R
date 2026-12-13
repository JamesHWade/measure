mzml_example <- function() {
  system.file(
    "extdata",
    "centroid-ms1.mzML",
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

test_that("the pinned XSD and the centroid profile check different properties", {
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
  expect_error(read_ms1(bad, schema = schema), "centroid spectrum")
})

test_that("mzML centroids retain ordering and provenance through native exchange", {
  skip_if_not_installed("xml2")
  path <- mzml_example()
  run <- read_ms1(path)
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
  replace_first <- function(before, after) {
    edited <- sub(before, after, original, fixed = TRUE)
    expect_false(identical(edited, original))
    writeLines(edited, path)
    read_ms1(path)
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
