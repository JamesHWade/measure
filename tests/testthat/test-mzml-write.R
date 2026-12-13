mzml_write_test_fixture <- function(time_unit = "s") {
  ids <- list(
    sample_id = "sample<&測定",
    injection_id = "injection<&測定",
    channel_id = "channel<&測定",
    stream_id = "selected<&測定",
    source_id = "source<&測定",
    source_sha256 = paste(rep("a", 64L), collapse = "")
  )
  record <- measure_record(
    samples = tibble::tibble(sample_id = ids$sample_id),
    injections = tibble::tibble(
      injection_id = ids$injection_id,
      sample_id = ids$sample_id
    ),
    channels = tibble::tibble(
      channel_id = c(ids$channel_id, "other-channel"),
      channel_name = c("MS<&測定", "other")
    ),
    sources = tibble::tibble(
      source_id = ids$source_id,
      source_name = "raw <&測定.mzML",
      source_sha256 = ids$source_sha256
    )
  )
  streams <- tibble::tibble(
    stream_id = c("other", ids$stream_id),
    injection_id = ids$injection_id,
    channel_id = c("other-channel", ids$channel_id),
    kind = "ms",
    source_id = c(NA_character_, ids$source_id),
    time_unit = c("s", time_unit),
    mz_unit = "m/z",
    value_name = "intensity",
    value_unit = "counts"
  )
  scans <- tibble::tibble(
    scan_id = c("other=1", "scan=13", "scan=11", "scan=12"),
    stream_id = c("other", rep(ids$stream_id, 3L)),
    scan_index = c(1L, 3L, 1L, 2L),
    scan_status = "acquired",
    retention_time = c(0.25, 2.75, 0.93355, 1.5),
    polarity = "positive",
    ms_level = 1L,
    spectrum_type = "centroid",
    source_scan_id = c("other-source=1", "raw=13", "raw=11", "raw=12"),
    .measures = list(
      new_measure_tbl(c(50, 51), c(1, 2)),
      new_measure_tbl(
        c(200.99999999999997),
        c(1e-300)
      ),
      new_measure_tbl(
        c(101.23456789012345, 100.12345678901234),
        c(pi, .Machine$double.xmax)
      ),
      new_measure_tbl()
    )
  )
  list(
    x = measure_acquisition(record, streams = streams, scans = scans),
    ids = ids
  )
}

test_that("mzML writer selects, orders and reopens one centroid stream", {
  skip_if_not_installed("xml2")
  output <- withr::local_tempdir()

  withr::local_options(list(OutDec = ","))
  schema <- Sys.getenv("MEASURE_MZML_XSD")
  for (time_unit in c("s", "min")) {
    fixture <- mzml_write_test_fixture(time_unit)
    if (time_unit == "min") {
      fixture$x$scans$polarity <- rep("negative", 4L)
    }
    path <- file.path(output, paste0(time_unit, ".mzML"))
    result <- withVisible(
      measure_write_mzml(
        fixture$x,
        path,
        fixture$ids$stream_id,
        schema = if (nzchar(schema)) schema
      )
    )

    expect_false(result$visible)
    expect_identical(result$value, path)
    expect_true(file.exists(path))

    reopened <- measure_read_mzml(
      path,
      fixture$ids$sample_id,
      fixture$ids$injection_id,
      fixture$ids$channel_id,
      fixture$ids$stream_id,
      fixture$ids$source_id
    )
    expect_identical(reopened$streams$time_unit, time_unit)
    expect_identical(reopened$scans$polarity, fixture$x$scans$polarity[2:4])
    expect_identical(
      reopened$scans$scan_id,
      c("scan=11", "scan=12", "scan=13")
    )
    expect_identical(reopened$scans$scan_index, 1:3)
    expect_identical(reopened$scans$retention_time, c(0.93355, 1.5, 2.75))
    expect_identical(reopened$scans$.measures[[2]], new_measure_tbl())
    expect_identical(
      reopened$scans$.measures[[1]],
      new_measure_tbl(
        c(101.23456789012345, 100.12345678901234),
        c(pi, .Machine$double.xmax)
      )
    )
    expect_identical(
      reopened$scans$.measures[[3]],
      new_measure_tbl(c(200.99999999999997), c(1e-300))
    )

    if (identical(time_unit, "s")) {
      doc <- xml2::read_xml(path)
      sample <- xml2::xml_find_first(doc, ".//m:sample", .mzml_ns)
      expect_identical(xml2::xml_attr(sample, "name"), fixture$ids$sample_id)
      software <- xml2::xml_find_first(doc, ".//m:software", .mzml_ns)
      expect_identical(xml2::xml_attr(software, "id"), "measure")
      expect_identical(
        xml2::xml_attr(software, "version"),
        as.character(utils::packageVersion("measure"))
      )
      params <- xml2::xml_find_all(doc, ".//m:run/m:userParam", .mzml_ns)
      fields <- sub("^measure:", "", xml2::xml_attr(params, "name"))
      expect_setequal(fields, setdiff(names(fixture$ids), "sample_id"))
      expect_identical(
        xml2::xml_attr(params, "value"),
        unname(unlist(fixture$ids[fields]))
      )
    }
  }
})

test_that("mzML writer rejects unsupported stream data before creating a file", {
  skip_if_not_installed("xml2")
  fixture <- mzml_write_test_fixture()
  output <- withr::local_tempdir()
  reject <- function(x, name, stream_id = fixture$ids$stream_id) {
    path <- file.path(output, paste0(name, ".mzML"))
    expect_error(measure_write_mzml(x, path, stream_id))
    expect_false(file.exists(path))
  }

  reject(fixture$x, "unknown-stream", "not-present")

  for (field in c("time_unit", "mz_unit", "value_unit")) {
    x <- fixture$x
    x$streams[[field]][2] <- NA_character_
    reject(x, field)
  }
  # Each variant changes just one declaration in the selected stream.
  fields <- list(
    spectrum_type = "profile",
    ms_level = 2L,
    polarity = "negative",
    scan_index = 4L,
    retention_time = -1,
    scan_id = "invalid",
    source_scan_id = "bad\001id"
  )
  for (field in names(fields)) {
    x <- fixture$x
    x$scans[[field]][3] <- fields[[field]]
    reject(x, field)
  }
  x <- fixture$x
  x$scans$scan_status[4] <- "missing"
  reject(x, "missing-scan")

  for (flag in c(TRUE, FALSE)) {
    x <- fixture$x
    x$scans$.saturated[[3]][1] <- flag
    reject(x, paste0("saturation-", flag))
  }
  for (field in c("location", "value")) {
    for (value in c(-1, NA_real_, Inf, NaN)) {
      x <- fixture$x
      x$scans$.measures[[3]][[field]][1] <- value
      reject(x, paste(field, value))
    }
  }
})

test_that("the writer checks the encoded size and schema before publication", {
  skip_if_not_installed("xml2")
  fixture <- mzml_write_test_fixture()
  folder <- withr::local_tempdir()
  write_stream <- function(name, ...) {
    measure_write_mzml(
      fixture$x,
      file.path(folder, name),
      fixture$ids$stream_id,
      ...
    )
  }
  first <- write_stream("first")
  size <- file.size(first)
  expect_error(write_stream("short", max_bytes = size - 1L), "max_bytes")
  expect_error(write_stream("tiny", max_bytes = 1L), "max_bytes")
  expect_error(write_stream("bad-xsd", schema = first), "SHA-256")
  second <- write_stream("second", max_bytes = size)
  expect_identical(readBin(first, "raw", size), readBin(second, "raw", size))
  expect_setequal(
    list.files(folder, all.files = TRUE, no.. = TRUE),
    c("first", "second")
  )
})

test_that("a concurrent file wins without leaving a staging directory", {
  skip_if_not_installed("xml2")
  fixture <- mzml_write_test_fixture()
  folder <- withr::local_tempdir()
  path <- file.path(folder, "concurrent.mzML")
  encode <- .mzml_encode
  local_mocked_bindings(.mzml_encode = function(...) {
    writeLines("concurrent", path)
    encode(...)
  })
  expect_error(measure_write_mzml(fixture$x, path, fixture$ids$stream_id))
  expect_identical(readLines(path), "concurrent")
  expect_identical(
    list.files(folder, all.files = TRUE, no.. = TRUE),
    basename(path)
  )
})

test_that("mzML writer preserves an existing destination", {
  skip_if_not_installed("xml2")
  fixture <- mzml_write_test_fixture()
  path <- file.path(withr::local_tempdir(), "existing.mzML")
  original <- charToRaw("keep this file\n")
  writeBin(original, path)

  expect_error(
    measure_write_mzml(fixture$x, path, fixture$ids$stream_id)
  )
  expect_identical(readBin(path, what = "raw", n = length(original)), original)
})
