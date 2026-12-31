write_export <- function(lines, name = "run-01.txt", dir = NULL) {
  dir <- dir %||% withr::local_tempdir(.local_envir = parent.frame())
  path <- file.path(dir, name)
  writeLines(lines, path)
  path
}

test_that("a text export with a preamble and units is read by column name", {
  path <- write_export(c(
    "Sample:\tPS 100k",
    "Points:\t3",
    "Volume\tRI\tUV",
    "mL\tmV\tmAU",
    "10.0\t0.1\t0.0",
    "10.1\t0.4\t",
    "10.2\t0.2\t0.6",
    "",
    "Peak\tArea\tHeight",
    "1\t0.7\t0.4"
  ))
  record <- measure_read_delim(
    path,
    location = "Volume",
    value = c(ri = "RI", uv = "UV"),
    axis_unit = "mL",
    value_unit = c(uv = "mAU", ri = "mV")
  )
  expect_equal(record$injections$injection_id, "run-01")
  expect_equal(record$curves$channel_id, c("ri", "uv"))
  expect_equal(record$curves$value_unit, c("mV", "mAU"))
  expect_equal(record$curves$.measures[[1]]$location, c(10, 10.1, 10.2))
  expect_equal(record$curves$.measures[[2]]$value, c(0, NA, 0.6))
  expect_equal(record$curves$.source_rows[[1]], 5:7)
  expect_equal(
    record$sources$source_sha256,
    digest::digest(path, algo = "sha256", file = TRUE)
  )
})

test_that("delimiters, line endings and encodings are handled", {
  dir <- withr::local_tempdir()
  expected <- c(0.1, 0.9)
  write_bytes <- function(bytes, name) {
    path <- file.path(dir, name)
    writeBin(bytes, path)
    path
  }
  read <- function(path, ...) {
    measure_read_delim(path, ...)$curves$.measures[[1]]$value
  }

  text <- "time;signal\r10,0;0,1\r11,0;0,9\r"
  expect_equal(
    read(write_bytes(charToRaw(text), "comma.txt"), decimal = ","),
    expected
  )
  utf16 <- iconv("t,s\r\n10,0.1\r\n11,0.9\r\n", to = "UTF-16LE", toRaw = TRUE)
  expect_equal(
    read(write_bytes(c(as.raw(c(0xff, 0xfe)), utf16[[1]]), "utf16.csv")),
    expected
  )
  latin1 <- c(charToRaw("Temp "), as.raw(0xb0), charToRaw("C\n1 0.1\n2 0.9\n"))
  expect_equal(read(write_bytes(latin1, "latin1.txt")), expected)
  expect_error(
    read(write_bytes(as.raw(c(1, 0, 2, 3)), "binary.txt")),
    "binary data"
  )
})

test_that("text in a data cell is an error with its line", {
  path <- write_export(c("t,ri", "10,0.1", "11,OVER", "12,0.2"))
  expect_error(measure_read_delim(path, "t", "ri"), "Line 3.*OVER")
  expect_error(measure_read_delim(path, "t", "uv"), "column name")
  expect_error(measure_read_delim(path, "t", 2), "both be column")
})

test_that("missing readings at the start of a trace are kept", {
  path <- write_export(c("t,ri", "10,", "11,0.2", "12,0.3"))
  curve <- measure_read_delim(path, "t", "ri")$curves$.measures[[1]]
  expect_equal(curve$location, c(10, 11, 12))
  expect_equal(curve$value, c(NA, 0.2, 0.3))

  path <- write_export(c("t,ri", "10,OVER", "11,0.2", "12,0.3"))
  expect_error(measure_read_delim(path, "t", "ri"), "Line 2.*OVER")

  # Without a header, a numeric sample name can sit right above the data.
  path <- write_export(c(
    '"Name"\t"Channel"',
    '"14"\t"RI"',
    "10\t0.1",
    "11\t0.2"
  ))
  curve <- measure_read_delim(path)$curves$.measures[[1]]
  expect_equal(curve$location, c(10, 11))
  path <- write_export(c("10,", "11,0.2", "12,0.3"))
  curve <- measure_read_delim(path)$curves$.measures[[1]]
  expect_equal(curve$value, c(NA, 0.2, 0.3))
})

test_that("a damaged axis value is an error, not the end of the data", {
  path <- write_export(c("t,ri", "10,0.1", "11,0.1", "BAD,0.2", "13,0.3"))
  expect_error(measure_read_delim(path, "t", "ri"), "Line 4.*BAD")
  path <- write_export(c("t,ri", "10,0.1", "11,0.1", "", "13,0.3"))
  expect_error(measure_read_delim(path, "t", "ri"), "Line 4")

  # A footer and a second section still end the data.
  path <- write_export(c("t,ri", "10,0.1", "11,0.1", "Total,0.2"))
  expect_equal(
    nrow(measure_read_delim(path, "t", "ri")$curves$.measures[[1]]),
    2
  )
  path <- write_export(c("t,ri", "10,0.1", "11,0.1", "t,uv", "10,5", "11,6"))
  expect_equal(
    nrow(measure_read_delim(path, "t", "ri")$curves$.measures[[1]]),
    2
  )
})

test_that("a delimiter inside quotes does not shift the columns", {
  path <- write_export(c(
    "note,t,ri",
    '"batch,1",10,0.1',
    '"batch,2",11,0.2'
  ))
  curve <- measure_read_delim(path, "t", "ri")$curves$.measures[[1]]
  expect_equal(curve$location, c(10, 11))
  expect_equal(curve$value, c(0.1, 0.2))

  path <- write_export(c('"t";"ri, mV"', '"10";"0.1"', '"11";"0.2"'))
  curve <- measure_read_delim(path, "t", "ri, mV")$curves$.measures[[1]]
  expect_equal(curve$value, c(0.1, 0.2))
})

test_that("a folder becomes one record and lists what it skipped", {
  dir <- withr::local_tempdir()
  dir.create(file.path(dir, "repeat"))
  write_export(c("t,ri", "10,0.1", "11,0.9"), "a.csv", dir)
  write_export(c("t,ri", "10,0.2", "11,0.8"), "a.csv", file.path(dir, "repeat"))
  write_export("notes only", "notes.csv", dir)
  reader <- function(path) {
    measure_read_delim(path, "t", c(ri = "ri"), value_unit = "mV")
  }

  expect_warning(
    runs <- measure_read_folder(dir, reader, recursive = TRUE),
    class = "measure_import_skipped"
  )
  expect_equal(runs$injections$injection_id, c("a", "repeat/a"))
  expect_equal(measure_import_problems(runs)$file, "notes.csv")
  expect_error(
    measure_read_folder(dir, reader, on_error = "stop"),
    "notes.csv"
  )

  table <- measure_record_table(runs)
  expect_named(table, c("injection_id", "sample_id", "ri"))
  expect_equal(measure_value_metadata(table$ri)$unit, "mV")
  expect_equal(table$ri[[2]]$value, c(0.2, 0.8))
})

test_that("runs that disagree about a channel are not combined", {
  dir <- withr::local_tempdir()
  write_export(c("t,ri", "10,0.1", "11,0.9"), "a.csv", dir)
  write_export(c("t,ri", "10,0.2", "11,0.8"), "b.csv", dir)
  reader <- function(path) {
    record <- measure_read_delim(path, "t", c(uv = "ri"))
    record$channels$channel_name <- if (grepl("a.csv", path)) "254" else "280"
    record
  }
  expect_error(measure_read_folder(dir, reader), "does not mean the same")
})

test_that("a missing channel leaves an empty curve and mixed units stop", {
  curve <- list(new_measure_tbl(1:2, c(0, 1)))
  build <- function(units) {
    measure_record(
      samples = tibble::tibble(sample_id = c("a", "b")),
      injections = tibble::tibble(
        injection_id = c("a", "b"),
        sample_id = c("a", "b")
      ),
      channels = tibble::tibble(channel_id = c("ri", "uv")),
      curves = tibble::tibble(
        curve_id = c("1", "2", "3"),
        injection_id = c("a", "b", "b"),
        channel_id = c("ri", "ri", "uv"),
        value_unit = units,
        .measures = rep(curve, 3)
      )
    )
  }
  table <- measure_record_table(build(c("mV", "mV", "mAU")))
  expect_equal(nrow(table$uv[[1]]), 0)
  expect_error(measure_record_table(build(c("mV", "uV", "mAU"))), "mixes")
})

test_that("Agilent folders are read through chromConverter", {
  skip_if_not_installed("chromConverter")
  folder <- system.file(
    "extdata/benzoxazinoid_standards",
    package = "chromConverter"
  )
  skip_if_not(nzchar(folder))
  runs <- measure_read_folder(folder)
  expect_equal(nrow(runs$injections), 10)
  expect_equal(nrow(measure_import_problems(runs)), 0)

  table <- measure_record_table(runs, channels = "dad1A")
  expect_true(all(vapply(table$dad1A, nrow, 1L) > 8000))
  expect_equal(measure_value_metadata(table$dad1A)$unit, "mAU")

  file <- file.path(folder, "BENZOS_4PPM.D", "dad1A.ch")
  source <- runs$curves$source_id[runs$curves$injection_id == "BENZOS_4PPM"]
  expect_equal(
    runs$sources$source_sha256[runs$sources$source_id == source],
    digest::digest(file, algo = "sha256", file = TRUE)
  )

  # The strongest signal must rise with the concentration of the standard.
  height <- vapply(table$dad1A, function(m) max(m$value), numeric(1))
  names(height) <- table$injection_id
  expect_true(all(
    diff(height[
      paste0("BENZOS_", c(31.25, 125, 500), "PPM") |>
        sub(pattern = ".", replacement = ",", fixed = TRUE)
    ]) >
      0
  ))
})

test_that("compound file names keep distinct run IDs", {
  folder <- withr::local_tempdir()
  for (name in c("a.csv", "a.txt", "a.csv.txt")) {
    writeLines(c("t,ri", "1,0", "2,5", "3,0"), file.path(folder, name))
  }
  record <- measure_read_folder(
    folder,
    reader = function(path) measure_read_delim(path, "t", "ri")
  )
  expect_setequal(
    record$injections$injection_id,
    c("a.csv", "a.txt", "a.csv.txt")
  )
})

test_that("a reader may return a record without sources", {
  folder <- withr::local_tempdir()
  writeLines(c("t,ri", "1,0", "2,5", "3,0"), file.path(folder, "a.csv"))
  record <- measure_read_folder(folder, reader = function(path) {
    record <- measure_read_delim(path, "t", "ri")
    record$sources <- record$sources[0, ]
    record$curves$source_id <- NA_character_
    record
  })
  expect_equal(nrow(record$sources), 0)
  expect_equal(record$curves$source_id, NA_character_)
})

test_that("a requested wavelength is checked when only one was recorded", {
  table <- data.frame(rt = 1:3, lambda = 280, intensity = c(0, 1, 0))
  expect_error(.vendor_table(table, "dad", 254), "is 280 nm")
  expect_equal(.vendor_table(table, "dad", 281)[[1]]$channel_id, "dad_uv280")
  expect_equal(.vendor_table(table, "dad", NULL)[[1]]$channel_id, "dad_uv280")
})

test_that("unused samples in a run do not stop the import", {
  folder <- withr::local_tempdir()
  writeLines(c("t,ri", "1,0", "2,5", "3,0"), file.path(folder, "a.csv"))
  record <- measure_read_folder(folder, reader = function(path) {
    record <- measure_read_delim(
      path,
      "t",
      "ri",
      sample_id = "PS",
      injection_id = "run"
    )
    unused <- record$samples
    unused$sample_id <- "blank"
    record$samples <- rbind(record$samples, unused)
    record
  })
  expect_setequal(record$samples$sample_id, c("PS", "blank"))
  expect_equal(record$injections$sample_id, "PS")
})

test_that("repeat injections of one declared sample stay one sample", {
  folder <- withr::local_tempdir()
  for (name in c("a.csv", "b.csv")) {
    writeLines(c("t,ri", "1,0", "2,5", "3,0"), file.path(folder, name))
  }
  record <- measure_read_folder(folder, reader = function(path) {
    measure_read_delim(path, "t", "ri", sample_id = "PS")
  })
  expect_equal(record$injections$injection_id, c("a", "b"))
  expect_equal(record$injections$sample_id, c("PS", "PS"))
  expect_equal(record$samples$sample_id, "PS")
})

test_that("a quantity without a unit reaches the recipe table", {
  path <- write_export(c("t,ri", "1,0", "2,5", "3,0"))
  record <- measure_read_delim(path, "t", "ri")
  record$curves$value_name <- "absorbance"
  record$curves$value_unit <- NA_character_
  column <- measure_record_table(record)[[3]]
  expect_equal(measure_value_metadata(column)$quantity, "absorbance")
})

test_that("a single named detector keeps its name", {
  table <- data.frame(rt = 1:3, intensity = c(0, 1, 0), channel = "uv")
  expect_equal(.vendor_table(table, "signal", NULL)[[1]]$channel_id, "uv")
  table$channel <- NA
  expect_equal(.vendor_table(table, "signal", NULL)[[1]]$channel_id, "signal")
})

test_that("sources stay apart when a run is named like another's source", {
  folder <- withr::local_tempdir()
  for (name in c("a.csv", "a#1.csv")) {
    writeLines(c("t,ri", "1,0", "2,5", "3,0"), file.path(folder, name))
  }
  record <- measure_read_folder(folder, reader = function(path) {
    record <- measure_read_delim(path, "t", "ri")
    if (basename(path) == "a.csv") {
      extra <- record$sources
      extra$source_id <- "extra"
      record$sources <- rbind(record$sources, extra)
    }
    record
  })
  expect_equal(nrow(record$sources), 3)
  expect_equal(anyDuplicated(record$sources$source_id), 0)
  expect_true(all(record$curves$source_id %in% record$sources$source_id))
})

test_that("Empower exports keep the channel and sample in their header", {
  skip_if_not_installed("chromConverter")
  folder <- withr::local_tempdir()
  export <- function(file, channel) {
    header <- c(
      '"SampleName"\t"Channel"\t"Sample Set Name"\t"Instrument Method Name"',
      sprintf('"PS 100k"\t"%s"\t"Set 1"\t"Method 1"', channel)
    )
    data <- sprintf("%.4f\t%.4f", seq(0, 1, by = 0.01), 0.5)
    # Empower ends lines with a bare carriage return.
    cat(paste0(c(header, data), "\r"), file = file.path(folder, file), sep = "")
  }
  export("results1.arw", "2475ChA ex280/em350")
  export("results2.arw", "2475ChB ex488/em509")

  record <- measure_read_folder(folder)
  expect_equal(
    record$channels$channel_id,
    c("2475ChA_ex280_em350", "2475ChB_ex488_em509")
  )
  expect_equal(record$channels$channel_name[1], "2475ChA ex280/em350")
  expect_equal(record$samples$sample_id, c("results1", "results2"))

  record <- measure_read_folder(folder, reader = function(path) {
    measure_read_chromatogram(path, use_sample_name = TRUE)
  })
  expect_equal(record$samples$sample_id, "PS 100k")
  expect_equal(record$injections$injection_id, c("results1", "results2"))
  expect_error(
    measure_read_chromatogram(
      file.path(folder, "results1.arw"),
      sample_id = "x",
      use_sample_name = TRUE
    ),
    "not both"
  )
})

test_that("curves stay apart when run and channel names join to the same text", {
  folder <- withr::local_tempdir()
  dir.create(file.path(folder, "a"))
  writeLines(c("t,x", "1,0", "2,5"), file.path(folder, "a.csv"))
  writeLines(c("t,x", "1,0", "2,9"), file.path(folder, "a", "b.csv"))
  record <- measure_read_folder(
    folder,
    recursive = TRUE,
    reader = function(path) {
      record <- measure_read_delim(path, "t", "x")
      id <- if (basename(path) == "a.csv") "b/ri" else "ri"
      record$channels$channel_id <- record$curves$channel_id <- id
      record
    }
  )
  expect_setequal(record$curves$curve_id, c("a/b/ri", "a/b/ri~1"))
  expect_setequal(record$curves$injection_id, c("a", "a/b"))
})

test_that("detectors are separated before a wavelength is chosen", {
  table <- data.frame(
    rt = rep(1:3, 3),
    intensity = c(0, 1, 0, 0, 2, 0, 0, 3, 0),
    channel = rep(c("A", "B", "ri"), each = 3),
    lambda = rep(c(280, 280, NA), each = 3)
  )
  attr(table, "time_unit") <- "Minutes"
  for (wavelength in list(NULL, 280)) {
    traces <- .vendor_table(table, "signal", wavelength)
    expect_equal(
      vapply(traces, `[[`, "", "channel_id"),
      c("A_uv280", "B_uv280", "ri")
    )
    expect_equal(vapply(traces, function(x) max(x$curve$value), 0), 1:3)
    expect_equal(traces[[1]]$axis_unit, "min")
  }
})

test_that("a damaged axis value after the first reading is an error", {
  path <- withr::local_tempfile(fileext = ".csv")
  writeLines(c("t,ri", "10,0.1", "BAD,0.2", "12,0.3"), path)
  expect_error(
    measure_read_delim(path, location = "t", value = "ri"),
    "Line 3 has \"BAD\""
  )
})

test_that("a single detector keeps its name beside its wavelength", {
  ids <- function(channel) {
    table <- data.frame(rt = 1:3, intensity = 1:3, lambda = 280)
    table$channel <- rep(channel, 3)
    vapply(
      .vendor_table(table, "signal", NULL),
      function(x) x$channel_id,
      character(1)
    )
  }
  expect_equal(ids("A"), "A_uv280")
  expect_equal(ids("B"), "B_uv280")
  expect_equal(ids(NA_character_), "uv280")

  table <- data.frame(rt = 1:3, intensity = 1:3, lambda = 280)
  listed <- .vendor_traces(list(list(A = table, B = table)), NULL)$found
  expect_equal(
    vapply(listed, function(x) x$channel_id, character(1)),
    c("A_uv280", "B_uv280")
  )
  attr(table, "detector") <- "PDA"
  recorded <- .vendor_traces(list(table), NULL)$found
  expect_equal(recorded[[1]]$channel_id, "pda_uv280")
})

test_that("vendor conversion and digests share the same bytes when an export changes", {
  path <- write_export("5", "run.arw")
  original <- digest::digest(path, algo = "sha256", file = TRUE)
  local_mocked_bindings(.vendor_convert = function(arguments) {
    input <- arguments[[1]]
    apex <- as.numeric(readLines(input))
    writeLines("7", path)
    list(data.frame(rt = 1:3, intensity = c(0, apex, 0)))
  })
  record <- measure_read_chromatogram(path)
  expect_equal(record$curves$.measures[[1]]$value[2], 5)
  expect_equal(record$sources$source_sha256, original)
  expect_equal(readLines(path), "7")
})

test_that("detector sources stay distinct across a changing multichannel run", {
  run <- file.path(withr::local_tempdir(), "test.D")
  dir.create(run)
  paths <- file.path(run, c("a.ch", "b.ch"))
  writeLines("5", paths[1])
  writeLines("9", paths[2])
  original <- vapply(
    paths,
    digest::digest,
    character(1),
    algo = "sha256",
    file = TRUE,
    USE.NAMES = FALSE
  )
  local_mocked_bindings(.vendor_convert = function(arguments) {
    source <- file.path(arguments[[1]], basename(paths))
    channel <- function(i) {
      table <- data.frame(
        rt = 1:3,
        intensity = c(0, as.numeric(readLines(source[i])), 0)
      )
      attr(table, "source_file") <- source[i]
      table
    }
    first <- channel(1)
    writeLines("7", paths[1])
    writeLines("8", paths[2])
    list(list(A = first, B = channel(1), C = channel(2)))
  })
  record <- measure_read_chromatogram(run)
  expect_equal(record$sources$source_sha256, original)
  expect_equal(record$sources$source_name, file.path("test.D", basename(paths)))
  expect_equal(
    vapply(record$curves$.measures, function(x) x$value[2], numeric(1)),
    c(5, 5, 9)
  )
  expect_equal(record$curves$source_id, record$sources$source_id[c(1, 1, 2)])
})

test_that("JCAMP-DX text reads the same under each of its extensions", {
  local_mocked_bindings(
    .vendor_convert = function(...) stop("The vendor reader was called.")
  )
  original <- system.file("extdata", "ir-film.jdx", package = "measure")
  expected <- measure_read_jcamp(original, "film", "film", "ir", "film", "film")

  for (extension in c("jdx", "jcamp", "dx", "DX")) {
    folder <- withr::local_tempdir()
    path <- file.path(folder, paste0("film.", extension))
    file.copy(original, path)
    expect_identical(measure_file_format(path), "jcamp")

    record <- measure_read_folder(folder)
    expect_equal(nrow(measure_import_problems(record)), 0L)
    expect_identical(record$curves$.measures, expected$curves$.measures)
    expect_identical(record$curves$axis_unit, expected$curves$axis_unit)
    expect_identical(record$curves$value_unit, expected$curves$value_unit)
    expect_identical(
      record$sources$source_sha256,
      expected$sources$source_sha256
    )
  }
})

test_that("an Agilent .dx archive goes to the vendor reader", {
  folder <- withr::local_tempdir()
  path <- file.path(folder, "run-01.dx")
  writeBin(as.raw(c(0x50, 0x4b, 0x03, 0x04, 0x14, 0x00)), path)
  expect_identical(measure_file_format(path), "vendor")

  local_mocked_bindings(.vendor_convert = function(arguments) {
    list(data.frame(rt = c(1, 2), intensity = c(3, 4)))
  })
  record <- measure_read_folder(folder)
  expect_equal(record$curves$.measures[[1]]$value, c(3, 4))
  expect_equal(
    record$sources$source_sha256,
    digest::digest(path, algo = "sha256", file = TRUE)
  )
})

test_that("a .dx file that is neither text nor an archive says so", {
  folder <- withr::local_tempdir()
  path <- file.path(folder, "run-01.dx")
  for (bytes in list(raw(), as.raw(c(0x01, 0x00, 0x02)))) {
    writeBin(bytes, path)
    expect_snapshot(measure_file_format(path), error = TRUE)
    expect_error(
      measure_read_folder(folder),
      "neither JCAMP-DX text nor an Agilent run"
    )
  }
  writeLines("PK is not a spectrum", path)
  expect_identical(measure_file_format(path), "jcamp")
  expect_error(measure_read_folder(folder), "JCAMP-DX block")
})

test_that("other files are classified by name alone", {
  folder <- withr::local_tempdir()
  format_of <- function(name, directory = FALSE) {
    path <- file.path(folder, name)
    if (directory) {
      dir.create(path)
    } else {
      file.create(path)
    }
    measure_file_format(path)
  }
  expect_identical(format_of("run-01.D", directory = TRUE), "vendor")
  expect_identical(
    measure_file_format(paste0(file.path(folder, "run-01.D"), "/")),
    "vendor"
  )
  expect_identical(format_of("dad1A.ch"), "vendor")
  expect_identical(format_of("run-01.csv"), NA_character_)
  expect_identical(format_of("run-01"), NA_character_)
  expect_error(measure_file_format(file.path(folder, "absent.dx")), "exist")
  expect_error(format_of("folder.dx", directory = TRUE), "neither")
})
