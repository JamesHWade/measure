test_that("acqus preserves repeated keys and hashes the original bytes", {
  fixture <- system.file(
    "extdata",
    "aspirin-bruker-1h",
    "acqus",
    package = "measure",
    mustWork = TRUE
  )
  path <- withr::local_tempfile()
  lines <- c(
    "##TITLE=  Aspirin",
    "  in CDCl3  ",
    "  300 MHz",
    "$$ comment",
    "ignored after comment",
    readLines(fixture, warn = FALSE),
    "##$SFO1= 999"
  )
  bytes <- charToRaw(paste(lines, collapse = "\r\n"))
  writeBin(bytes, path)
  result <- measure_read_bruker_acqus(path, max_bytes = length(bytes))
  expect_identical(result$title, "Aspirin in CDCl3 300 MHz")
  expect_equal(result$sfo1_mhz, 300.132250975)
  raw <- result$raw_params
  expect_equal(as.numeric(raw$value[raw$key == "$SFO1"]), c(300.132250975, 999))
  expect_identical(
    result$acqus_sha256,
    digest::digest(file = path, algo = "sha256")
  )

  expect_snapshot(
    error = TRUE,
    measure_read_bruker_acqus(path, length(bytes) - 1)
  )
  writeBin(c(bytes, as.raw(0)), path)
  expect_snapshot(error = TRUE, measure_read_bruker_acqus(path))
})

test_that("2D processing uses first values and keeps each parameter digest", {
  fixture <- system.file(
    "extdata",
    "ibuprofen-bruker-hsqc",
    package = "measure",
    mustWork = TRUE
  )
  path <- withr::local_tempdir()
  fs::dir_copy(fixture, path, overwrite = TRUE)
  withr::local_dir(path)
  read_plane <- function() {
    measure_read_bruker_2d(".", "sample", "run", "source")
  }
  original <- read_plane()
  files <- c("acqus", "acqu2s", "procs", "proc2s")
  hashes <- function() {
    vapply(
      files,
      function(file) {
        digest::digest(file = file, algo = "sha256")
      },
      character(1)
    )
  }
  expect_identical(original$digests[files], hashes())

  lines <- c(readLines("procs", warn = FALSE), "##$SI= 1")
  writeBin(charToRaw(paste(lines, collapse = "\r\n")), "procs")
  changed <- read_plane()
  expect_identical(changed$digests[files], hashes())
  expect_identical(changed$matrix, original$matrix)
  expect_identical(changed$f2_ppm, original$f2_ppm)
  expect_identical(changed$f1_ppm, original$f1_ppm)
  expect_identical(changed$spec, original$spec)

  writeBin(as.raw(0), "proc2s")
  expect_snapshot(error = TRUE, read_plane())
  writeBin(raw(4 * 1024^2 + 1L), "proc2s")
  expect_snapshot(error = TRUE, read_plane())
})
