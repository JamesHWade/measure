test_that("native readers enforce the same single-record manifest syntax", {
  readers <- list(
    scalar = read_measure_record,
    nd = read_measure_nd,
    acquisition = read_measure_acquisition
  )
  for (profile in names(readers)) {
    read_bundle <- readers[[profile]]
    fixture <- system.file(
      "extdata",
      "conformance",
      paste0("valid-", profile),
      package = "measure",
      mustWork = TRUE
    )
    bundle <- withr::local_tempdir()
    fs::dir_copy(fixture, bundle, overwrite = TRUE)
    path <- file.path(bundle, "manifest.dcf")
    lines <- readLines(path)
    encode <- function(x) charToRaw(paste0(paste(x, collapse = "\r\n"), "\r\n"))

    original <- read_bundle(bundle)
    writeBin(encode(rev(lines)), path)
    expect_identical(read_bundle(bundle), original)

    bad <- list(
      duplicate = encode(c(lines, lines[1])),
      second_record = encode(c(lines, "", "Other: value")),
      non_ascii = c(encode(lines), as.raw(255)),
      nul = c(encode(lines), as.raw(0)),
      missing = encode(lines[-1]),
      extra = encode(c(lines, "Other: value")),
      malformed = encode(c(lines, "No separator")),
      version = encode(sub("^Version: 1$", "Version: 99", lines))
    )
    messages <- vapply(
      bad,
      function(bytes) {
        writeBin(bytes, path)
        error <- rlang::catch_cnd(read_bundle(bundle), classes = "error")
        expect_s3_class(error, "error")
        conditionMessage(error)
      },
      character(1)
    )

    expect_snapshot(writeLines(paste(profile, names(messages), messages)))
  }
})
