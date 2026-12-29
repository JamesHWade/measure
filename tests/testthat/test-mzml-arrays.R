test_mzml_array_node <- function(
  mz = c(100.25, 101.5),
  intensity = c(0, 4),
  bits = 32L,
  compression = c("zlib", "none"),
  reverse = FALSE
) {
  compression <- match.arg(compression)
  encode <- function(values) {
    payload <- writeBin(
      as.numeric(values),
      raw(),
      size = bits / 8L,
      endian = "little"
    )
    if (compression == "zlib") {
      payload <- memCompress(payload, type = "gzip")
    }
    encoded <- jsonlite::base64_enc(payload)
    gsub("[\r\n]", "", encoded)
  }
  array_xml <- function(role, values) {
    encoded <- encode(values)
    accession <- if (role == "mz") "MS:1000514" else "MS:1000515"
    unit <- if (role == "mz") "MS:1000040" else "MS:1000131"
    paste0(
      '<binaryDataArray encodedLength="',
      nchar(encoded, type = "bytes"),
      '">',
      '<cvParam cvRef="MS" accession="',
      if (compression == "zlib") "MS:1000574" else "MS:1000576",
      '"/>',
      '<cvParam cvRef="MS" accession="',
      if (bits == 32L) "MS:1000521" else "MS:1000523",
      '"/>',
      '<cvParam cvRef="MS" accession="',
      accession,
      '" unitCvRef="MS" unitAccession="',
      unit,
      '"/>',
      "<binary>",
      encoded,
      "</binary></binaryDataArray>"
    )
  }
  arrays <- c(
    array_xml("mz", mz),
    array_xml("intensity", intensity)
  )
  if (reverse) {
    arrays <- rev(arrays)
  }
  doc <- xml2::read_xml(paste0(
    '<mzML xmlns="http://psi.hupo.org/ms/mzml"><spectrum ',
    'defaultArrayLength="',
    length(mz),
    '"><binaryDataArrayList count="2">',
    paste(arrays, collapse = ""),
    "</binaryDataArrayList></spectrum></mzML>"
  ))
  xml2::xml_find_first(
    doc,
    "/m:mzML/m:spectrum/m:binaryDataArrayList",
    .mzml_ns
  )
}

test_that("mzML arrays decode zlib 32-bit floats and retain row order", {
  skip_if_not_installed("xml2")
  node <- test_mzml_array_node(
    mz = c(100.25, 101.5, 103.75),
    intensity = c(0, 4, 8)
  )
  result <- .mzml_arrays(node, 3L)

  expect_s3_class(result, "measure_tbl")
  expect_equal(result$location, c(100.25, 101.5, 103.75), tolerance = 1e-6)
  expect_equal(result$value, c(0, 4, 8), tolerance = 1e-6)
})

test_that("mzML arrays decode uncompressed 64-bit floats by role", {
  skip_if_not_installed("xml2")
  node <- test_mzml_array_node(
    mz = c(500.125, 501.25),
    intensity = c(12.5, 0),
    bits = 64L,
    compression = "none",
    reverse = TRUE
  )
  result <- .mzml_arrays(node, 2L)

  expect_identical(result$location, c(500.125, 501.25))
  expect_identical(result$value, c(12.5, 0))
})

test_that("mzML base64 preserves r and n across encoder line breaks", {
  # Fixed little-endian doubles encoded independently with Python's base64.
  encoded <- paste0(
    "H4XrUbgeCUCamZmZmZnxP5qZmZmZmbk/mpmZmZmZAUAA",
    "AAAAAAASQOxRuB6F6w9AFK5H4XoUH0CuR+F6FK4FQA=="
  )
  payload <- .mzml_arrays_base64(encoded, 88L, 2L)
  expect_identical(
    readBin(payload, "double", 8L, endian = "little"),
    c(3.14, 1.1, 0.1, 2.2, 4.5, 3.99, 7.77, 2.71)
  )

  # The same bytes with nonzero unused padding bits must still be rejected.
  expect_identical(.mzml_arrays_base64("H4XrUbgeCUA=", 12L, 2L), payload[1:8])
  expect_error(.mzml_arrays_base64("H4XrUbgeCUB=", 12L, 2L), "non-canonical")
})

test_that("zero-length mzML arrays are accepted", {
  skip_if_not_installed("xml2")
  node <- test_mzml_array_node(
    mz = numeric(),
    intensity = numeric(),
    compression = "none"
  )
  result <- .mzml_arrays(node, 0L)

  expect_identical(result, new_measure_tbl())
})

test_that("mzML arrays reject ambiguous declarations and dimensions", {
  skip_if_not_installed("xml2")
  node <- test_mzml_array_node()
  xml <- as.character(node)
  cases <- list(
    count = sub('count="2"', 'count="1"', xml, fixed = TRUE),
    array_length = sub(
      "encodedLength=",
      'arrayLength="2" encodedLength=',
      xml,
      fixed = TRUE
    ),
    wrong_cv_ref = sub(
      'cvRef="MS" accession="MS:1000514"',
      'cvRef="UO" accession="MS:1000514"',
      xml,
      fixed = TRUE
    ),
    wrong_unit = sub(
      'unitAccession="MS:1000040"',
      'unitAccession="MS:1000131"',
      xml,
      fixed = TRUE
    ),
    duplicate_precision = sub(
      '<binary>',
      '<cvParam cvRef="MS" accession="MS:1000523"/><binary>',
      xml,
      fixed = TRUE
    ),
    unsupported_array = sub(
      '<binary>',
      '<cvParam cvRef="MS" accession="MS:1000516"/><binary>',
      xml,
      fixed = TRUE
    )
  )
  for (case in cases) {
    bad <- xml2::read_xml(paste0(
      '<mzML xmlns="http://psi.hupo.org/ms/mzml"><spectrum ',
      'defaultArrayLength="2">',
      case,
      "</spectrum></mzML>"
    ))
    list_node <- xml2::xml_find_first(
      bad,
      "/m:mzML/m:spectrum/m:binaryDataArrayList",
      .mzml_ns
    )
    expect_error(.mzml_arrays(list_node, 2L))
  }

  expect_error(.mzml_arrays(node, 2), "integer")
  expect_error(.mzml_arrays(node, -1L), "integer")
  expect_error(.mzml_arrays(node, NA_integer_), "integer")
})

test_that("mzML arrays reject malformed base64, compression, lengths, and values", {
  skip_if_not_installed("xml2")
  node <- test_mzml_array_node()
  xml <- as.character(node)

  malformed_base64 <- sub("<binary>.", "<binary>!", xml)
  bad_length <- sub('encodedLength="[0-9]+"', 'encodedLength="1"', xml)
  malformed_zlib <- sub(
    "<binary>[^<]+</binary>",
    "<binary>AAAA</binary>",
    xml
  )
  malformed_zlib <- sub(
    'encodedLength="[0-9]+"',
    'encodedLength="4"',
    malformed_zlib
  )
  short_payload <- test_mzml_array_node(mz = 100, intensity = 2)
  zero_mz <- as.character(test_mzml_array_node(mz = 0, intensity = 1))
  negative_intensity <- as.character(test_mzml_array_node(
    mz = 100,
    intensity = -1
  ))

  decode <- function(fragment, n = 2L) {
    doc <- xml2::read_xml(paste0(
      '<mzML xmlns="http://psi.hupo.org/ms/mzml"><spectrum ',
      'defaultArrayLength="',
      n,
      '">',
      fragment,
      "</spectrum></mzML>"
    ))
    .mzml_arrays(
      xml2::xml_find_first(
        doc,
        "/m:mzML/m:spectrum/m:binaryDataArrayList",
        .mzml_ns
      ),
      as.integer(n)
    )
  }

  expect_error(decode(malformed_base64), "base64")
  expect_error(decode(bad_length), "encodedLength")
  expect_error(decode(malformed_zlib), "compression")
  expect_error(decode(as.character(short_payload), n = 2L), "decoded payload")
  expect_error(decode(zero_mz, n = 1L), "positive")
  expect_error(decode(negative_intensity, n = 1L), "non-negative")
})

test_that("mzML arrays handle empty zlib arrays, 32-bit integer intensity, and reject numpress", {
  skip_if_not_installed("xml2")

  # Empty array with zlib CV term and empty <binary/> (as emitted by CompassXport)
  empty_zlib_doc <- xml2::read_xml(paste0(
    '<mzML xmlns="http://psi.hupo.org/ms/mzml"><spectrum defaultArrayLength="0">',
    '<binaryDataArrayList count="2">',
    '<binaryDataArray encodedLength="0">',
    '<cvParam cvRef="MS" accession="MS:1000514" unitCvRef="MS" unitAccession="MS:1000040"/>',
    '<cvParam cvRef="MS" accession="MS:1000521"/>',
    '<cvParam cvRef="MS" accession="MS:1000574"/>',
    '<binary/></binaryDataArray>',
    '<binaryDataArray encodedLength="0">',
    '<cvParam cvRef="MS" accession="MS:1000515" unitCvRef="MS" unitAccession="MS:1000131"/>',
    '<cvParam cvRef="MS" accession="MS:1000521"/>',
    '<cvParam cvRef="MS" accession="MS:1000574"/>',
    '<binary/></binaryDataArray>',
    '</binaryDataArrayList></spectrum></mzML>'
  ))
  res_empty <- .mzml_arrays(
    xml2::xml_find_first(
      empty_zlib_doc,
      "/m:mzML/m:spectrum/m:binaryDataArrayList",
      .mzml_ns
    ),
    0L
  )
  expect_identical(nrow(res_empty), 0L)

  # 32-bit integer intensity with missing intensity unit -> NA_character_
  mz_b64 <- gsub(
    "[\r\n]",
    "",
    jsonlite::base64_enc(writeBin(
      c(100, 200),
      raw(),
      size = 8,
      endian = "little"
    ))
  )
  int_b64 <- gsub(
    "[\r\n]",
    "",
    jsonlite::base64_enc(writeBin(
      c(10L, 25L),
      raw(),
      size = 4,
      endian = "little"
    ))
  )
  int32_doc <- xml2::read_xml(paste0(
    '<mzML xmlns="http://psi.hupo.org/ms/mzml"><spectrum defaultArrayLength="2">',
    '<binaryDataArrayList count="2">',
    '<binaryDataArray encodedLength="',
    nchar(mz_b64, type = "bytes"),
    '">',
    '<cvParam cvRef="MS" accession="MS:1000514" unitCvRef="MS" unitAccession="MS:1000040"/>',
    '<cvParam cvRef="MS" accession="MS:1000523"/>',
    '<cvParam cvRef="MS" accession="MS:1000576"/>',
    '<binary>',
    mz_b64,
    '</binary></binaryDataArray>',
    '<binaryDataArray encodedLength="',
    nchar(int_b64, type = "bytes"),
    '">',
    '<cvParam cvRef="MS" accession="MS:1000515"/>',
    '<cvParam cvRef="MS" accession="MS:1000519"/>',
    '<cvParam cvRef="MS" accession="MS:1000576"/>',
    '<binary>',
    int_b64,
    '</binary></binaryDataArray>',
    '</binaryDataArrayList></spectrum></mzML>'
  ))
  res_int <- .mzml_arrays_with_unit(
    xml2::xml_find_first(
      int32_doc,
      "/m:mzML/m:spectrum/m:binaryDataArrayList",
      .mzml_ns
    ),
    2L
  )
  expect_identical(res_int$spectrum$value, c(10L, 25L))
  expect_true(is.na(res_int$value_unit))

  # Numpress fails with explicit adapter guidance
  numpress_doc <- xml2::read_xml(paste0(
    '<mzML xmlns="http://psi.hupo.org/ms/mzml"><spectrum defaultArrayLength="1">',
    '<binaryDataArrayList count="2">',
    '<binaryDataArray encodedLength="4">',
    '<cvParam cvRef="MS" accession="MS:1000514" unitCvRef="MS" unitAccession="MS:1000040"/>',
    '<cvParam cvRef="MS" accession="MS:1002312"/>',
    '<binary>AAAA</binary></binaryDataArray>',
    '<binaryDataArray encodedLength="4">',
    '<cvParam cvRef="MS" accession="MS:1000515" unitCvRef="MS" unitAccession="MS:1000131"/>',
    '<cvParam cvRef="MS" accession="MS:1002313"/>',
    '<binary>AAAA</binary></binaryDataArray>',
    '</binaryDataArrayList></spectrum></mzML>'
  ))
  expect_error(
    .mzml_arrays(
      xml2::xml_find_first(
        numpress_doc,
        "/m:mzML/m:spectrum/m:binaryDataArrayList",
        .mzml_ns
      ),
      1L
    ),
    "MS-Numpress"
  )
})
