# Decode the narrowly supported mzML binaryDataArrayList representation.

.mzml_arrays <- function(node, n) {
  if (!requireNamespace("xml2", quietly = TRUE)) {
    cli::cli_abort(
      "Reading mzML binary arrays requires the {.pkg xml2} package."
    )
  }

  if (
    !inherits(node, "xml_node") ||
      !identical(xml2::xml_name(node), "binaryDataArrayList")
  ) {
    cli::cli_abort("{.arg node} must be one XML binaryDataArrayList node.")
  }
  if (
    !is.integer(n) ||
      length(n) != 1L ||
      is.na(n) ||
      n < 0L
  ) {
    cli::cli_abort(
      "{.arg n} must be one non-negative integer defaultArrayLength."
    )
  }

  count <- .mzml_count(node)
  if (!identical(count, 2L)) {
    cli::cli_abort("mzML binaryDataArrayList count must be exactly 2.")
  }

  arrays <- xml2::xml_find_all(node, "./m:binaryDataArray", .mzml_ns)
  if (length(arrays) != 2L) {
    cli::cli_abort(
      "mzML binaryDataArrayList count must match exactly two binaryDataArray children."
    )
  }

  decoded <- vector("list", length(arrays))
  roles <- character(length(arrays))
  for (i in seq_along(arrays)) {
    decoded[[i]] <- .mzml_arrays_decode(arrays[[i]], n, i)
    roles[[i]] <- decoded[[i]]$role
  }

  if (!setequal(roles, c("mz", "intensity"))) {
    cli::cli_abort(
      "mzML binary arrays must contain one m/z array and one intensity array."
    )
  }

  mz <- decoded[[match("mz", roles)]]$values
  intensity <- decoded[[match("intensity", roles)]]$values
  if (!all(is.finite(mz)) || any(mz <= 0)) {
    cli::cli_abort("mzML m/z values must be finite and strictly positive.")
  }
  if (!all(is.finite(intensity)) || any(intensity < 0)) {
    cli::cli_abort("mzML intensity values must be finite and non-negative.")
  }

  new_measure_tbl(mz, intensity)
}

.mzml_arrays_decode <- function(node, n, index) {
  children <- xml2::xml_name(xml2::xml_children(node))
  if (!all(children %in% c("cvParam", "binary"))) {
    cli::cli_abort(
      "mzML binaryDataArray {.field {index}} contains an unsupported child element."
    )
  }

  cv <- xml2::xml_find_all(node, "./m:cvParam", .mzml_ns)
  if (!length(cv)) {
    cli::cli_abort(
      "mzML binaryDataArray {.field {index}} must declare its CV parameters."
    )
  }
  cv_ref <- xml2::xml_attr(cv, "cvRef")
  accession <- xml2::xml_attr(cv, "accession")
  if (
    anyNA(cv_ref) ||
      anyNA(accession) ||
      !all(nzchar(cv_ref)) ||
      !all(nzchar(accession)) ||
      any(cv_ref != "MS")
  ) {
    cli::cli_abort(
      "mzML binaryDataArray {.field {index}} CV parameters must use cvRef='MS' and an accession."
    )
  }

  known <- c(
    "MS:1000514", # m/z array
    "MS:1000515", # intensity array
    "MS:1000521", # 32-bit float
    "MS:1000523", # 64-bit float
    "MS:1000574", # zlib compression
    "MS:1000576" # no compression
  )
  if (!all(accession %in% known)) {
    unsupported <- unique(accession[!accession %in% known])
    cli::cli_abort(
      "mzML binaryDataArray {.field {index}} contains unsupported CV accession(s): {.val {unsupported}}."
    )
  }
  if (anyDuplicated(accession)) {
    cli::cli_abort(
      "mzML binaryDataArray {.field {index}} contains duplicate encoding or array CV parameters."
    )
  }

  role_index <- which(accession %in% c("MS:1000514", "MS:1000515"))
  precision_index <- which(accession %in% c("MS:1000521", "MS:1000523"))
  compression_index <- which(accession %in% c("MS:1000574", "MS:1000576"))
  if (length(role_index) != 1L) {
    cli::cli_abort(
      "mzML binaryDataArray {.field {index}} must declare exactly one supported array role."
    )
  }
  if (length(precision_index) != 1L) {
    cli::cli_abort(
      "mzML binaryDataArray {.field {index}} must declare exactly one 32- or 64-bit float precision."
    )
  }
  if (length(compression_index) != 1L) {
    cli::cli_abort(
      "mzML binaryDataArray {.field {index}} must declare exactly one compression mode."
    )
  }
  role_cv <- cv[[role_index]]
  role_accession <- accession[[role_index]]
  expected_unit <- if (role_accession == "MS:1000514") {
    "MS:1000040"
  } else {
    "MS:1000131"
  }
  unit_cv_ref <- xml2::xml_attr(role_cv, "unitCvRef")
  unit_accession <- xml2::xml_attr(role_cv, "unitAccession")
  if (
    !identical(unit_cv_ref, "MS") || !identical(unit_accession, expected_unit)
  ) {
    cli::cli_abort(
      "mzML binaryDataArray {.field {index}} has an incorrect unit for its array role."
    )
  }

  binary <- xml2::xml_find_all(node, "./m:binary", .mzml_ns)
  if (length(binary) != 1L || xml2::xml_length(binary[[1L]]) != 0L) {
    cli::cli_abort(
      "mzML binaryDataArray {.field {index}} must contain exactly one text-only binary element."
    )
  }
  if (!is.na(xml2::xml_attr(node, "arrayLength"))) {
    cli::cli_abort(
      "mzML binaryDataArray {.field {index}} must not override defaultArrayLength with arrayLength."
    )
  }
  encoded_length <- .mzml_count(node, name = "encodedLength")
  encoded <- xml2::xml_text(binary[[1L]])
  raw_payload <- .mzml_arrays_base64(encoded, encoded_length, index)

  if (accession[[compression_index]] == "MS:1000574") {
    payload <- tryCatch(
      memDecompress(raw_payload, type = "gzip"),
      error = function(e) {
        cli::cli_abort(
          "mzML binaryDataArray {.field {index}} has malformed zlib compression: {conditionMessage(e)}."
        )
      }
    )
  } else {
    payload <- raw_payload
  }

  width <- if (accession[[precision_index]] == "MS:1000521") 4 else 8
  expected_bytes <- as.double(n) * width
  if (!is.finite(expected_bytes) || expected_bytes > .Machine$integer.max) {
    cli::cli_abort("mzML defaultArrayLength is too large to decode safely.")
  }
  if (length(payload) != expected_bytes) {
    cli::cli_abort(
      "mzML binaryDataArray {.field {index}} decoded payload has {length(payload)} bytes; expected {expected_bytes}."
    )
  }

  values <- if (n == 0L) {
    double()
  } else {
    tryCatch(
      readBin(
        payload,
        what = "numeric",
        n = n,
        size = width,
        endian = "little"
      ),
      error = function(e) {
        cli::cli_abort(
          "mzML binaryDataArray {.field {index}} could not be decoded as little-endian floats: {conditionMessage(e)}."
        )
      }
    )
  }

  list(
    role = if (role_accession == "MS:1000514") "mz" else "intensity",
    values = values
  )
}

.mzml_arrays_base64 <- function(encoded, encoded_length, index) {
  if (
    length(encoded) != 1L ||
      is.na(encoded) ||
      nchar(encoded, type = "bytes") != encoded_length
  ) {
    cli::cli_abort(
      "mzML binaryDataArray {.field {index}} encodedLength does not match its base64 text."
    )
  }
  if (
    nchar(encoded, type = "bytes") %% 4L != 0L ||
      !grepl("^[A-Za-z0-9+/]*={0,2}$", encoded, perl = TRUE)
  ) {
    cli::cli_abort(
      "mzML binaryDataArray {.field {index}} contains non-canonical base64 text."
    )
  }

  decoded <- tryCatch(
    jsonlite::base64_dec(encoded),
    error = function(e) {
      cli::cli_abort(
        "mzML binaryDataArray {.field {index}} contains invalid base64 text: {conditionMessage(e)}."
      )
    }
  )
  # jsonlite wraps long output. Strip only its line breaks before comparing.
  canonical <- gsub("[\r\n]", "", jsonlite::base64_enc(decoded))
  if (!identical(canonical, encoded)) {
    cli::cli_abort(
      "mzML binaryDataArray {.field {index}} contains non-canonical base64 padding."
    )
  }
  decoded
}
