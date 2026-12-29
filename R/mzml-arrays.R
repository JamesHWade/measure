# Decode the supported mzML binaryDataArrayList representation.

.mzml_arrays <- function(node, n, groups = list(), strict_ms1 = FALSE) {
  .mzml_arrays_with_unit(
    node = node,
    n = n,
    groups = groups,
    strict_ms1 = strict_ms1
  )$spectrum
}

.mzml_arrays_with_unit <- function(
  node,
  n,
  groups = list(),
  strict_ms1 = FALSE
) {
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
    decoded[[i]] <- .mzml_arrays_decode(
      arrays[[i]],
      n,
      i,
      groups = groups,
      strict_ms1 = strict_ms1
    )
    roles[[i]] <- decoded[[i]]$role
  }

  if (!setequal(roles, c("mz", "intensity"))) {
    cli::cli_abort(
      "mzML binary arrays must contain one m/z array and one intensity array."
    )
  }

  mz <- decoded[[match("mz", roles)]]$values
  intensity_entry <- decoded[[match("intensity", roles)]]
  intensity <- intensity_entry$values
  if (!all(is.finite(mz)) || any(mz <= 0)) {
    cli::cli_abort("mzML m/z values must be finite and strictly positive.")
  }
  if (!all(is.finite(intensity)) || any(intensity < 0)) {
    cli::cli_abort("mzML intensity values must be finite and non-negative.")
  }

  list(
    spectrum = new_measure_tbl(mz, intensity),
    value_unit = intensity_entry$unit
  )
}

.mzml_arrays_decode <- function(
  node,
  n,
  index,
  groups = list(),
  strict_ms1 = FALSE
) {
  allowed_children <- if (strict_ms1) {
    c("cvParam", "binary")
  } else {
    c("cvParam", "referenceableParamGroupRef", "binary")
  }
  children <- xml2::xml_name(xml2::xml_children(node))
  if (!all(children %in% allowed_children)) {
    cli::cli_abort(
      "mzML binaryDataArray {.field {index}} contains an unsupported child element."
    )
  }

  cv <- .mzml_cv_params(node, groups)
  if (!length(cv$accession)) {
    cli::cli_abort(
      "mzML binaryDataArray {.field {index}} must declare its CV parameters."
    )
  }
  cv_ref <- cv$cv_ref
  accession <- cv$accession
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

  numpress <- c(
    "MS:1002312",
    "MS:1002313",
    "MS:1002314",
    "MS:1002746",
    "MS:1002747",
    "MS:1002748"
  )
  if (any(accession %in% numpress)) {
    cli::cli_abort(
      "mzML binaryDataArray {.field {index}} uses MS-Numpress compression, which requires an optional Spectra/mzR adapter."
    )
  }

  precision_accs <- if (strict_ms1) {
    c("MS:1000521", "MS:1000523")
  } else {
    c("MS:1000519", "MS:1000521", "MS:1000523")
  }
  known <- c(
    "MS:1000514", # m/z array
    "MS:1000515", # intensity array
    precision_accs,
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
  precision_index <- which(accession %in% precision_accs)
  compression_index <- which(accession %in% c("MS:1000574", "MS:1000576"))
  if (length(role_index) != 1L) {
    cli::cli_abort(
      "mzML binaryDataArray {.field {index}} must declare exactly one supported array role."
    )
  }
  if (length(precision_index) != 1L) {
    cli::cli_abort(
      "mzML binaryDataArray {.field {index}} must declare exactly one supported numeric encoding."
    )
  }
  if (length(compression_index) != 1L) {
    cli::cli_abort(
      "mzML binaryDataArray {.field {index}} must declare exactly one compression mode."
    )
  }
  role_accession <- accession[[role_index]]
  unit_cv_ref <- cv$unit_cv_ref[[role_index]]
  unit_accession <- cv$unit_accession[[role_index]]
  unit_label <- NA_character_

  if (role_accession == "MS:1000514") {
    if (
      !identical(unit_cv_ref, "MS") ||
        !identical(unit_accession, "MS:1000040")
    ) {
      cli::cli_abort(
        "mzML binaryDataArray {.field {index}} has an incorrect unit for its array role."
      )
    }
    unit_label <- "m/z"
  } else {
    if (strict_ms1) {
      if (
        !identical(unit_cv_ref, "MS") ||
          !identical(unit_accession, "MS:1000131")
      ) {
        cli::cli_abort(
          "mzML binaryDataArray {.field {index}} has an incorrect unit for its array role."
        )
      }
      unit_label <- "counts"
    } else if (is.na(unit_accession) && is.na(unit_cv_ref)) {
      unit_label <- NA_character_
    } else if (identical(unit_cv_ref, "MS")) {
      intensity_map <- c(
        "MS:1000131" = "counts",
        "MS:1000132" = "percent_base_peak",
        "MS:1000905" = "percent_base_peak_x100"
      )
      if (!unit_accession %in% names(intensity_map)) {
        cli::cli_abort(
          "mzML binaryDataArray {.field {index}} has an unsupported intensity unit {.val {unit_accession}}."
        )
      }
      unit_label <- unname(intensity_map[[unit_accession]])
    } else {
      cli::cli_abort(
        "mzML binaryDataArray {.field {index}} has an incorrect unit for its array role."
      )
    }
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
    if (n == 0L && length(raw_payload) == 0L) {
      payload <- raw()
    } else {
      payload <- tryCatch(
        memDecompress(raw_payload, type = "gzip"),
        error = function(e) {
          cli::cli_abort(
            "mzML binaryDataArray {.field {index}} has malformed zlib compression: {conditionMessage(e)}."
          )
        }
      )
    }
  } else {
    payload <- raw_payload
  }

  prec_acc <- accession[[precision_index]]
  width <- if (prec_acc == "MS:1000523") 8 else 4
  what <- if (prec_acc == "MS:1000519") "integer" else "numeric"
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
    if (identical(what, "integer")) integer() else double()
  } else {
    tryCatch(
      readBin(
        payload,
        what = what,
        n = n,
        size = width,
        endian = "little"
      ),
      error = function(e) {
        cli::cli_abort(
          "mzML binaryDataArray {.field {index}} could not be decoded as little-endian values: {conditionMessage(e)}."
        )
      }
    )
  }

  list(
    role = if (role_accession == "MS:1000514") "mz" else "intensity",
    unit = unit_label,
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
