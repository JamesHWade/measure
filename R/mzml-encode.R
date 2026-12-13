# Encode the supported centroid-MS1 acquisition subset as mzML 1.1.0.

.mzml_encode <- function(stream, scans, sample_id, source_sha256) {
  ids <- list(
    sample = "measure_sample",
    software = "measure",
    instrument = "measure_instrument",
    processing = "measure_conversion",
    run = "measure_run"
  )
  root <- xml2::xml_new_root(
    "mzML",
    version = "1.1.0",
    xmlns = "http://psi.hupo.org/ms/mzml"
  )

  cv_list <- xml2::xml_add_child(root, "cvList", count = "2")
  xml2::xml_add_child(
    cv_list,
    "cv",
    id = "MS",
    fullName = "PSI-MS",
    URI = "https://purl.obolibrary.org/obo/ms.obo"
  )
  xml2::xml_add_child(
    cv_list,
    "cv",
    id = "UO",
    fullName = "Unit Ontology",
    URI = "https://purl.obolibrary.org/obo/uo.obo"
  )

  file_description <- xml2::xml_add_child(root, "fileDescription")
  file_content <- xml2::xml_add_child(file_description, "fileContent")
  .mzml_cv(file_content, "MS:1000579", "MS1 spectrum")
  .mzml_cv(file_content, "MS:1000127", "centroid spectrum")

  sample_list <- xml2::xml_add_child(root, "sampleList", count = "1")
  xml2::xml_add_child(sample_list, "sample", id = ids$sample, name = sample_id)

  software_list <- xml2::xml_add_child(root, "softwareList", count = "1")
  software <- xml2::xml_add_child(
    software_list,
    "software",
    id = ids$software,
    version = as.character(utils::packageVersion("measure"))
  )
  .mzml_cv(software, "MS:1001457", "data processing software")

  instrument_list <- xml2::xml_add_child(
    root,
    "instrumentConfigurationList",
    count = "1"
  )
  instrument <- xml2::xml_add_child(
    instrument_list,
    "instrumentConfiguration",
    id = ids$instrument
  )
  # No instrument model is declared in the acquisition.
  .mzml_cv(instrument, "MS:1000031", "instrument model")

  processing_list <- xml2::xml_add_child(
    root,
    "dataProcessingList",
    count = "1"
  )
  processing <- xml2::xml_add_child(
    processing_list,
    "dataProcessing",
    id = ids$processing
  )
  processing_method <- xml2::xml_add_child(
    processing,
    "processingMethod",
    order = "1",
    softwareRef = ids$software
  )
  .mzml_cv(processing_method, "MS:1000544", "Conversion to mzML")

  run <- xml2::xml_add_child(
    root,
    "run",
    id = ids$run,
    defaultInstrumentConfigurationRef = ids$instrument,
    sampleRef = ids$sample
  )
  run_values <- c(
    injection_id = stream$injection_id[[1L]],
    channel_id = stream$channel_id[[1L]],
    stream_id = stream$stream_id[[1L]],
    source_id = stream$source_id[[1L]],
    source_sha256 = source_sha256
  )
  for (field in names(run_values)) {
    if (!is.na(run_values[[field]])) {
      xml2::xml_add_child(
        run,
        "userParam",
        name = paste0("measure:", field),
        value = run_values[[field]]
      )
    }
  }

  spectrum_list <- xml2::xml_add_child(
    run,
    "spectrumList",
    count = as.character(nrow(scans)),
    defaultDataProcessingRef = ids$processing
  )
  for (i in seq_len(nrow(scans))) {
    .mzml_encode_spectrum(
      spectrum_list,
      scans[i, , drop = FALSE],
      i,
      stream$time_unit[[1L]]
    )
  }

  charToRaw(enc2utf8(as.character(root)))
}

.mzml_cv <- function(parent, accession, name, ...) {
  xml2::xml_add_child(
    parent,
    "cvParam",
    cvRef = "MS",
    accession = accession,
    name = name,
    ...
  )
}

.mzml_encode_spectrum <- function(spectrum_list, scan, index, time_unit) {
  measure <- scan$.measures[[1L]]
  spectrum <- xml2::xml_add_child(
    spectrum_list,
    "spectrum",
    id = scan$scan_id[[1L]],
    index = as.character(index - 1L),
    defaultArrayLength = as.character(nrow(measure))
  )
  .mzml_cv(spectrum, "MS:1000579", "MS1 spectrum")
  .mzml_cv(spectrum, "MS:1000511", "ms level", value = "1")
  .mzml_cv(spectrum, "MS:1000127", "centroid spectrum")
  positive <- scan$polarity[[1L]] == "positive"
  .mzml_cv(
    spectrum,
    if (positive) "MS:1000130" else "MS:1000129",
    if (positive) "positive scan" else "negative scan"
  )
  if (!is.na(scan$source_scan_id[[1L]])) {
    xml2::xml_add_child(
      spectrum,
      "userParam",
      name = "measure:source_scan_id",
      value = scan$source_scan_id[[1L]]
    )
  }

  scan_list <- xml2::xml_add_child(spectrum, "scanList", count = "1")
  .mzml_cv(scan_list, "MS:1000795", "no combination")
  scan_node <- xml2::xml_add_child(scan_list, "scan")
  minutes <- time_unit == "min"
  .mzml_cv(
    scan_node,
    "MS:1000016",
    "scan start time",
    value = .record_format_double(scan$retention_time[[1L]]),
    unitCvRef = "UO",
    unitAccession = if (minutes) "UO:0000031" else "UO:0000010",
    unitName = if (minutes) "minute" else "second"
  )

  arrays <- xml2::xml_add_child(spectrum, "binaryDataArrayList", count = "2")
  .mzml_encode_array(arrays, "mz", as.double(measure$location))
  .mzml_encode_array(arrays, "intensity", as.double(measure$value))
  invisible(spectrum)
}

.mzml_encode_array <- function(parent, role, values) {
  payload <- writeBin(values, raw(), size = 8L, endian = "little")
  encoded <- gsub("[\r\n]", "", jsonlite::base64_enc(payload))
  array <- xml2::xml_add_child(
    parent,
    "binaryDataArray",
    encodedLength = as.character(nchar(encoded, type = "bytes"))
  )
  if (role == "mz") {
    .mzml_cv(
      array,
      "MS:1000514",
      "m/z array",
      unitCvRef = "MS",
      unitAccession = "MS:1000040",
      unitName = "m/z"
    )
  } else {
    .mzml_cv(
      array,
      "MS:1000515",
      "intensity array",
      unitCvRef = "MS",
      unitAccession = "MS:1000131",
      unitName = "number of counts"
    )
  }
  .mzml_cv(array, "MS:1000523", "64-bit float")
  .mzml_cv(array, "MS:1000576", "no compression")
  binary <- xml2::xml_add_child(array, "binary")
  xml2::xml_set_text(binary, encoded)
  invisible(array)
}
