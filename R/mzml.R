#' Import an MS run from mzML
#'
#' Read an unindexed or indexed mzML 1.1.0 run from a trusted local file.
#' Supply the experimental identifiers explicitly. Requires the optional
#' package xml2. Use [measure_ms_trace()] to calculate centroid TIC and XIC
#' values, [measure_ms_targets()] to examine candidate MS1 ions, and
#' [measure_get_ms_metadata()] to inspect extracted instrument context and
#' MS/MS precursor metadata.
#'
#' @param path Path to an uncompressed local mzML file.
#' @param sample_id,injection_id,channel_id,stream_id,source_id Single nonblank
#'   character identifiers for the sample, injection, detector, stream and file.
#' @param max_bytes Maximum input file size in bytes. Defaults to 64 MiB.
#'   This in-memory reader also limits the run to ten million declared
#'   points. Neither limit bounds the memory needed for decompression.
#' @param schema Optional local path to the unmodified
#'   [HUPO-PSI mzML 1.1.0 schema](https://raw.githubusercontent.com/HUPO-PSI/mzML/47c499dad822c63e86c0c2d030ccfffa9f6c28f5/schema/schema_1.1/mzML1.1.0.xsd).
#'   The SHA-256 of this file is checked before parsing. For `<indexedmzML>`
#'   inputs, the inner `<mzML>` element is validated against this schema.
#'   With `NULL` (the default), only the reader's mzML 1.1.0 profile checks
#'   are applied.
#' @param profile Validation profile to enforce:
#'   - `"general"` (default): accepts unindexed `<mzML>` and `<indexedmzML>`
#'     version 1.1.0, resolves `<referenceableParamGroupRef>`, preserves mixed
#'     polarities, MS1 and MSn spectra (`ms_level >= 1`), centroid/profile/
#'     unknown spectrum representations, `<precursorList>` metadata, and
#'     non-generic `<instrumentConfiguration>` metadata. Any `<chromatogramList>`
#'     alongside a non-empty `<spectrumList>` is omitted and recorded in the
#'     parser declaration.
#'   - `"centroid_ms1"`: restricts import to unindexed mzML 1.1.0 containing
#'     only acquired centroid MS1 spectra in one polarity with counts intensity
#'     units and no `<referenceableParamGroupRef>`, `<chromatogramList>`, or
#'     `<precursorList>`.
#'
#' @details
#' Each spectrum must declare a valid MS level (`>= 1`), one scan start time
#' (seconds or minutes, consistent across the run), and exactly two binary
#' arrays (m/z and intensity). Arrays support little-endian 32- or 64-bit
#' floating point and 32-bit signed integers, with zlib or no compression.
#' Numpress compression, `<productList>`, chromatogram-only MRM/SRM files
#' without spectra, and `mzXML` are outside this profile (use an optional
#' external adapter such as Bioconductor `Spectra`/`mzR` in `measure.ms`).
#'
#' Profile spectra and spectra without a declared centroid/profile CV term are
#' retained as raw coordinates; [measure_ms_trace()] refuses centroid
#' summation on them. Broadband MS/MS spectra that encode `selected ion m/z`
#' as `0` retain `NA_real_` in `precursors$selected_ion_mz` and record that
#' handling in the parser declaration.
#'
#' The schema checks document structure and references. It does not establish
#' that controlled vocabulary terms or numerical observations are correct. The
#' reader never downloads a schema or follows a document's schema URL.
#'
#' @return A [measure_acquisition()] with the SHA-256 of the input bytes, a
#'   [measure_parser()] declaration, and (when non-empty instrument context or
#'   precursor metadata is present) attached [measure_ms_metadata()]. Both scan
#'   identifiers retain the spectrum ID verbatim. The zero-based spectrum index
#'   becomes a one-based scan index. Source rows count points from one across
#'   spectra in file order. They do not refer to XML lines. Saturation stays
#'   unknown. Keep the source file for full instrument settings and processing
#'   history.
#' @examplesIf requireNamespace("xml2", quietly = TRUE)
#' path <- system.file("extdata", "centroid-ms1.mzML", package = "measure")
#' run <- measure_read_mzml(path, "mix", "inj-1", "ms", "ms1", "file-1")
#' measure_ms_trace(run, "ms1", "positive", 1L, c(99.99, 100.01))
#' @references [HUPO PSI mass spectrometry standards](https://www.psidev.info/mzML)
#' @export
measure_read_mzml <- function(
  path,
  sample_id,
  injection_id,
  channel_id,
  stream_id,
  source_id,
  max_bytes = 64 * 1024^2,
  schema = NULL,
  profile = c("general", "centroid_ms1")
) {
  rlang::check_installed("xml2", reason = "to read mzML files")
  profile <- rlang::arg_match(profile)
  ids <- list(
    sample_id = sample_id,
    injection_id = injection_id,
    channel_id = channel_id,
    stream_id = stream_id,
    source_id = source_id
  )
  for (field in names(ids)) {
    .ms_trace_validate_text_selector(ids[[field]], field)
  }
  bytes <- .record_read_raw(path, max_bytes)
  sha <- digest::digest(bytes, algo = "sha256", serialize = FALSE)
  parsed <- .mzml_run(bytes, schema = schema, profile = profile)
  record <- measure_record(
    samples = tibble::tibble(sample_id = sample_id),
    injections = tibble::tibble(
      injection_id = injection_id,
      sample_id = sample_id
    ),
    channels = tibble::tibble(channel_id = channel_id),
    sources = tibble::tibble(
      source_id = source_id,
      source_name = basename(path),
      source_sha256 = sha
    )
  )
  streams <- tibble::tibble(
    stream_id = stream_id,
    injection_id = injection_id,
    channel_id = channel_id,
    source_id = source_id,
    kind = "ms",
    time_unit = parsed$unit,
    mz_unit = "m/z",
    value_name = "intensity",
    value_unit = parsed$value_unit
  )
  parsed$scans$stream_id <- stream_id
  acquisition <- measure_acquisition(record, streams, parsed$scans)

  omitted <- c(
    "Full instrument, sample and source file metadata",
    "Processing history and acquisition settings",
    "Reported TIC, base peak and other spectrum summaries",
    if (parsed$indexed) {
      "Indexed mzML byte-offset indexList and fileChecksum"
    },
    if (parsed$n_chromatograms > 0L) {
      paste0(
        "Chromatogram list (",
        parsed$n_chromatograms,
        if (parsed$n_chromatograms == 1L) " chromatogram" else " chromatograms",
        ") omitted"
      )
    },
    if (!is.null(parsed$instrument_conflict_note)) {
      parsed$instrument_conflict_note
    }
  )
  assumptions <- c(
    paste("XML parser: xml2", utils::packageVersion("xml2")),
    if (!is.null(schema)) {
      paste("Validated against mzML 1.1.0 XSD, SHA-256", .mzml_schema_sha256)
    },
    if (parsed$indexed) {
      "Indexed mzML wrapper (<indexedmzML>); inner <mzML> parsed sequentially without using byte offsets"
    },
    if (parsed$had_zero_selected_ion) {
      "Broadband/all-ions precursor selected ion m/z = 0 recorded as NA"
    },
    if (parsed$had_unspecified_ce_unit) {
      "Collision energy without declared unit recorded with unit 'unspecified'"
    },
    "Sample, injection, channel, stream and source IDs supplied by caller",
    "Acquired spectra in file order with one-based flattened point ordinals",
    "Saturation unknown"
  )
  source_format <- if (identical(profile, "centroid_ms1")) {
    "mzML 1.1.0 centroid MS1"
  } else if (parsed$indexed) {
    "indexedmzML 1.1.0"
  } else {
    "mzML 1.1.0"
  }

  declaration <- measure_parser_declaration(
    parser_name = "measure_read_mzml",
    parser_version = as.character(utils::packageVersion("measure")),
    source_format = source_format,
    profile = "measure-acquisition",
    source_digests = stats::setNames(sha, source_id),
    omitted_fields = omitted,
    assumptions = assumptions
  )
  acquisition <- measure_set_parser(acquisition, declaration)

  stream_ctx <- NULL
  if (!is.null(parsed$stream_context)) {
    stream_ctx <- parsed$stream_context
    stream_ctx$stream_id <- stream_id
  }
  if (!is.null(stream_ctx) || nrow(parsed$precursors) > 0L) {
    ms_meta <- measure_ms_metadata(
      stream_context = stream_ctx,
      precursors = if (nrow(parsed$precursors) > 0L) parsed$precursors else NULL
    )
    acquisition <- measure_set_ms_metadata(acquisition, ms_meta)
  }

  acquisition
}

.mzml_ns <- c(m = "http://psi.hupo.org/ms/mzml")

.mzml_one <- function(node, path) {
  nodes <- xml2::xml_find_all(node, path, .mzml_ns)
  if (length(nodes) != 1L) {
    cli::cli_abort("Expected exactly one mzML element matching {.val {path}}.")
  }
  nodes[[1L]]
}

.mzml_count <- function(node, name = "count") {
  value <- xml2::xml_attr(node, name)
  if (
    is.na(value) ||
      !grepl("^[0-9]+$", value) ||
      as.double(value) > .Machine$integer.max
  ) {
    cli::cli_abort("Invalid or missing mzML {.field {name}}.")
  }
  as.integer(value)
}

.mzml_schema_sha256 <- "141877fd774653617ad1c067533bc74d51e63fb9f19f78558faff50a3e14a206"

.mzml_validate_schema <- function(doc, schema) {
  # Accept only the standalone, pinned schema, before libxml sees any XSD.
  bytes <- .record_read_raw(schema, 128 * 1024)
  if (
    !identical(
      digest::digest(bytes, algo = "sha256", serialize = FALSE),
      .mzml_schema_sha256
    )
  ) {
    cli::cli_abort(
      "{.arg schema} must match the HUPO-PSI mzML 1.1.0 XSD (SHA-256 {.val {(.mzml_schema_sha256)}})."
    )
  }
  xsd <- xml2::read_xml(bytes, options = "NONET")
  valid <- xml2::xml_validate(doc, xsd)
  if (!isTRUE(valid)) {
    cli::cli_abort(c(
      "Document does not match the mzML 1.1.0 schema.",
      "i" = "{utils::head(attr(valid, 'errors'), 1L)}"
    ))
  }
  invisible(TRUE)
}

.mzml_extract_cv_table <- function(cv_nodes) {
  if (length(cv_nodes) == 0L) {
    return(list(
      cv_ref = character(),
      accession = character(),
      name = character(),
      value = character(),
      unit_cv_ref = character(),
      unit_accession = character(),
      unit_name = character()
    ))
  }
  list(
    cv_ref = xml2::xml_attr(cv_nodes, "cvRef"),
    accession = xml2::xml_attr(cv_nodes, "accession"),
    name = xml2::xml_attr(cv_nodes, "name"),
    value = xml2::xml_attr(cv_nodes, "value"),
    unit_cv_ref = xml2::xml_attr(cv_nodes, "unitCvRef"),
    unit_accession = xml2::xml_attr(cv_nodes, "unitAccession"),
    unit_name = xml2::xml_attr(cv_nodes, "unitName")
  )
}

.mzml_param_groups <- function(root) {
  list_nodes <- xml2::xml_find_all(
    root,
    "./m:referenceableParamGroupList",
    .mzml_ns
  )
  if (length(list_nodes) == 0L) {
    return(list())
  }
  if (length(list_nodes) > 1L) {
    cli::cli_abort("Expected at most one mzML referenceableParamGroupList.")
  }
  group_nodes <- xml2::xml_find_all(
    list_nodes[[1L]],
    "./m:referenceableParamGroup",
    .mzml_ns
  )
  expected_count <- .mzml_count(list_nodes[[1L]])
  if (length(group_nodes) != expected_count) {
    cli::cli_abort(
      "mzML referenceableParamGroupList count does not match its children."
    )
  }
  ids <- xml2::xml_attr(group_nodes, "id")
  if (anyNA(ids) || !all(nzchar(trimws(ids))) || anyDuplicated(ids)) {
    cli::cli_abort(
      "Each mzML referenceableParamGroup must have a unique, nonblank id."
    )
  }
  groups <- vector("list", length(group_nodes))
  names(groups) <- ids
  for (i in seq_along(group_nodes)) {
    nested <- xml2::xml_find_all(
      group_nodes[[i]],
      ".//m:referenceableParamGroupRef",
      .mzml_ns
    )
    if (length(nested) > 0L) {
      cli::cli_abort(
        "Nested referenceableParamGroupRef inside {.val {ids[[i]]}} is unsupported."
      )
    }
    groups[[i]] <- .mzml_extract_cv_table(
      xml2::xml_find_all(group_nodes[[i]], "./m:cvParam", .mzml_ns)
    )
  }
  groups
}

.mzml_cv_params <- function(node, groups = list()) {
  direct <- .mzml_extract_cv_table(
    xml2::xml_find_all(node, "./m:cvParam", .mzml_ns)
  )
  refs <- xml2::xml_find_all(node, "./m:referenceableParamGroupRef", .mzml_ns)
  if (length(refs) == 0L) {
    return(direct)
  }
  ref_ids <- xml2::xml_attr(refs, "ref")
  if (anyNA(ref_ids) || !all(ref_ids %in% names(groups))) {
    missing <- unique(ref_ids[is.na(ref_ids) | !ref_ids %in% names(groups)])
    cli::cli_abort(
      "Unknown mzML referenceableParamGroupRef {.val {missing}}."
    )
  }
  parts <- c(list(direct), unname(groups[ref_ids]))
  fields <- names(direct)
  out <- lapply(fields, function(f) {
    unlist(lapply(parts, `[[`, f), use.names = FALSE)
  })
  names(out) <- fields
  out
}

.mzml_extract_single_config <- function(cfg, groups) {
  cfg_cv <- .mzml_cv_params(cfg, groups)
  model_idx <- which(
    cfg_cv$cv_ref == "MS" &
      !is.na(cfg_cv$accession) &
      cfg_cv$accession != "MS:1000031" &
      (is.na(cfg_cv$value) | !nzchar(cfg_cv$value)) &
      !is.na(cfg_cv$name) &
      nzchar(trimws(cfg_cv$name))
  )
  instrument_model <- if (length(model_idx) > 0L) {
    cfg_cv$name[[model_idx[[1L]]]]
  } else {
    NA_character_
  }

  ion_map <- c(
    "MS:1000073" = "esi",
    "MS:1000398" = "nanoesi",
    "MS:1000389" = "ei",
    "MS:1000070" = "apci",
    "MS:1000382" = "appi",
    "MS:1000071" = "ci",
    "MS:1000075" = "maldi"
  )
  ionization_mode <- NA_character_
  src_nodes <- xml2::xml_find_all(
    cfg,
    "./m:componentList/m:source",
    .mzml_ns
  )
  if (length(src_nodes) > 0L) {
    src_cv <- .mzml_cv_params(src_nodes[[1L]], groups)
    known <- which(src_cv$accession %in% names(ion_map))
    if (length(known) > 0L) {
      ionization_mode <- unname(ion_map[[src_cv$accession[[known[[1L]]]]]])
    } else {
      other <- which(
        src_cv$cv_ref == "MS" &
          !is.na(src_cv$accession) &
          !src_cv$accession %in% c("MS:1000008", "MS:1000482") &
          (is.na(src_cv$value) | !nzchar(src_cv$value)) &
          !is.na(src_cv$name) &
          nzchar(trimws(src_cv$name))
      )
      if (length(other) > 0L) {
        ionization_mode <- src_cv$name[[other[[1L]]]]
      }
    }
  }

  analyzer <- NA_character_
  ana_nodes <- xml2::xml_find_all(
    cfg,
    "./m:componentList/m:analyzer",
    .mzml_ns
  )
  if (length(ana_nodes) > 0L) {
    ana_names <- character()
    for (an in ana_nodes) {
      an_cv <- .mzml_cv_params(an, groups)
      idx <- which(
        an_cv$cv_ref == "MS" &
          !is.na(an_cv$accession) &
          an_cv$accession != "MS:1000443" &
          (is.na(an_cv$value) | !nzchar(an_cv$value)) &
          !is.na(an_cv$name) &
          nzchar(trimws(an_cv$name))
      )
      if (length(idx) > 0L) {
        ana_names <- c(ana_names, an_cv$name[[idx[[1L]]]])
      }
    }
    ana_names <- unique(ana_names)
    if (length(ana_names) > 0L) {
      analyzer <- paste(ana_names, collapse = " / ")
    }
  }

  list(
    ionization_mode = ionization_mode,
    instrument_model = instrument_model,
    analyzer = analyzer
  )
}

.mzml_parse_instrument_context <- function(root, run, groups, scan_refs) {
  cfg_list <- xml2::xml_find_all(
    root,
    "./m:instrumentConfigurationList/m:instrumentConfiguration",
    .mzml_ns
  )
  if (length(cfg_list) == 0L) {
    return(list(stream_context = NULL, conflict_note = NULL))
  }
  cfg_ids <- xml2::xml_attr(cfg_list, "id")
  default_ref <- xml2::xml_attr(run, "defaultInstrumentConfigurationRef")
  if (is.na(default_ref) || !nzchar(trimws(default_ref))) {
    default_ref <- if (length(cfg_list) == 1L) cfg_ids[[1L]] else NA_character_
  }

  effective_refs <- ifelse(is.na(scan_refs), default_ref, scan_refs)
  used_refs <- unique(effective_refs)
  if (
    length(used_refs) == 0L ||
      anyNA(used_refs) ||
      !all(used_refs %in% cfg_ids)
  ) {
    return(list(
      stream_context = NULL,
      conflict_note = "Scan instrumentConfigurationRef values could not be resolved to a single instrument configuration; stream instrument metadata omitted"
    ))
  }

  configs <- lapply(used_refs, function(ref) {
    .mzml_extract_single_config(cfg_list[[match(ref, cfg_ids)]], groups)
  })
  fields <- c("ionization_mode", "instrument_model", "analyzer")
  resolved <- stats::setNames(rep(NA_character_, length(fields)), fields)
  conflicting <- character()
  for (field in fields) {
    vals <- vapply(configs, `[[`, character(1), field)
    uniq <- unique(vals)
    if (length(uniq) == 1L) {
      resolved[[field]] <- uniq[[1L]]
    } else {
      conflicting <- c(conflicting, field)
    }
  }

  conflict_note <- if (length(conflicting) > 0L) {
    paste0(
      "Conflicting scan instrumentConfigurationRef values across scans; omitted stream context field(s): ",
      paste(conflicting, collapse = ", ")
    )
  } else {
    NULL
  }

  if (all(is.na(resolved))) {
    return(list(stream_context = NULL, conflict_note = conflict_note))
  }

  list(
    stream_context = tibble::tibble(
      stream_id = NA_character_,
      ionization_mode = unname(resolved[["ionization_mode"]]),
      instrument_model = unname(resolved[["instrument_model"]]),
      analyzer = unname(resolved[["analyzer"]])
    ),
    conflict_note = conflict_note
  )
}

.mzml_run <- function(bytes, schema = NULL, profile = "general") {
  strict_ms1 <- identical(profile, "centroid_ms1")
  if (
    any(bytes == as.raw(0)) ||
      grepl("<!DOCTYPE", rawToChar(bytes), fixed = TRUE, useBytes = TRUE)
  ) {
    cli::cli_abort(
      "mzML files with NUL bytes or document type declarations are unsupported."
    )
  }
  doc <- xml2::read_xml(bytes, options = "NONET")
  top_name <- xml2::xml_name(doc)
  indexed <- identical(top_name, "indexedmzML")
  if (indexed && strict_ms1) {
    cli::cli_abort("Only unindexed mzML version 1.1.0 is supported.")
  }
  if (indexed) {
    root <- .mzml_one(doc, "/m:indexedmzML/m:mzML")
  } else if (identical(top_name, "mzML")) {
    root <- .mzml_one(doc, "/m:mzML")
  } else {
    cli::cli_abort(
      "Expected an mzML or indexedmzML root element, not {.field {top_name}}."
    )
  }

  if (!is.null(schema)) {
    validate_doc <- if (indexed) {
      xml2::read_xml(as.character(root), options = "NONET")
    } else {
      doc
    }
    .mzml_validate_schema(validate_doc, schema)
  }

  if (!identical(xml2::xml_attr(root, "version"), "1.1.0")) {
    if (strict_ms1) {
      cli::cli_abort("Only unindexed mzML version 1.1.0 is supported.")
    }
    cli::cli_abort("Only mzML version 1.1.0 is supported.")
  }

  if (strict_ms1) {
    unsupported <- xml2::xml_find_all(
      root,
      paste(
        ".//m:referenceableParamGroupRef | .//m:chromatogramList |",
        ".//m:precursorList | .//m:productList"
      ),
      .mzml_ns
    )
    if (length(unsupported)) {
      cli::cli_abort(
        "Unsupported mzML element {.field {xml2::xml_name(unsupported[[1L]])}}."
      )
    }
    groups <- list()
  } else {
    unsupported <- xml2::xml_find_all(root, ".//m:productList", .mzml_ns)
    if (length(unsupported)) {
      cli::cli_abort(
        "Unsupported mzML element {.field {xml2::xml_name(unsupported[[1L]])}}."
      )
    }
    groups <- .mzml_param_groups(root)
  }

  run <- .mzml_one(root, "./m:run")
  chrom_lists <- xml2::xml_find_all(run, "./m:chromatogramList", .mzml_ns)
  n_chromatograms <- 0L
  if (length(chrom_lists) > 0L) {
    n_chromatograms <- length(
      xml2::xml_find_all(chrom_lists[[1L]], "./m:chromatogram", .mzml_ns)
    )
  }

  spectra_nodes <- xml2::xml_find_all(run, "./m:spectrumList", .mzml_ns)
  if (length(spectra_nodes) != 1L) {
    if (n_chromatograms > 0L) {
      cli::cli_abort(
        "Chromatogram-only mzML files without a spectrumList are outside this profile; use an optional Spectra/mzR adapter."
      )
    }
    cli::cli_abort(
      "Expected exactly one mzML element matching {.val './m:spectrumList'}."
    )
  }
  spectra <- spectra_nodes[[1L]]
  nodes <- xml2::xml_find_all(spectra, "./m:spectrum", .mzml_ns)
  if (!length(nodes) || length(nodes) != .mzml_count(spectra)) {
    cli::cli_abort(
      "A nonempty mzML spectrum list with a matching count is required."
    )
  }
  ids <- xml2::xml_attr(nodes, "id")
  if (anyNA(ids) || !all(nzchar(trimws(ids))) || anyDuplicated(ids)) {
    cli::cli_abort("Each spectrum must have a unique, nonblank ID.")
  }
  index <- vapply(nodes, .mzml_count, integer(1), name = "index")
  if (any(index != seq_along(nodes) - 1L)) {
    cli::cli_abort("Spectrum indices must start at zero and follow file order.")
  }
  sizes <- vapply(nodes, .mzml_count, integer(1), name = "defaultArrayLength")
  if (sum(sizes) > 1e7) {
    cli::cli_abort("The run exceeds the limit of ten million points.")
  }

  scans <- lapply(seq_along(nodes), function(i) {
    tryCatch(
      .mzml_spectrum(
        nodes[[i]],
        sizes[[i]],
        scan_id = ids[[i]],
        groups = groups,
        strict_ms1 = strict_ms1
      ),
      error = function(e) {
        cli::cli_abort("Cannot read spectrum {.val {ids[[i]]}}.", parent = e)
      }
    )
  })

  units <- unique(vapply(scans, "[[", character(1), "unit"))
  polarities <- vapply(scans, "[[", character(1), "polarity")
  if (strict_ms1) {
    if (length(units) != 1L || length(unique(polarities)) != 1L) {
      cli::cli_abort("All spectra must share one time unit and polarity.")
    }
  } else {
    if (length(units) != 1L) {
      cli::cli_abort("All spectra must share one scan start time unit.")
    }
  }

  intensity_units <- unique(vapply(scans, "[[", character(1), "value_unit"))
  if (length(intensity_units) != 1L) {
    cli::cli_abort(
      "All spectra in a stream must declare a consistent intensity unit."
    )
  }

  prec_parts <- lapply(scans, "[[", "precursors")
  prec_parts <- prec_parts[vapply(prec_parts, nrow, integer(1)) > 0L]
  precursors <- if (length(prec_parts) > 0L) {
    dplyr::bind_rows(prec_parts)
  } else {
    .ms_meta_empty_precursors()
  }
  had_zero_selected_ion <- any(vapply(
    scans,
    "[[",
    logical(1),
    "had_zero_selected_ion"
  ))
  had_unspecified_ce_unit <- any(vapply(
    scans,
    "[[",
    logical(1),
    "had_unspecified_ce_unit"
  ))

  scan_refs <- vapply(scans, "[[", character(1), "instrument_ref")
  inst_info <- if (strict_ms1) {
    list(stream_context = NULL, conflict_note = NULL)
  } else {
    .mzml_parse_instrument_context(root, run, groups, scan_refs = scan_refs)
  }

  offsets <- cumsum(sizes) - sizes
  rows <- Map(function(offset, n) offset + seq_len(n), offsets, sizes)
  list(
    unit = units,
    value_unit = intensity_units,
    indexed = indexed,
    n_chromatograms = n_chromatograms,
    stream_context = inst_info$stream_context,
    instrument_conflict_note = inst_info$conflict_note,
    precursors = precursors,
    had_zero_selected_ion = had_zero_selected_ion,
    had_unspecified_ce_unit = had_unspecified_ce_unit,
    scans = tibble::tibble(
      scan_id = ids,
      source_scan_id = ids,
      scan_index = seq_along(ids),
      scan_status = "acquired",
      polarity = polarities,
      ms_level = vapply(scans, "[[", integer(1), "ms_level"),
      spectrum_type = vapply(scans, "[[", character(1), "spectrum_type"),
      retention_time = vapply(scans, "[[", numeric(1), "time"),
      .measures = lapply(scans, "[[", "spectrum"),
      .source_rows = rows
    )
  )
}

.mzml_parse_nonneg_double <- function(
  value,
  field,
  call = rlang::caller_env()
) {
  if (
    is.na(value) ||
      !grepl(
        "\\A[+]?(?:[0-9]+[.]?[0-9]*|[.][0-9]+)(?:[eE][+-]?[0-9]+)?\\z",
        value,
        perl = TRUE
      )
  ) {
    cli::cli_abort("Expected a finite nonnegative {field}.", call = call)
  }
  .record_parse_double(value, field, call = call)
}

.mzml_parse_precursors <- function(node, scan_id, groups) {
  plist_nodes <- xml2::xml_find_all(node, "./m:precursorList", .mzml_ns)
  if (length(plist_nodes) == 0L) {
    return(list(
      precursors = .ms_meta_empty_precursors(),
      had_zero_selected_ion = FALSE,
      had_unspecified_ce_unit = FALSE
    ))
  }
  if (length(plist_nodes) > 1L) {
    cli::cli_abort("Expected at most one precursorList per spectrum.")
  }
  plist <- plist_nodes[[1L]]
  expected_count <- .mzml_count(plist)
  pnodes <- xml2::xml_find_all(plist, "./m:precursor", .mzml_ns)
  if (length(pnodes) != expected_count) {
    cli::cli_abort(
      "mzML precursorList count does not match its precursor children."
    )
  }
  if (length(pnodes) == 0L) {
    return(list(
      precursors = .ms_meta_empty_precursors(),
      had_zero_selected_ion = FALSE,
      had_unspecified_ce_unit = FALSE
    ))
  }

  ce_unit_map <- c(
    "UO:0000266" = "eV",
    "UO:0000187" = "%"
  )
  energy_accs <- c("MS:1000045", "MS:1000509", "MS:1000138", "MS:1002013")

  rows <- list()
  had_zero_si <- FALSE
  had_unspec_ce <- FALSE
  p_idx <- 0L

  for (pnode in pnodes) {
    p_ref <- xml2::xml_attr(pnode, "spectrumRef")
    if (is.na(p_ref) || !nzchar(trimws(p_ref))) {
      p_ref <- NA_character_
    }

    # Isolation window
    iso_target <- NA_real_
    iso_lower <- NA_real_
    iso_upper <- NA_real_
    iso_nodes <- xml2::xml_find_all(pnode, "./m:isolationWindow", .mzml_ns)
    if (length(iso_nodes) == 1L) {
      iso_cv <- .mzml_cv_params(iso_nodes[[1L]], groups)
      i_t <- which(iso_cv$accession == "MS:1000827")
      if (length(i_t) == 1L) {
        val <- .mzml_parse_nonneg_double(
          iso_cv$value[[i_t]],
          "isolation window target m/z"
        )
        if (val > 0) {
          iso_target <- val
        }
      }
      i_l <- which(iso_cv$accession == "MS:1000828")
      if (length(i_l) == 1L) {
        iso_lower <- .mzml_parse_nonneg_double(
          iso_cv$value[[i_l]],
          "isolation window lower offset"
        )
      }
      i_u <- which(iso_cv$accession == "MS:1000829")
      if (length(i_u) == 1L) {
        iso_upper <- .mzml_parse_nonneg_double(
          iso_cv$value[[i_u]],
          "isolation window upper offset"
        )
      }
    }

    # Activation
    act_method <- NA_character_
    ce_val <- NA_real_
    ce_unit <- NA_character_
    act_nodes <- xml2::xml_find_all(pnode, "./m:activation", .mzml_ns)
    if (length(act_nodes) == 1L) {
      act_cv <- .mzml_cv_params(act_nodes[[1L]], groups)
      method_idx <- which(
        act_cv$cv_ref == "MS" &
          !is.na(act_cv$accession) &
          !act_cv$accession %in% energy_accs &
          !is.na(act_cv$name) &
          nzchar(trimws(act_cv$name))
      )
      if (length(method_idx) > 0L) {
        act_method <- paste(unique(act_cv$name[method_idx]), collapse = "; ")
      }
      ce_idx <- which(act_cv$accession %in% c("MS:1000045", "MS:1000509"))
      nce_idx <- which(act_cv$accession == "MS:1000138")
      if (length(ce_idx) > 0L) {
        k <- ce_idx[[1L]]
        ce_val <- .mzml_parse_nonneg_double(
          act_cv$value[[k]],
          "collision energy"
        )
        u_acc <- act_cv$unit_accession[[k]]
        u_name <- act_cv$unit_name[[k]]
        if (!is.na(u_acc) && u_acc %in% names(ce_unit_map)) {
          ce_unit <- unname(ce_unit_map[[u_acc]])
        } else if (!is.na(u_name) && nzchar(trimws(u_name))) {
          ce_unit <- trimws(u_name)
        } else {
          ce_unit <- "unspecified"
          had_unspec_ce <- TRUE
        }
      } else if (length(nce_idx) > 0L) {
        k <- nce_idx[[1L]]
        ce_val <- .mzml_parse_nonneg_double(
          act_cv$value[[k]],
          "normalized collision energy"
        )
        u_acc <- act_cv$unit_accession[[k]]
        u_name <- act_cv$unit_name[[k]]
        if (identical(u_acc, "UO:0000187")) {
          ce_unit <- "normalized (%)"
        } else if (!is.na(u_name) && nzchar(trimws(u_name))) {
          ce_unit <- paste0("normalized (", trimws(u_name), ")")
        } else {
          ce_unit <- "normalized"
        }
      }
    }

    # Selected ions (0, 1, or many)
    si_nodes <- xml2::xml_find_all(
      pnode,
      "./m:selectedIonList/m:selectedIon",
      .mzml_ns
    )
    if (length(si_nodes) == 0L) {
      p_idx <- p_idx + 1L
      rows[[p_idx]] <- tibble::tibble(
        scan_id = scan_id,
        precursor_index = p_idx,
        precursor_scan_id = p_ref,
        selected_ion_mz = NA_real_,
        selected_ion_intensity = NA_real_,
        selected_ion_charge = NA_integer_,
        isolation_target_mz = iso_target,
        isolation_lower_offset = iso_lower,
        isolation_upper_offset = iso_upper,
        activation_method = act_method,
        collision_energy = ce_val,
        collision_energy_unit = ce_unit
      )
    } else {
      for (si in si_nodes) {
        si_cv <- .mzml_cv_params(si, groups)
        si_mz <- NA_real_
        si_int <- NA_real_
        si_chg <- NA_integer_

        m_idx <- which(si_cv$accession == "MS:1000744")
        if (length(m_idx) == 1L) {
          val <- .mzml_parse_nonneg_double(
            si_cv$value[[m_idx]],
            "selected ion m/z"
          )
          if (val == 0) {
            had_zero_si <- TRUE
          } else {
            si_mz <- val
          }
        }
        int_idx <- which(si_cv$accession == "MS:1000042")
        if (length(int_idx) == 1L) {
          si_int <- .mzml_parse_nonneg_double(
            si_cv$value[[int_idx]],
            "selected ion intensity"
          )
        }
        chg_idx <- which(si_cv$accession == "MS:1000041")
        if (length(chg_idx) == 1L) {
          cval <- si_cv$value[[chg_idx]]
          if (
            is.na(cval) ||
              !grepl("^[1-9][0-9]*$", cval, perl = TRUE) ||
              as.double(cval) > .Machine$integer.max
          ) {
            cli::cli_abort("Invalid precursor charge state {.val {cval}}.")
          }
          si_chg <- as.integer(cval)
        }

        p_idx <- p_idx + 1L
        rows[[p_idx]] <- tibble::tibble(
          scan_id = scan_id,
          precursor_index = p_idx,
          precursor_scan_id = p_ref,
          selected_ion_mz = si_mz,
          selected_ion_intensity = si_int,
          selected_ion_charge = si_chg,
          isolation_target_mz = iso_target,
          isolation_lower_offset = iso_lower,
          isolation_upper_offset = iso_upper,
          activation_method = act_method,
          collision_energy = ce_val,
          collision_energy_unit = ce_unit
        )
      }
    }
  }

  list(
    precursors = dplyr::bind_rows(rows),
    had_zero_selected_ion = had_zero_si,
    had_unspecified_ce_unit = had_unspec_ce
  )
}

.mzml_spectrum <- function(
  node,
  n,
  scan_id,
  groups = list(),
  strict_ms1 = FALSE
) {
  cv <- .mzml_cv_params(node, groups)
  terms <- cv$accession
  if (anyNA(terms) || !all(cv$cv_ref == "MS")) {
    if (strict_ms1) {
      cli::cli_abort("Expected a centroid spectrum with MS level 1.")
    }
    cli::cli_abort("Spectrum CV parameters must declare cvRef='MS'.")
  }

  has_centroid <- sum(terms == "MS:1000127")
  has_profile <- sum(terms == "MS:1000128")
  if (strict_ms1) {
    if (
      has_centroid != 1L ||
        any(terms %in% c("MS:1000128", "MS:1000580")) ||
        sum(terms == "MS:1000511") != 1L ||
        !identical(cv$value[terms == "MS:1000511"], "1")
    ) {
      cli::cli_abort("Expected a centroid spectrum with MS level 1.")
    }
    spectrum_type <- "centroid"
    ms_level <- 1L
  } else {
    if (
      has_centroid > 1L || has_profile > 1L || (has_centroid && has_profile)
    ) {
      cli::cli_abort(
        "Spectrum cannot declare conflicting or duplicate centroid/profile types."
      )
    }
    spectrum_type <- if (has_centroid == 1L) {
      "centroid"
    } else if (has_profile == 1L) {
      "profile"
    } else {
      NA_character_
    }

    lvl_idx <- which(terms == "MS:1000511")
    if (length(lvl_idx) != 1L) {
      cli::cli_abort("Each spectrum must declare exactly one MS level.")
    }
    lvl_str <- cv$value[[lvl_idx]]
    if (
      is.na(lvl_str) ||
        !grepl("^[1-9][0-9]*$", lvl_str, perl = TRUE) ||
        as.double(lvl_str) > .Machine$integer.max
    ) {
      cli::cli_abort("Spectrum MS level must be a positive integer.")
    }
    ms_level <- as.integer(lvl_str)
  }

  mode <- terms[terms %in% c("MS:1000130", "MS:1000129")]
  if (length(mode) > 1L) {
    cli::cli_abort("Spectrum cannot declare conflicting polarities.")
  }
  if (strict_ms1 && length(mode) != 1L) {
    cli::cli_abort("Each spectrum must specify one polarity.")
  }
  polarity <- if (length(mode) == 0L) {
    NA_character_
  } else if (mode == "MS:1000130") {
    "positive"
  } else {
    "negative"
  }

  scans <- .mzml_one(node, "./m:scanList")
  if (.mzml_count(scans) != 1L) {
    cli::cli_abort("Each spectrum must have one scan.")
  }
  scan <- .mzml_one(scans, "./m:scan")
  instrument_ref <- xml2::xml_attr(scan, "instrumentConfigurationRef")
  if (is.na(instrument_ref) || !nzchar(trimws(instrument_ref))) {
    instrument_ref <- NA_character_
  }
  scan_cv <- .mzml_cv_params(scan, groups)
  start_idx <- which(scan_cv$accession == "MS:1000016")
  if (length(start_idx) != 1L) {
    cli::cli_abort("Expected exactly one scan start time (MS:1000016).")
  }
  unit <- scan_cv$unit_accession[[start_idx]]
  if (
    !identical(scan_cv$cv_ref[[start_idx]], "MS") ||
      !identical(scan_cv$unit_cv_ref[[start_idx]], "UO") ||
      !unit %in% c("UO:0000031", "UO:0000010")
  ) {
    cli::cli_abort("Scan start time must declare minutes or seconds.")
  }
  time <- .mzml_parse_nonneg_double(
    scan_cv$value[[start_idx]],
    "scan start time"
  )

  prec_info <- if (strict_ms1) {
    list(
      precursors = .ms_meta_empty_precursors(),
      had_zero_selected_ion = FALSE,
      had_unspecified_ce_unit = FALSE
    )
  } else {
    .mzml_parse_precursors(node, scan_id = scan_id, groups = groups)
  }

  arrays_info <- .mzml_arrays_with_unit(
    .mzml_one(node, "./m:binaryDataArrayList"),
    n,
    groups = groups,
    strict_ms1 = strict_ms1
  )

  list(
    polarity = polarity,
    ms_level = ms_level,
    spectrum_type = spectrum_type,
    time = time,
    unit = if (unit == "UO:0000031") "min" else "s",
    value_unit = arrays_info$value_unit,
    spectrum = arrays_info$spectrum,
    instrument_ref = instrument_ref,
    precursors = prec_info$precursors,
    had_zero_selected_ion = prec_info$had_zero_selected_ion,
    had_unspecified_ce_unit = prec_info$had_unspecified_ce_unit
  )
}
