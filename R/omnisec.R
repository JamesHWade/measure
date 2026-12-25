# Text exports of OmniSEC, the software of Viscotek and Malvern triple-detection
# systems.

#' Read an OmniSEC text export
#'
#' `measure_read_omnisec()` reads the text file that OmniSEC writes with
#' *Export* for a triple-detection run and returns the detector signals.
#' `measure_omnisec_settings()` returns the settings in the same file that an
#' analysis needs, such as concentration, dn/dc and injection volume.
#'
#' Channels are named `ri`, `rals`, `lals`, `uv`, `dp` and `ip`. Detectors that
#' the file does not have are left out.
#'
#' OmniSEC lists the two viscometer signals without units and on different
#' scales: the differential pressure `dp` in mV, where 1 mV is 1 Pa, and the
#' inlet pressure `ip` in kPa. Both are returned in kPa. After a baseline is
#' subtracted from `dp`, the specific viscosity is `4 * dp / (ip - 2 * dp)`. The scale was checked against the specific viscosities
#' that OmniSEC reports in one of its own exports, which agree within 0.01%.
#'
#' A long export, saved after an analysis, also holds OmniSEC's
#' baseline-adjusted signals and slice results. Use `signals = "adjusted"` to
#' read those signals. They have delays and baselines already applied.
#'
#' The settings are those typed into OmniSEC. Check them: a concentration or
#' dn/dc of zero means that none was entered, and is returned as missing.
#'
#' @param path Path of the text export.
#' @param signals `"raw"` or `"adjusted"`.
#' @param sample_id,injection_id Identifiers. `sample_id` defaults to the
#'   Sample ID in the file and `injection_id` to the file name without its
#'   extension.
#' @param max_bytes Largest file to read.
#'
#' @return `measure_read_omnisec()` returns a [measure_record()] with one
#'   injection. `measure_omnisec_settings()` returns a tibble with one row and the
#'   columns `injection_id`, `sample_id`, `solvent`, `acquired`, `column_set`,
#'   `flow_rate` (mL/min), `injection_volume` (mL), `detector_temperature`
#'   (degrees C), `concentration` (mg/mL) and `dn_dc` (mL/g).
#' @seealso [measure_record_table()] to use the result in a recipe,
#'   [measure_read_folder()] to read a folder of exports.
#' @examples
#' # A short export with simulated signals.
#' volume <- seq(6, 10, by = 0.02)
#' peak <- exp(-0.5 * ((volume - 8) / 0.3)^2)
#' path <- tempfile(fileext = ".txt")
#' writeLines(c(
#'   "Sample ID\tPullulan 71k",
#'   "Solvent\t0.1 M NaNO3",
#'   "Flow Rate (ml/min)\t0.700",
#'   "Inj. Vol. (ul)\t100.000",
#'   "",
#'   "Ret. Vol.\tRI\tRALS\tLALS\tIV - DP\tIV -  IP",
#'   sprintf(
#'     "%.5f\t%.3f\t%.3f\t%.3f\t%.3f\t%.5f",
#'     volume, 93 + 190 * peak, 34 + 24 * peak, 206 + 14 * peak,
#'     37 + 38 * peak, 33.4 + 0.1 * peak
#'   )
#' ), path)
#'
#' run <- measure_read_omnisec(path)
#' measure_omnisec_settings(path)
#'
#' # Look at each trace before using it. The peaks should line up near 8 mL.
#' curves <- run$curves
#' old <- par(mfrow = c(1, 2))
#' for (i in 1:2) {
#'   plot(
#'     curves$.measures[[i]]$location, curves$.measures[[i]]$value,
#'     type = "l", xlab = "Retention volume (mL)",
#'     ylab = paste(curves$channel_id[i], "(mV)"),
#'     main = "Simulated OmniSEC export"
#'   )
#' }
#' par(old)
#' @export
measure_read_omnisec <- function(
  path,
  signals = c("raw", "adjusted"),
  sample_id = NULL,
  injection_id = NULL,
  max_bytes = 64 * 1024^2
) {
  rlang::check_string(path)
  signals <- rlang::arg_match(signals)
  rlang::check_string(sample_id, allow_null = TRUE)
  rlang::check_string(injection_id, allow_null = TRUE)

  parts <- .omnisec_parts(path, max_bytes)
  header <- parts$header
  tidy <- .omnisec_key

  channels <- c(
    ri = "ri",
    rals = "rals",
    lals = "lals",
    uv = "uv",
    dp = "ivdp",
    ip = "ivip"
  )
  wanted <- if (signals == "adjusted") {
    paste0("adjusted", channels)
  } else {
    channels
  }
  position <- match(wanted, tidy(header))
  found <- !is.na(position)
  if (!any(found)) {
    cli::cli_abort(c(
      "{.file {basename(path)}} has no {signals} signals.",
      "i" = if (signals == "adjusted") {
        "Only a long export, saved after an analysis in OmniSEC, has them."
      }
    ))
  }
  # A detector that was off, or a run not yet analysed, leaves a blank column.
  has_value <- function(j) {
    any(vapply(
      parts$rows,
      function(x) length(x) >= j && nzchar(trimws(x[j])),
      NA
    ))
  }
  found[found] <- vapply(position[found], has_value, logical(1))
  if (!any(found)) {
    cli::cli_abort(c(
      "The {signals} signals in {.file {basename(path)}} are blank.",
      "i" = if (signals == "adjusted") {
        "The run was exported before it was analysed in OmniSEC."
      }
    ))
  }
  columns <- stats::setNames(header[position[found]], names(channels)[found])

  stem <- .file_stem(path)
  sample_id <- sample_id %||% parts$settings$text("sampleid") %||% stem
  record <- tryCatch(
    measure_read_delim(
      path,
      location = header[1L],
      value = columns,
      sample_id = sample_id,
      injection_id = injection_id %||% stem,
      axis_name = "retention volume",
      axis_unit = "mL",
      delim = "\t",
      max_bytes = max_bytes
    ),
    error = function(e) {
      cli::cli_abort(
        "{.file {basename(path)}} could not be read.",
        parent = e,
        call = rlang::caller_env(4)
      )
    }
  )

  # Adjusted signals are blank outside the analysed range.
  read <- lapply(record$curves$.measures, function(curve) !is.na(curve$value))
  record$curves$.source_rows <- Map(
    function(rows, keep) rows[keep],
    record$curves$.source_rows,
    read
  )
  record$curves$.measures <- new_measure_list(Map(
    function(curve, keep) curve[keep, , drop = FALSE],
    record$curves$.measures,
    read
  ))
  for (i in which(record$curves$channel_id == "dp")) {
    curve <- record$curves$.measures[[i]]
    curve$value <- curve$value / 1000
    record$curves$.measures[[i]] <- curve
  }
  pressure <- record$curves$channel_id %in% c("dp", "ip")
  record$curves$value_unit <- ifelse(pressure, "kPa", "mV")
  record$channels$channel_name <- unname(columns[record$channels$channel_id])
  validate_measure_record(record)
}

#' @rdname measure_read_omnisec
#' @export
measure_omnisec_settings <- function(path, max_bytes = 64 * 1024^2) {
  rlang::check_string(path)
  settings <- .omnisec_parts(path, max_bytes)$settings
  positive <- function(key) {
    value <- settings$number(key)
    if (is.na(value) || value <= 0) NA_real_ else value
  }
  text <- function(key) settings$text(key) %||% NA_character_
  dn_dc <- settings$number("samplednoverdcmlg")
  tibble::tibble(
    injection_id = .file_stem(path),
    sample_id = settings$text("sampleid") %||% .file_stem(path),
    solvent = text("solvent"),
    acquired = text("dateacquired"),
    column_set = text("columnset"),
    flow_rate = positive("flowratemlmin"),
    injection_volume = positive("injvolul") / 1000,
    detector_temperature = settings$number("dettempdegc"),
    concentration = positive("sampleconcmgml"),
    dn_dc = if (isTRUE(dn_dc != 0)) dn_dc else NA_real_
  )
}

#' Name without case, digits, spaces or punctuation
#' @noRd
.omnisec_key <- function(x) gsub("[^a-z]+", "", tolower(x))

#' Find the signal table and the settings above it
#' @noRd
.omnisec_parts <- function(path, max_bytes, call = rlang::caller_env()) {
  lines <- .delim_lines(.record_read_raw(path, max_bytes), call = call)
  fields <- strsplit(lines, "\t", fixed = TRUE)
  is_header <- vapply(
    fields,
    function(x) {
      length(x) > 2L &&
        identical(.omnisec_key(x[1L]), "retvol") &&
        any(.omnisec_key(x[-1L]) %in% c("ri", "rals", "lals"))
    },
    logical(1)
  )
  if (!any(is_header)) {
    cli::cli_abort(
      c(
        "{.file {basename(path)}} is not an OmniSEC text export.",
        "i" = "No line starts with {.val Ret. Vol.} followed by detector names."
      ),
      call = call
    )
  }
  at <- which(is_header)[1L]
  list(
    header = trimws(fields[[at]]),
    rows = fields[-seq_len(at)],
    settings = .omnisec_settings(fields[seq_len(at - 1L)])
  )
}

#' Settings above the signal table, as lookups by simplified name
#' @noRd
.omnisec_settings <- function(fields) {
  key <- vapply(
    fields,
    function(x) if (length(x) > 0L) x[[1L]] else "",
    character(1)
  )
  key <- gsub("dn/dc", "dn over dc", tolower(key), fixed = TRUE)
  key <- .omnisec_key(key)
  value <- vapply(
    fields,
    function(x) if (length(x) > 1L) trimws(x[[2L]]) else "",
    character(1)
  )
  text <- function(name) {
    found <- value[key == name]
    if (length(found) == 0L || !nzchar(found[1L])) NULL else found[1L]
  }
  list(
    text = text,
    number = function(name) {
      found <- text(name)
      if (is.null(found)) NA_real_ else .delim_number(found, ".")
    }
  )
}
