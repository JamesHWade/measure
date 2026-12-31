# ==============================================================================
# Instrument files to measurement records
#
# measure_read_delim()       delimited text exports, with or without a preamble
# measure_read_chromatogram() vendor chromatograms through chromConverter
# measure_read_folder()      every run in a folder, as one record
# measure_record_table()     one row per injection, ready for a recipe
#
# Every reader stores the SHA-256 digest of the bytes it read, so that a result
# can be traced to the instrument file.
# ==============================================================================

# ------------------------------------------------------------------------------
# Delimited text
# ------------------------------------------------------------------------------

#' Read chromatograms or spectra from a delimited text export
#'
#' `measure_read_delim()` reads the text files that instrument software exports:
#' a preamble of settings, an optional header and unit row, then columns of
#' numbers. You name the elution or wavelength column and the signal columns.
#'
#' The delimiter is found from the data unless you set `delim`. UTF-8, UTF-16
#' with a byte-order mark, and Latin-1 files are accepted, with any line ending.
#' With column names, reading starts below the first line that contains all of
#' them. Up to three lines without numbers may follow, such as a row of units.
#' With column positions, it starts at the first line that has a number in every
#' position, or above it where only the signal is blank. Reading stops at the
#' first line without numbers after the data.
#'
#' Nothing is guessed about meaning. Units are stored only when you declare
#' them, and a cell that is neither blank nor a number is an error.
#'
#' @param path Path of the file.
#' @param location Name or position of the column with elution times, volumes,
#'   wavelengths, or another axis.
#' @param value Names or positions of one or more signal columns. The names of
#'   this vector become channel IDs, as in `c(ri = "RI (mV)", uv = "UV 254")`.
#' @param sample_id,injection_id Identifiers. Both default to the file name
#'   without its extension.
#' @param axis_name,axis_unit Declared name and unit of the axis.
#' @param value_unit Declared signal units: one for all channels, or a vector
#'   named by channel ID.
#' @param delim Field delimiter, or `NULL` to find it.
#' @param decimal Decimal mark, `"."` or `","`.
#' @param max_bytes Largest file to read.
#'
#' @return A [measure_record()] with one injection and one curve per channel.
#' @seealso [measure_read_folder()] for many files, [measure_record_table()] to
#'   use the result in a recipe, and [read_measure_record_delim()] for one long
#'   table that holds many curves.
#' @examples
#' # Write a small export. The two detector signals are simulated.
#' volume <- seq(8, 16, by = 0.05)
#' ri <- 40 * exp(-0.5 * ((volume - 12) / 0.6)^2) + 2
#' uv <- 25 * exp(-0.5 * ((volume - 11.9) / 0.6)^2) + 0.5
#' path <- tempfile(fileext = ".txt")
#' writeLines(c(
#'   "Sample:\tPS 100k",
#'   "Flow:\t1.0 mL/min",
#'   "Volume\tRI\tUV",
#'   "mL\tmV\tmAU",
#'   sprintf("%.2f\t%.3f\t%.3f", volume, ri, uv)
#' ), path)
#'
#' record <- measure_read_delim(
#'   path,
#'   location = "Volume",
#'   value = c(ri = "RI", uv = "UV"),
#'   axis_unit = "mL",
#'   value_unit = c(ri = "mV", uv = "mAU")
#' )
#' measure_record_table(record)
#'
#' # Check the import by eye: both peaks should sit near 12 mL, and the lines
#' # should start and end at the volumes in the file.
#' curves <- record$curves$.measures
#' plot(
#'   curves[[1]]$location, curves[[1]]$value,
#'   type = "l",
#'   xlab = "Elution volume (mL)",
#'   ylab = "Signal (RI in mV, UV in mAU)",
#'   main = "Simulated SEC export, as imported"
#' )
#' lines(curves[[2]]$location, curves[[2]]$value, lty = 2)
#' legend("topright", c("RI", "UV"), lty = 1:2, bty = "n")
#' @export
measure_read_delim <- function(
  path,
  location = 1L,
  value = 2L,
  sample_id = NULL,
  injection_id = sample_id,
  axis_name = NULL,
  axis_unit = NULL,
  value_unit = NULL,
  delim = NULL,
  decimal = ".",
  max_bytes = 64 * 1024^2
) {
  rlang::check_string(axis_name, allow_null = TRUE)
  rlang::check_string(axis_unit, allow_null = TRUE)
  rlang::check_string(delim, allow_null = TRUE)
  decimal <- rlang::arg_match0(decimal, c(".", ","))
  columns <- .delim_columns(location, value)
  value_unit <- .delim_units(value_unit, columns$channel_id)

  bytes <- .record_read_raw(path, max_bytes)
  lines <- .delim_lines(bytes)
  table <- .delim_table(lines, columns, delim, decimal)

  stem <- .file_stem(path)
  sample_id <- sample_id %||% stem
  injection_id <- injection_id %||% sample_id
  .import_record(
    sample_id = sample_id,
    injection_id = injection_id,
    channels = tibble::tibble(
      channel_id = columns$channel_id,
      channel_name = NA_character_,
      axis_name = axis_name %||% NA_character_,
      axis_unit = axis_unit %||% NA_character_,
      value_unit = value_unit,
      source = 1L,
      .measures = lapply(table$value, function(v) {
        new_measure_tbl(table$location, v)
      }),
      .source_rows = rep(list(table$line), length(table$value))
    ),
    sources = tibble::tibble(
      source_id = injection_id,
      source_name = basename(path),
      source_sha256 = .sha256(bytes)
    )
  )
}

.delim_columns <- function(location, value, call = rlang::caller_env()) {
  by_name <- is.character(location)
  if (
    length(location) != 1L ||
      anyNA(location) ||
      !(by_name || rlang::is_integerish(location)) ||
      length(value) == 0L ||
      anyNA(value) ||
      is.character(value) != by_name ||
      !(by_name || rlang::is_integerish(value))
  ) {
    cli::cli_abort(
      "{.arg location} and {.arg value} must both be column names or both be column positions.",
      call = call
    )
  }
  selected <- c(location, unname(value))
  if (anyDuplicated(selected) || (!by_name && any(selected < 1))) {
    cli::cli_abort(
      "{.arg location} and {.arg value} must select different columns.",
      call = call
    )
  }
  channel_id <- rlang::names2(value)
  default <- if (by_name) {
    unname(value)
  } else if (length(value) == 1L) {
    "signal"
  } else {
    paste0("signal_", unname(value))
  }
  channel_id <- ifelse(nzchar(channel_id), channel_id, default)
  if (anyDuplicated(channel_id)) {
    cli::cli_abort("Channel IDs from {.arg value} must be unique.", call = call)
  }
  list(selected = selected, by_name = by_name, channel_id = channel_id)
}

.delim_units <- function(value_unit, channel_id, call = rlang::caller_env()) {
  if (is.null(value_unit)) {
    return(rep(NA_character_, length(channel_id)))
  }
  if (!is.character(value_unit) || anyNA(value_unit)) {
    cli::cli_abort("{.arg value_unit} must be a character vector.", call = call)
  }
  if (is.null(names(value_unit))) {
    if (length(value_unit) != 1L) {
      cli::cli_abort(
        "Name the elements of {.arg value_unit} by channel ID when units differ.",
        call = call
      )
    }
    return(rep(value_unit, length(channel_id)))
  }
  unknown <- setdiff(names(value_unit), channel_id)
  if (length(unknown) > 0L) {
    cli::cli_abort(
      "{.arg value_unit} names unknown channel{?s} {.val {unknown}}.",
      call = call
    )
  }
  unname(value_unit[channel_id])
}

.delim_lines <- function(bytes, call = rlang::caller_env()) {
  starts <- function(...) {
    mark <- as.raw(c(...))
    length(bytes) >= length(mark) && identical(bytes[seq_along(mark)], mark)
  }
  text <- if (starts(0xff, 0xfe)) {
    iconv(list(bytes[-(1:2)]), "UTF-16LE", "UTF-8")
  } else if (starts(0xfe, 0xff)) {
    iconv(list(bytes[-(1:2)]), "UTF-16BE", "UTF-8")
  } else {
    if (starts(0xef, 0xbb, 0xbf)) {
      bytes <- bytes[-(1:3)]
    }
    if (any(bytes == as.raw(0))) {
      cli::cli_abort(
        "The file contains binary data, not delimited text.",
        call = call
      )
    }
    decoded <- rawToChar(bytes)
    if (validUTF8(decoded)) {
      Encoding(decoded) <- "UTF-8"
      decoded
    } else {
      iconv(decoded, "latin1", "UTF-8")
    }
  }
  if (is.na(text)) {
    cli::cli_abort("The file could not be decoded as text.", call = call)
  }
  strsplit(text, "\r\n|\r|\n", perl = TRUE)[[1L]]
}

.delim_number <- function(x, decimal) {
  if (identical(decimal, ",")) {
    # A point would be a thousands separator here, which is ambiguous.
    x <- ifelse(
      grepl(".", x, fixed = TRUE),
      "",
      sub(",", ".", x, fixed = TRUE)
    )
  }
  numeric <- grepl("^[+-]?([0-9]+\\.?[0-9]*|\\.[0-9]+)([eE][+-]?[0-9]+)?$", x)
  out <- rep(NA_real_, length(x))
  out[numeric] <- as.numeric(x[numeric])
  out
}

.delim_split <- function(lines, delim) {
  # A delimiter followed by an odd number of quotes sits inside a quoted field.
  # Swap it for a control character while splitting. Lines with an unmatched
  # quote are left alone.
  held <- "\x1f"
  inside <- paste0(
    if (identical(delim, " ")) "[ \t]" else paste0("\\Q", delim, "\\E"),
    '(?=[^"]*"(?:[^"]*"[^"]*")*[^"]*$)'
  )
  quotes <- nchar(gsub('[^"]', "", lines))
  balanced <- quotes > 0L & quotes %% 2L == 0L
  lines[balanced] <- gsub(inside, held, lines[balanced], perl = TRUE)

  fields <- if (identical(delim, " ")) {
    strsplit(trimws(lines), "[ \t]+", perl = TRUE)
  } else {
    # strsplit() drops an empty last field, so close every line with one more.
    strsplit(paste0(lines, delim), delim, fixed = TRUE)
  }
  lapply(fields, function(x) {
    x <- gsub(held, delim, trimws(x), fixed = TRUE)
    sub('^"(.*)"$', "\\1", x)
  })
}

.delim_table <- function(
  lines,
  columns,
  delim,
  decimal,
  call = rlang::caller_env()
) {
  candidates <- delim %||% setdiff(c("\t", ";", ",", " "), decimal)
  attempts <- lapply(candidates, function(candidate) {
    .delim_locate(.delim_split(lines, candidate), columns, decimal)
  })
  counts <- vapply(attempts, function(x) length(x$line), integer(1))
  if (max(counts) == 0L) {
    headers <- !vapply(attempts, function(x) is.null(x$header), logical(1))
    cli::cli_abort(
      c(
        if (columns$by_name && !any(headers)) {
          "No line contains the column name{?s} {.val {columns$selected}}."
        } else {
          "No rows of numbers were found in the selected columns."
        },
        "i" = "Check {.arg location}, {.arg value}, {.arg delim}, and {.arg decimal}."
      ),
      call = call
    )
  }
  best <- attempts[[which.max(counts)]]
  if (!is.null(best$problem)) {
    cli::cli_abort(
      "Line {best$problem$line} has {.val {best$problem$text}} where a number is expected.",
      call = call
    )
  }
  best
}

.delim_locate <- function(fields, columns, decimal) {
  positions <- columns$selected
  first <- 1L
  header <- NULL
  if (columns$by_name) {
    has_all <- vapply(
      fields,
      function(x) all(columns$selected %in% x),
      logical(1)
    )
    if (!any(has_all)) {
      return(list(line = integer(), header = NULL))
    }
    header <- which(has_all)[1L]
    names_found <- fields[[header]][fields[[header]] %in% columns$selected]
    if (anyDuplicated(names_found)) {
      return(list(line = integer(), header = NULL))
    }
    positions <- match(columns$selected, fields[[header]])
    first <- header + 1L
  }
  if (first > length(fields)) {
    return(list(line = integer(), header = header))
  }

  rows <- fields[first:length(fields)]
  cells <- lapply(positions, function(p) {
    vapply(
      rows,
      function(x) if (length(x) >= p) x[[p]] else NA_character_,
      character(1)
    )
  })
  numbers <- lapply(cells, .delim_number, decimal = decimal)
  on_axis <- !is.na(numbers[[1L]])
  complete <- Reduce(`&`, lapply(numbers, function(x) !is.na(x)))
  begin <- which(complete)[1L]
  if (is.na(begin)) {
    return(list(line = integer(), header = header))
  }
  # Back up over earlier rows with a number on the axis. A blank signal is a
  # missing reading. Text is reported below when columns are named. Without a
  # header it could be a preamble, such as a sample called "14", so it ends the
  # search instead.
  reading <- if (columns$by_name) {
    on_axis
  } else {
    on_axis &
      Reduce(
        `&`,
        Map(
          function(text, number) {
            !is.na(number) | (!is.na(text) & !nzchar(text))
          },
          cells[-1L],
          numbers[-1L]
        )
      )
  }
  off_axis <- which(!reading[seq_len(begin)])
  begin <- if (length(off_axis) > 0L) max(off_axis) + 1L else 1L
  if (columns$by_name && begin > 4L) {
    return(list(line = integer(), header = header))
  }
  stop_at <- which(!on_axis & seq_along(on_axis) > begin)[1L]
  end <- if (is.na(stop_at)) length(on_axis) else stop_at - 1L
  use <- begin:end

  # A footer or a new section ends the data. If the very next line carries the
  # axis on in the same direction, the break is a damaged row instead. A single
  # reading has no direction, and is no curve, so any reading after it counts.
  problem <- NULL
  resumes <- end + 2L
  if (resumes <= length(on_axis) && complete[resumes]) {
    axis <- numbers[[1L]]
    onward <- (axis[resumes] - axis[end]) * (axis[end] - axis[begin]) > 0
    if (length(use) == 1L || onward) {
      text <- cells[[1L]][end + 1L]
      return(list(
        line = as.integer(first + use - 1L),
        header = header,
        problem = list(
          line = first + end,
          text = if (is.na(text)) "" else text
        )
      ))
    }
  }
  for (k in seq_along(cells)[-1L]) {
    text <- cells[[k]][use]
    bad <- is.na(numbers[[k]][use]) & !is.na(text) & nzchar(text)
    if (any(bad)) {
      at <- which(bad)[1L]
      problem <- list(line = first + use[at] - 1L, text = text[at])
      break
    }
  }
  list(
    line = as.integer(first + use - 1L),
    header = header,
    location = numbers[[1L]][use],
    value = lapply(numbers[-1L], `[`, use),
    problem = problem
  )
}

# ------------------------------------------------------------------------------
# Vendor files
# ------------------------------------------------------------------------------

#' Read a chromatogram from a vendor file
#'
#' `measure_read_chromatogram()` reads Agilent, Waters, Shimadzu, Thermo
#' Chromeleon, Varian, ANDI and Allotrope chromatograms with the chromConverter
#' package and returns a [measure_record()]. A file with several detectors
#' gives one channel for each.
#'
#' Channel IDs are the detector or channel names in the file. A wavelength taken
#' from diode-array data is added to the name, as in `dad_uv280`. Units are those
#' that chromConverter reports, with `"Minutes"` and `"Seconds"` written as
#' `"min"` and `"s"`. A unit that is not in the file stays missing.
#'
#' The function reads two-dimensional traces only: a signal against time. Mass
#' spectra are left out and reported; read them with [measure_read_mzml()]. A
#' diode-array file needs `wavelength`.
#'
#' Conversion and source hashes use the same temporary copy of the file or
#' run directory. Allow enough temporary space for one run. Complete the
#' export before reading it. Run directories must contain ordinary files and
#' folders only.
#'
#' chromConverter interprets the vendor formats. Compare a few files with the
#' vendor software before you rely on a new format.
#'
#' @param path Path of a file, or of a vendor folder such as `run-01.D`.
#' @param format chromConverter format name, or `NULL` to detect it. See the
#'   `format_in` argument of `chromConverter::read_chroms()`.
#' @param wavelength Wavelengths in nm to extract from diode-array data. The
#'   nearest recorded wavelength is used and must lie within 2 nm.
#' @param sample_id,injection_id Identifiers. Both default to the file name
#'   without its extension.
#' @param use_sample_name Whether to use the sample name stored in the file as
#'   the `sample_id`. Repeat injections, or detectors exported to separate
#'   files, then share one sample. Leave it off if different samples can carry
#'   the same name.
#'
#' @return A [measure_record()] with one injection and one curve per channel.
#' @seealso [measure_read_folder()], [measure_read_delim()]
#' @examplesIf rlang::is_installed("chromConverter")
#' run <- system.file(
#'   "extdata/benzoxazinoid_standards/BENZOS_250PPM.D",
#'   package = "chromConverter"
#' )
#' if (nzchar(run)) {
#'   record <- measure_read_chromatogram(run)
#'   record$channels
#' }
#' @export
measure_read_chromatogram <- function(
  path,
  format = NULL,
  wavelength = NULL,
  sample_id = NULL,
  injection_id = sample_id,
  use_sample_name = FALSE
) {
  rlang::check_string(path)
  rlang::check_string(format, allow_null = TRUE)
  rlang::check_bool(use_sample_name)
  if (use_sample_name && !is.null(sample_id)) {
    cli::cli_abort(
      "Use either {.arg sample_id} or {.arg use_sample_name}, not both."
    )
  }
  if (
    !is.null(wavelength) &&
      (!is.numeric(wavelength) ||
        length(wavelength) == 0L ||
        !all(is.finite(wavelength)))
  ) {
    cli::cli_abort("{.arg wavelength} must contain finite numbers.")
  }
  if (!file.exists(path)) {
    cli::cli_abort("{.file {path}} does not exist.")
  }
  path <- .vendor_snapshot(path, withr::local_tempdir())
  format <- format %||% .vendor_format(path)
  arguments <- list(
    path.expand(path),
    find_files = FALSE,
    format_out = "data.frame",
    data_format = "long",
    progress_bar = FALSE
  )
  if (!is.null(format)) {
    arguments$format_in <- format
  }
  parsed <- tryCatch(
    .vendor_convert(arguments),
    error = function(e) {
      cli::cli_abort(
        c(
          "chromConverter could not read {.file {basename(path)}}.",
          "x" = "{conditionMessage(e)}"
        ),
        call = rlang::caller_env(4)
      )
    }
  )

  traces <- .vendor_traces(parsed, wavelength)
  if (length(traces$skipped) > 0L) {
    cli::cli_inform(c(
      "i" = "Left out {length(traces$skipped)} table{?s} from {.file {basename(path)}} that {?is/are} not a signal against time: {.val {traces$skipped}}."
    ))
  }
  if (length(traces$found) == 0L) {
    cli::cli_abort(
      "No chromatogram was found in {.file {basename(path)}}."
    )
  }

  stem <- .file_stem(path)
  if (use_sample_name) {
    injection_id <- injection_id %||% stem
    sample_id <- .vendor_sample_name(parsed, path)
  }
  sample_id <- sample_id %||% stem
  injection_id <- injection_id %||% sample_id
  .vendor_record(traces$found, path, sample_id, injection_id)
}

.vendor_convert <- function(arguments) {
  rlang::check_installed("chromConverter", reason = "to read vendor files.")
  do.call(chromConverter::read_chroms, arguments)
}

# Preserve the run name, extension and relative detector paths for format detection.
.vendor_snapshot <- function(path, folder) {
  copy <- file.path(folder, basename(path))
  path <- fs::path_real(path)
  if (dir.exists(path)) {
    entries <- fs::dir_info(path, all = TRUE, recurse = TRUE)
    if (!all(entries$type %in% c("file", "directory"))) {
      cli::cli_abort(
        "Vendor runs must contain only regular files and directories."
      )
    }
    fs::dir_create(copy)
    targets <- file.path(copy, fs::path_rel(entries$path, start = path))
    directories <- entries$type == "directory"
    fs::dir_create(targets[directories])
    fs::file_copy(entries$path[!directories], targets[!directories])
  } else {
    if (!fs::is_file(path)) {
      cli::cli_abort("Expected a regular vendor file.")
    }
    fs::file_copy(path, copy)
  }
  copy
}

.vendor_sample_name <- function(parsed, path) {
  collect <- function(x) {
    recorded <- .vendor_text(attr(x, "sample_name"))
    below <- if (is.list(x) && !is.data.frame(x)) unlist(lapply(x, collect))
    c(recorded, below)
  }
  recorded <- unique(trimws(collect(parsed)))
  recorded <- recorded[!is.na(recorded)]
  if (length(recorded) != 1L) {
    cli::cli_abort(c(
      "{.file {basename(path)}} records {length(recorded)} sample names, not one.",
      "i" = "Give {.arg sample_id} instead."
    ))
  }
  recorded
}

.vendor_format <- function(path) {
  switch(
    tolower(tools::file_ext(path)),
    arw = "waters_arw",
    cdf = "cdf",
    NULL
  )
}

#' Flatten chromConverter output into single traces
#' @return A list of traces. A table that is not a trace becomes its name.
#' @noRd
.vendor_traces <- function(parsed, wavelength) {
  # The outer list holds one element per file.
  items <- lapply(parsed, function(item) {
    if (is.data.frame(item)) {
      detector <- .vendor_text(attr(item, "detector"))
      descriptor <- .vendor_text(attr(item, "signal_descriptor"))
      name <- if (!is.na(detector)) {
        tolower(detector)
      } else if (!is.na(descriptor)) {
        # Empower exports name only the channel, such as "2475ChA ex280/em350".
        gsub("[^A-Za-z0-9.-]+", "_", trimws(descriptor))
      } else {
        "signal"
      }
      return(.vendor_walk(item, name, wavelength))
    }
    if (is.list(item) && "chroms" %in% names(item)) {
      # Agilent folders also carry the vendor's own peak report.
      item <- item$chroms
    }
    .vendor_walk(item, "signal", wavelength)
  })
  items <- unlist(unname(items), recursive = FALSE)
  is_name <- vapply(items, is.character, logical(1))
  list(
    found = items[!is_name],
    skipped = unique(as.character(unlist(items[is_name])))
  )
}

.vendor_walk <- function(x, name, wavelength) {
  if (is.data.frame(x)) {
    return(.vendor_table(as.data.frame(x), name, wavelength))
  }
  if (!is.list(x)) {
    return(list())
  }
  parts <- Map(
    function(part, part_name) .vendor_walk(part, part_name, wavelength),
    unname(x),
    rlang::names2(x)
  )
  unlist(unname(parts), recursive = FALSE)
}

.vendor_table <- function(x, name, wavelength) {
  fields <- names(x)
  if (nrow(x) == 0L) {
    return(list())
  }
  if (
    !all(c("rt", "intensity") %in% fields) ||
      any(c("mz", "premz", "fragmz", "chrom_type") %in% fields)
  ) {
    return(list(name))
  }
  by <- intersect(c("name", "channel", "detector"), fields)
  keys <- if (length(by) > 0L) as.character(x[[by[1L]]])
  if (length(unique(keys)) > 1L) {
    # Split first: each detector has its own times and perhaps wavelengths.
    split <- lapply(unique(keys), function(key) {
      part <- x[keys %in% key, , drop = FALSE]
      kept <- setdiff(names(attributes(x)), names(attributes(part)))
      attributes(part)[kept] <- attributes(x)[kept]
      .vendor_table(part, name, wavelength)
    })
    return(unlist(split, recursive = FALSE))
  }
  detector <- if (length(keys) > 0L) .vendor_text(keys[1L]) else NA_character_
  if (.vendor_has_wavelengths(x)) {
    recorded <- unique(as.numeric(x$lambda))
    if (is.null(wavelength) && length(recorded) == 1L) {
      # Name the channel after it, so that runs at other wavelengths differ.
      wavelength <- recorded
    }
    traces <- .vendor_wavelengths(x, wavelength)
    if (is.na(detector) && nzchar(name) && name != "signal") {
      # The file or list named the detector instead of a column.
      detector <- name
    }
    if (is.na(detector)) {
      return(traces)
    }
    # Keep the detector in the name even when it is the only one, so that two
    # detectors at one wavelength never share a channel.
    return(lapply(traces, function(trace) {
      trace$channel_id <- paste(detector, trace$channel_id, sep = "_")
      trace$label <- paste(detector, trace$label)
      trace
    }))
  }
  if (!is.na(detector)) {
    # One named detector keeps its name, so it lines up with other runs.
    name <- detector
  }
  list(.vendor_trace(x, name, x))
}

.vendor_has_wavelengths <- function(x) {
  "lambda" %in% names(x) && !all(is.na(as.numeric(x$lambda)))
}

.vendor_wavelengths <- function(x, wavelength) {
  recorded <- as.numeric(x$lambda)
  available <- sort(unique(recorded))
  if (is.null(wavelength)) {
    cli::cli_abort(c(
      "The file holds diode-array data from {min(available)} to {max(available)} nm.",
      "i" = "Choose one or more with {.arg wavelength}."
    ))
  }
  lapply(wavelength, function(target) {
    nearest <- available[which.min(abs(available - target))]
    if (abs(nearest - target) > 2) {
      cli::cli_abort(
        "The nearest recorded wavelength to {target} nm is {nearest} nm."
      )
    }
    trace <- .vendor_trace(
      x[recorded == nearest, , drop = FALSE],
      paste0("uv", nearest),
      x
    )
    trace$label <- paste(nearest, "nm")
    trace
  })
}

.vendor_text <- function(x) {
  x <- as.character(x)
  if (length(x) != 1L || is.na(x) || !nzchar(trimws(x))) NA_character_ else x
}

.vendor_trace <- function(data, name, whole) {
  unit <- if ("units" %in% names(data)) unique(data$units) else NULL
  detector <- .vendor_text(attr(whole, "detector"))
  if (is.na(detector)) {
    detector <- .vendor_text(attr(whole, "signal_descriptor"))
  }
  wavelength <- .vendor_text(attr(whole, "wavelength"))
  label <- if (is.na(wavelength)) {
    detector
  } else {
    trimws(paste(if (is.na(detector)) "" else detector, wavelength, "nm"))
  }
  time_unit <- .vendor_text(attr(whole, "time_unit"))
  list(
    channel_id = if (nzchar(name)) name else "signal",
    label = label,
    axis_unit = switch(
      tolower(time_unit),
      minutes = "min",
      seconds = "s",
      time_unit
    ),
    value_unit = .vendor_text(unit %||% attr(whole, "detector_y_unit")),
    source_file = .vendor_text(attr(whole, "source_file")),
    curve = new_measure_tbl(
      suppressWarnings(as.numeric(data$rt)),
      as.numeric(data$intensity)
    )
  )
}

.vendor_record <- function(traces, path, sample_id, injection_id) {
  field <- function(name) {
    vapply(traces, function(x) x[[name]], character(1))
  }
  channel_id <- field("channel_id")
  # chromConverter names the detectors of a vendor folder only when there are
  # several. Use the detector file every time, so that runs line up.
  if (dir.exists(path) && length(traces) == 1L) {
    file <- traces[[1L]]$source_file
    if (!is.na(file) && !grepl("(^|_)uv[0-9.]+$", channel_id)) {
      channel_id <- .file_stem(file)
    }
  }
  if (anyDuplicated(channel_id)) {
    channel_id <- make.unique(channel_id, sep = "_")
  }

  # A vendor folder has no digest of its own, so each detector file inside it
  # becomes a source.
  if (dir.exists(path)) {
    files <- field("source_file")
    if (anyNA(files) || !all(file.exists(files) & !dir.exists(files))) {
      cli::cli_abort(
        "chromConverter did not report which file in {.file {basename(path)}} holds each trace, so its origin cannot be recorded."
      )
    }
    files <- normalizePath(files, winslash = "/", mustWork = TRUE)
    root <- paste0(normalizePath(path, winslash = "/", mustWork = TRUE), "/")
    if (!all(startsWith(files, root))) {
      cli::cli_abort("A detector file was outside the vendor run snapshot.")
    }
  } else {
    files <- rep(path, length(traces))
  }
  unique_files <- unique(files)
  sources <- tibble::tibble(
    source_id = if (length(unique_files) == 1L) {
      injection_id
    } else {
      make.unique(paste(injection_id, basename(unique_files), sep = "/"))
    },
    source_name = if (dir.exists(path)) {
      file.path(basename(path), substring(unique_files, nchar(root) + 1L))
    } else {
      basename(unique_files)
    },
    source_sha256 = vapply(
      unique_files,
      function(file) digest::digest(file, algo = "sha256", file = TRUE),
      character(1),
      USE.NAMES = FALSE
    )
  )
  .import_record(
    sample_id = sample_id,
    injection_id = injection_id,
    channels = tibble::tibble(
      channel_id = channel_id,
      channel_name = field("label"),
      axis_name = "time",
      axis_unit = field("axis_unit"),
      value_unit = field("value_unit"),
      source = match(files, unique_files),
      .measures = lapply(traces, function(x) x$curve)
    ),
    sources = sources
  )
}

# ------------------------------------------------------------------------------
# Folders
# ------------------------------------------------------------------------------

#' Read every run in a folder
#'
#' `measure_read_folder()` reads each run with one reader and combines them into
#' a single [measure_record()], with one injection per file. Files that cannot
#' be read do not stop the others. They are listed in a warning and in
#' [measure_import_problems()].
#'
#' The default reader handles JCAMP-DX files and the vendor formats covered by
#' [measure_read_chromatogram()]. [measure_file_format()] chooses between them.
#' Text exports need a column mapping, so pass a reader for them, as in the
#' example.
#'
#' Vendor folders such as `run-01.D` count as one run. With `recursive = TRUE`
#' the relative path becomes part of each ID, so runs that share a file name in
#' different subfolders stay apart.
#'
#' All runs must agree on what a channel ID means. If `dad1A` is 254 nm in one
#' run and 280 nm in another, reading stops.
#'
#' @param path Path of the folder.
#' @param reader Function that takes a path and returns a [measure_record()]
#'   with one injection.
#' @param pattern Optional regular expression for the file names to read. The
#'   default reads files with an extension that the default reader knows, or
#'   every file when you supply `reader`.
#' @param recursive Whether to look in subfolders.
#' @param on_error `"warn"` to continue past unreadable files, or `"stop"`.
#'
#' @return A [measure_record()].
#' @seealso [measure_record_table()] to use the result in a recipe.
#' @examples
#' folder <- tempfile("runs-")
#' dir.create(folder)
#' for (run in c("ps-100k", "ps-20k")) {
#'   writeLines(
#'     c("time,ri", "10,0.1", "11,0.9", "12,0.2"),
#'     file.path(folder, paste0(run, ".csv"))
#'   )
#' }
#' runs <- measure_read_folder(folder, reader = function(path) {
#'   measure_read_delim(path, location = "time", value = c(ri = "ri"))
#' })
#' measure_record_table(runs)
#' @export
measure_read_folder <- function(
  path,
  reader = NULL,
  pattern = NULL,
  recursive = FALSE,
  on_error = c("warn", "stop")
) {
  rlang::check_string(path)
  if (!is.null(reader) && !is.function(reader)) {
    cli::cli_abort("{.arg reader} must be a function that takes a path.")
  }
  rlang::check_string(pattern, allow_null = TRUE)
  rlang::check_bool(recursive)
  on_error <- rlang::arg_match(on_error)
  if (!dir.exists(path)) {
    cli::cli_abort("{.file {path}} is not a folder.")
  }

  files <- .folder_runs(path, recursive)
  if (!is.null(pattern)) {
    files <- files[grepl(pattern, basename(files))]
  } else if (is.null(reader)) {
    files <- files[tolower(tools::file_ext(files)) %in% .import_extensions]
  }
  if (length(files) == 0L) {
    cli::cli_abort(c(
      "No matching files were found in {.file {path}}.",
      "i" = "Text exports need a {.arg reader}; see {.fn measure_read_folder}."
    ))
  }
  reader <- reader %||% .read_known_format

  ids <- sub("\\.[^./]+$", "", files)
  repeated <- ids %in% ids[duplicated(ids)]
  ids[repeated] <- files[repeated]
  if (anyDuplicated(ids)) {
    # "a.csv.txt" shortens to the full name of "a.csv".
    ids <- files
  }

  records <- Map(
    function(file, id) {
      tryCatch(
        .rename_run(reader(file.path(path, file)), id, .file_stem(file)),
        error = function(e) {
          if (on_error == "stop") {
            cli::cli_abort("Could not read {.file {file}}.", parent = e)
          }
          conditionMessage(e)
        }
      )
    },
    files,
    ids
  )
  records <- unname(records)

  failed <- vapply(records, is.character, logical(1))
  reasons <- as.character(ifelse(failed, records, NA_character_))
  problems <- tibble::tibble(file = files[failed], reason = reasons[failed])
  if (all(failed)) {
    cli::cli_abort(c(
      "None of the {length(files)} file{?s} could be read.",
      "x" = "{.file {files[1L]}}: {reasons[1L]}"
    ))
  }
  record <- .combine_records(records[!failed])
  attr(record, "import_problems") <- problems
  if (any(failed)) {
    cli::cli_warn(
      c(
        "Skipped {sum(failed)} of {length(files)} file{?s} that could not be read.",
        "x" = "{.file {problems$file[1L]}}: {problems$reason[1L]}",
        "i" = "See {.fn measure_import_problems} for the full list."
      ),
      class = "measure_import_skipped"
    )
  }
  record
}

#' List files that a folder import skipped
#'
#' @param x A record from [measure_read_folder()].
#' @return A tibble with the `file` and the `reason` for each skipped file.
#' @examples
#' folder <- tempfile("runs-")
#' dir.create(folder)
#' writeLines(c("time,ri", "10,0.1", "11,0.9"), file.path(folder, "good.csv"))
#' writeLines("no numbers here", file.path(folder, "notes.csv"))
#' runs <- suppressWarnings(
#'   measure_read_folder(folder, reader = measure_read_delim)
#' )
#' measure_import_problems(runs)
#' @export
measure_import_problems <- function(x) {
  if (!is_measure_record(x)) {
    cli::cli_abort("{.arg x} must be a {.cls measure_record}.")
  }
  attr(x, "import_problems", exact = TRUE) %||%
    tibble::tibble(file = character(), reason = character())
}

#' Choose the reader for a JCAMP-DX or vendor file
#'
#' JCAMP-DX text and Agilent OpenLab runs share the `.dx` extension.
#' `measure_file_format()` tells them apart, so that other tools can pick the
#' same reader as [measure_read_folder()].
#'
#' Only a `.dx` file is opened. An Agilent run is a ZIP archive and JCAMP-DX is
#' plain text. A `.dx` file that is empty or holds other binary data is an
#' error. Every other answer comes from the extension alone. The function does
#' not check that the rest of the file is valid or that chromConverter is
#' installed. The reader reports those problems.
#'
#' @param path Path of a file, or of a vendor folder such as `run-01.D`.
#' @return One string:
#'
#'   - `"jcamp"`: read it with [measure_read_jcamp()].
#'   - `"vendor"`: read it with [measure_read_chromatogram()].
#'   - `NA`: the extension belongs to neither, as for `.csv` and `.mzML`.
#' @seealso [measure_read_folder()]
#' @examples
#' spectrum <- system.file("extdata", "ir-film.jdx", package = "measure")
#' measure_file_format(spectrum)
#'
#' # The same text under the extension that Agilent also uses
#' renamed <- tempfile(fileext = ".dx")
#' file.copy(spectrum, renamed)
#' measure_file_format(renamed)
#' @export
measure_file_format <- function(path) {
  rlang::check_string(path)
  if (!file.exists(path)) {
    cli::cli_abort("{.file {path}} does not exist.")
  }
  # basename() drops the trailing slash that a folder path may carry.
  extension <- tolower(tools::file_ext(basename(path)))
  if (extension %in% c("jdx", "jcamp")) {
    return("jcamp")
  }
  if (extension != "dx") {
    return(if (extension %in% .vendor_extensions) "vendor" else NA_character_)
  }

  start <- if (dir.exists(path)) raw() else readBin(path, "raw", 4096L)
  if (identical(utils::head(start, 4L), as.raw(c(0x50, 0x4b, 0x03, 0x04)))) {
    return("vendor")
  }
  if (length(start) == 0L || any(start == as.raw(0L))) {
    cli::cli_abort(c(
      "{.file {basename(path)}} is neither JCAMP-DX text nor an Agilent run.",
      "i" = "A {.file .dx} file holds either text that starts with {.code ##TITLE=} or a ZIP archive from Agilent OpenLab."
    ))
  }
  "jcamp"
}

.vendor_folders <- "\\.(d|raw|rslt)$"

.vendor_extensions <- c(
  "d",
  "raw",
  "rslt",
  "ch",
  "uv",
  "arw",
  "cdf",
  "sms",
  "gcd",
  "lcd"
)

.import_extensions <- c("jdx", "jcamp", "dx", .vendor_extensions)

#' List runs, treating a vendor folder as one entry
#' @noRd
.folder_runs <- function(root, recursive, prefix = NULL) {
  entries <- sort(list.files(root))
  runs <- character()
  for (entry in entries) {
    relative <- if (is.null(prefix)) entry else paste(prefix, entry, sep = "/")
    full <- file.path(root, entry)
    if (!dir.exists(full) || grepl(.vendor_folders, tolower(entry))) {
      runs <- c(runs, relative)
    } else if (recursive) {
      runs <- c(runs, .folder_runs(full, TRUE, relative))
    }
  }
  runs
}

.read_known_format <- function(path) {
  # chromConverter covers more extensions than we list, so let it try a file
  # that `pattern` picked out by name.
  if (!identical(measure_file_format(path), "jcamp")) {
    return(measure_read_chromatogram(path))
  }
  stem <- .file_stem(path)
  measure_read_jcamp(
    path,
    sample_id = stem,
    injection_id = stem,
    channel_id = "signal",
    curve_id = stem,
    source_id = stem
  )
}

.rename_run <- function(record, id, stem) {
  if (!is_measure_record(record)) {
    cli::cli_abort("{.arg reader} must return a {.cls measure_record}.")
  }
  if (nrow(record$injections) != 1L) {
    cli::cli_abort(
      "{.arg reader} must return one injection per file, not {nrow(record$injections)}."
    )
  }
  # Readers name the sample after the file unless told otherwise. Any other ID
  # was set on purpose, so keep it.
  referenced <- record$injections$sample_id
  own_sample <- referenced != stem
  sample <- if (own_sample) referenced else id
  old_source <- record$sources$source_id
  new_source <- if (length(old_source) == 1L) {
    id
  } else {
    sprintf("%s#%d", rep(id, length(old_source)), seq_along(old_source))
  }

  # A record can list samples that no injection uses. Leave those alone.
  record$samples$sample_id[record$samples$sample_id == referenced] <- sample
  record$injections$sample_id <- sample
  record$injections$injection_id <- id
  record$curves$injection_id <- rep(id, nrow(record$curves))
  record$curves$curve_id <- paste(id, record$curves$channel_id, sep = "/")
  record$curves$source_id <- new_source[
    match(record$curves$source_id, old_source)
  ]
  record$sources$source_id <- new_source
  record
}

.combine_records <- function(records) {
  # A run called "a#1" can clash with the first of several sources of "a".
  old <- lapply(records, function(x) x$sources$source_id)
  if (anyDuplicated(unlist(old))) {
    new <- utils::relist(make.unique(unlist(old), sep = "~"), old)
    records <- Map(
      function(record, old, new) {
        record$curves$source_id <- new[match(record$curves$source_id, old)]
        record$sources$source_id <- new
        record
      },
      records,
      old,
      new
    )
  }
  bind <- function(table) dplyr::bind_rows(lapply(records, `[[`, table))
  # Run "a" with channel "b/ri" and run "a/b" with channel "ri" also clash.
  curves <- bind("curves")
  curves$curve_id <- make.unique(curves$curve_id, sep = "~")
  channels <- dplyr::distinct(bind("channels"))
  clash <- unique(channels$channel_id[duplicated(channels$channel_id)])
  if (length(clash) > 0L) {
    labels <- channels$channel_name[channels$channel_id == clash[1L]]
    cli::cli_abort(c(
      "Channel {.val {clash[1L]}} does not mean the same thing in every run.",
      "x" = "It is described as {.val {labels}}.",
      "i" = "Read these runs separately, or name the channels in {.arg reader}."
    ))
  }
  measure_record(
    samples = dplyr::distinct(bind("samples")),
    injections = bind("injections"),
    channels = channels,
    curves = curves,
    sources = bind("sources")
  )
}

# ------------------------------------------------------------------------------
# Records to recipes
# ------------------------------------------------------------------------------

#' Arrange a record as one row per injection
#'
#' `measure_record_table()` turns a [measure_record()] into the data frame that
#' recipe steps expect, with a measure column for each channel. Join sample
#' information to it by `sample_id`.
#'
#' A channel with a declared unit carries that unit into the recipe, so steps
#' that check units can use it. An injection without a channel has an empty
#' curve there.
#'
#' @param x A [measure_record()].
#' @param channels Channel IDs to keep. The default keeps all of them.
#' @return A tibble with `injection_id`, `sample_id`, and one measure column per
#'   channel, named by channel ID.
#' @examples
#' record <- measure_record(
#'   samples = tibble::tibble(sample_id = "s1"),
#'   injections = tibble::tibble(injection_id = "i1", sample_id = "s1"),
#'   channels = tibble::tibble(channel_id = "ri"),
#'   curves = tibble::tibble(
#'     curve_id = "c1",
#'     injection_id = "i1",
#'     channel_id = "ri",
#'     .measures = list(new_measure_tbl(1:3, c(0, 1, 0)))
#'   )
#' )
#' measure_record_table(record)
#' @export
measure_record_table <- function(x, channels = NULL) {
  if (!is_measure_record(x)) {
    cli::cli_abort("{.arg x} must be a {.cls measure_record}.")
  }
  curves <- x$curves
  available <- unique(curves$channel_id)
  channels <- channels %||% available
  unknown <- setdiff(channels, available)
  if (length(unknown) > 0L) {
    cli::cli_abort(c(
      "{.arg channels} includes {.val {unknown}}, which {?has/have} no curves.",
      "i" = "Available: {.val {available}}."
    ))
  }
  reserved <- intersect(channels, c("injection_id", "sample_id"))
  if (length(reserved) > 0L) {
    cli::cli_abort("A channel cannot be named {.val {reserved}}.")
  }

  out <- x$injections[c("injection_id", "sample_id")]
  for (channel in channels) {
    part <- curves[curves$channel_id == channel, , drop = FALSE]
    if (anyDuplicated(part$injection_id)) {
      cli::cli_abort(
        "Channel {.val {channel}} has more than one curve for an injection."
      )
    }
    for (field in c("axis_unit", "value_unit", "value_name")) {
      declared <- unique(part[[field]])
      if (length(declared) > 1L) {
        cli::cli_abort(
          "Channel {.val {channel}} mixes {.field {field}} values {.val {declared}}."
        )
      }
    }
    index <- match(out$injection_id, part$injection_id)
    column <- new_measure_list(lapply(index, function(i) {
      if (is.na(i)) new_measure_tbl() else part$.measures[[i]]
    }))
    name <- part$value_name[1L]
    unit <- part$value_unit[1L]
    if (!is.na(name) || !is.na(unit)) {
      column <- set_measure_value_metadata(
        column,
        quantity = if (is.na(name)) "detector_signal" else name,
        unit = if (is.na(unit)) NULL else unit
      )
    }
    out[[channel]] <- column
  }
  tibble::as_tibble(out)
}

# ------------------------------------------------------------------------------
# Shared helpers
# ------------------------------------------------------------------------------

.file_stem <- function(path) {
  name <- basename(path)
  stem <- sub("\\.[^.]+$", "", name)
  if (nzchar(stem)) stem else name
}

.sha256 <- function(bytes) {
  digest::digest(bytes, algo = "sha256", serialize = FALSE)
}

#' Assemble one injection into a record
#' @noRd
.import_record <- function(sample_id, injection_id, channels, sources) {
  curves <- tibble::tibble(
    curve_id = paste(injection_id, channels$channel_id, sep = "/"),
    injection_id = injection_id,
    channel_id = channels$channel_id,
    source_id = sources$source_id[channels$source],
    axis_name = channels$axis_name,
    axis_unit = channels$axis_unit,
    value_name = NA_character_,
    value_unit = channels$value_unit,
    .measures = channels$.measures
  )
  if (!is.null(channels[[".source_rows"]])) {
    curves$.source_rows <- channels$.source_rows
  }
  measure_record(
    samples = tibble::tibble(sample_id = sample_id),
    injections = tibble::tibble(
      injection_id = injection_id,
      sample_id = sample_id
    ),
    channels = channels[c("channel_id", "channel_name")],
    curves = curves,
    sources = sources
  )
}
