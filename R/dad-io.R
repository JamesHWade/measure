# ==============================================================================
# DAD evidence bundle: a directory of text files that reads back unchanged
# ==============================================================================

#' Save and read the evidence behind a DAD result
#'
#' `write_measure_dad_evidence()` saves a DAD result as a directory of CSV and
#' JSON files. People and other programs can open them, and
#' `read_measure_dad_evidence()` restores the same object.
#'
#' @param x A result of [measure_dad_prepare()], [measure_dad_peaks()],
#'   [measure_dad_deconvolve()], [measure_dad_process()] or
#'   [measure_dad_batch()].
#' @param path Directory to create. It must not exist, or must be empty.
#'
#' @section Files:
#' * `manifest.json` names the format and its version, and holds the SHA-256
#'   digest of every other file.
#' * `state.json` holds the object. Each number is text with 17 significant
#'   digits, so it reads back exactly.
#' * `arrays/` holds the large numeric matrices, one CSV each, without headers.
#' * For one decomposition, `components.csv`, `candidates.csv`,
#'   `conditions.csv`, `operations.csv`, `profiles.csv`, `spectra.csv` and
#'   `descriptors.csv` are copies for other software. For a run or batch there
#'   are `components.csv` and `windows.csv`. They are not read back.
#'
#' Reading checks every digest and stops if a file is missing, added or changed.
#' The digests catch accidents. They are not a signature, because somebody who
#' edits a file can also edit the manifest.
#'
#' @return `write_measure_dad_evidence()` returns `path` invisibly.
#'   `read_measure_dad_evidence()` returns the saved object. The errors kept in a
#'   batch come back as plain errors with the same message.
#' @family dad-analysis
#' @examples
#' values <- outer(dnorm(1:60, 30, 4), dnorm(1:8, 4, 2)) * 100
#' fit <- measure_dad_deconvolve(values, shape = "gaussian")
#' path <- file.path(tempdir(), "dad-evidence")
#' write_measure_dad_evidence(fit, path)
#' list.files(path)
#' identical(read_measure_dad_evidence(path), fit)
#' unlink(path, recursive = TRUE)
#' @export
write_measure_dad_evidence <- function(x, path) {
  kinds <- c(
    "measure_dad_deconvolution",
    "measure_dad_run",
    "measure_dad_batch",
    "measure_dad_signal",
    "measure_dad_peaks"
  )
  if (!inherits(x, kinds)) {
    cli::cli_abort(
      "{.arg x} must be a DAD result, not {.obj_type_friendly {x}}."
    )
  }
  rlang::check_string(path, allow_empty = FALSE)
  if (file.exists(path) && (!dir.exists(path) || length(dir(path)) > 0L)) {
    cli::cli_abort("{.arg path} already exists and is not an empty directory.")
  }
  if (inherits(x, "measure_dad_batch")) {
    x$errors <- lapply(x$errors, function(e) {
      simpleError(cli::ansi_strip(conditionMessage(e)))
    })
  }

  # Build next to the target, so a failed export leaves no partial bundle.
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  work <- tempfile(paste0(basename(path), "-"), tmpdir = dirname(path))
  dir.create(file.path(work, "arrays"), recursive = TRUE)
  on.exit(unlink(work, recursive = TRUE), add = TRUE)

  store <- new.env(parent = emptyenv())
  store$dir <- work
  store$seen <- character()
  state <- .dad_encode(x, store)
  .dad_write_json(state, file.path(work, "state.json"))
  tables <- .dad_evidence_tables(x)
  for (name in names(tables)) {
    utils::write.csv(
      tables[[name]],
      file.path(work, paste0(name, ".csv")),
      row.names = FALSE,
      na = "",
      fileEncoding = "UTF-8"
    )
  }
  files <- sort(list.files(work, recursive = TRUE), method = "radix")
  .dad_write_json(
    list(
      format = "measure-dad-evidence",
      version = 1L,
      kind = class(x)[1L],
      measure_version = as.character(utils::packageVersion("measure")),
      files = lapply(files, function(file) {
        list(file = file, sha256 = .dad_file_digest(file.path(work, file)))
      })
    ),
    file.path(work, "manifest.json")
  )
  if (dir.exists(path)) {
    unlink(path, recursive = TRUE)
  }
  if (!file.rename(work, path)) {
    cli::cli_abort("Could not create {.path {path}}.")
  }
  invisible(path)
}

#' @rdname write_measure_dad_evidence
#' @export
read_measure_dad_evidence <- function(path) {
  rlang::check_string(path, allow_empty = FALSE)
  manifest <- .dad_read_json(
    file.path(path, "manifest.json"),
    "measure-dad-evidence"
  )
  listed <- vapply(manifest$files, `[[`, "", "file")
  digests <- vapply(manifest$files, `[[`, "", "sha256")
  present <- setdiff(list.files(path, recursive = TRUE), "manifest.json")
  if (!setequal(listed, present) || anyDuplicated(listed)) {
    odd <- union(setdiff(listed, present), setdiff(present, listed))
    cli::cli_abort("The bundle has missing or extra files: {.file {odd}}.")
  }
  found <- vapply(
    file.path(path, listed),
    .dad_file_digest,
    "",
    USE.NAMES = FALSE
  )
  if (any(found != digests)) {
    cli::cli_abort(
      "The digest does not match for {.file {listed[found != digests]}}."
    )
  }
  store <- new.env(parent = emptyenv())
  store$dir <- path
  store$files <- listed
  out <- .dad_decode(
    .record_codec_parse_json(.dad_read_text(file.path(path, "state.json"))),
    store
  )
  if (!inherits(out, manifest$kind)) {
    cli::cli_abort("The bundle does not hold a {.cls {manifest$kind}}.")
  }
  out
}

.dad_evidence_tables <- function(x) {
  flat <- function(d) {
    d[vapply(d, function(v) !is.list(v), logical(1))]
  }
  if (inherits(x, "measure_dad_deconvolution")) {
    label <- function(m, first, name) {
      out <- tibble::as_tibble(as.data.frame(m, optional = TRUE))
      tibble::add_column(out, !!name := first, .before = 1L)
    }
    ids <- x$components$component_id
    spectra <- t(x$spectra)
    dimnames(spectra) <- list(NULL, ids)
    out <- list(
      components = tibble::add_column(
        flat(x$components),
        status = rep(x$status, x$n_components),
        .before = "usable"
      ),
      candidates = flat(x$candidates),
      conditions = x$conditions,
      operations = flat(x$signal$operations),
      descriptors = .dad_descriptors(x$units)
    )
    out$shape_comparison <- x$shape_comparison
    if (x$n_components > 0L) {
      out$profiles <- label(x$profiles, x$times, "time")
      out$spectra <- label(spectra, x$wavelengths, "wavelength")
    }
    out
  } else if (inherits(x, c("measure_dad_run", "measure_dad_batch"))) {
    list(
      components = flat(tidy(x, "components")),
      windows = flat(x$summary)
    )
  } else if (inherits(x, "measure_dad_peaks")) {
    list(
      peaks = x$peaks,
      windows = x$windows,
      trace = tibble::as_tibble(x$trace)
    )
  } else {
    list(operations = flat(x$operations))
  }
}

# --- Typed JSON ---------------------------------------------------------------

# Only these classes can be restored, so a bundle cannot pick a method to run.
.dad_known_classes <- c(
  "tbl_df",
  "tbl",
  "data.frame",
  "measure_tbl",
  "measure_dad_signal",
  "measure_dad_peaks",
  "measure_dad_purity",
  "measure_dad_deconvolution",
  "measure_dad_run",
  "measure_dad_batch",
  "measure_dad_settings",
  "simpleError",
  "error",
  "condition"
)

.dad_format <- function(v) {
  v <- as.vector(v)
  if (is.double(v)) {
    out <- sprintf("%.17g", v)
    out[is.nan(v)] <- "NaN"
    out[is.na(v) & !is.nan(v)] <- NA_character_
    out[is.infinite(v)] <- ifelse(v[is.infinite(v)] > 0, "Inf", "-Inf")
    out
  } else if (is.logical(v)) {
    ifelse(v, "T", "F")
  } else {
    as.character(v)
  }
}

.dad_parse <- function(text, type) {
  switch(
    type,
    double = .dad_parse_double(text),
    integer = as.integer(text),
    logical = text == "T",
    character = text
  )
}

#' `as.double()` can miss the last bit, so let the JSON parser read the numbers
#' @noRd
.dad_parse_double <- function(text) {
  out <- rep(NA_real_, length(text))
  out[text %in% "NaN"] <- NaN
  out[text %in% "Inf"] <- Inf
  out[text %in% "-Inf"] <- -Inf
  finite <- which(!is.na(text) & !text %in% c("NaN", "Inf", "-Inf"))
  if (length(finite) > 0L) {
    values <- .record_codec_parse_json(
      paste0("[", paste(text[finite], collapse = ","), "]")
    )
    out[finite] <- as.double(unlist(values))
  }
  out
}

#' Encode an object as a list that JSON can hold without loss
#'
#' With a store, matrices of more than 64 numbers go to CSV files, and equal
#' matrices share one.
#' @noRd
.dad_encode <- function(x, store = NULL) {
  if (is.null(x)) {
    return(NULL)
  }
  type <- typeof(x)
  if (!type %in% c("double", "integer", "logical", "character", "list")) {
    cli::cli_abort("Values of type {.val {type}} cannot be saved.")
  }
  extra <- attributes(x)
  known <- c("names", "dim", "dimnames", "class", "row.names", "dim_units")
  if (!all(names(extra) %in% known)) {
    cli::cli_abort(
      "Attribute {.field {setdiff(names(extra), known)}} cannot be saved."
    )
  }
  unknown <- setdiff(extra$class, .dad_known_classes)
  if (length(unknown) > 0L) {
    cli::cli_abort("Objects of class {.cls {unknown}} cannot be saved.")
  }
  out <- list(type = type)
  if (!is.null(extra$class)) {
    out$class <- I(extra$class)
  }
  if (!is.null(extra$names)) {
    out$names <- I(extra$names)
  }
  if (!is.null(extra$dim)) {
    out$dim <- I(extra$dim)
  }
  if (!is.null(extra$dimnames)) {
    out$dimnames <- lapply(unname(extra$dimnames), function(n) {
      if (!is.null(n)) I(n)
    })
  }
  if (!is.null(extra$row.names)) {
    out$rows <- .row_names_info(x, 2L)
  }
  if (type == "list") {
    out$value <- unname(lapply(unclass(x), .dad_encode, store = store))
    return(out)
  }
  if (
    !is.null(store) &&
      length(extra$dim) == 2L &&
      length(x) > 64L &&
      type %in% c("double", "integer", "logical")
  ) {
    out$file <- .dad_store_matrix(x, store)
  } else {
    out$value <- I(.dad_format(x))
  }
  out
}

.dad_store_matrix <- function(x, store) {
  text <- .dad_format(x)
  text[is.na(text)] <- "NA"
  dim(text) <- dim(x)
  lines <- do.call(
    paste,
    c(lapply(seq_len(ncol(text)), function(j) text[, j]), sep = ",")
  )
  key <- digest::digest(lines, algo = "sha256")
  if (!key %in% names(store$seen)) {
    file <- sprintf("arrays/m%03d.csv", length(store$seen) + 1L)
    .dad_write_text(lines, file.path(store$dir, file))
    store$seen[[key]] <- file
  }
  store$seen[[key]]
}

.dad_decode <- function(x, store = NULL) {
  if (is.null(x)) {
    return(NULL)
  }
  bad <- function() {
    cli::cli_abort("The file is not a valid DAD state.", call = NULL)
  }
  if (!is.list(x) || !rlang::is_string(x$type)) {
    bad()
  }
  text <- function(v) {
    vapply(
      v,
      function(e) if (is.null(e)) NA_character_ else as.character(e),
      ""
    )
  }
  size <- if (!is.null(x$dim)) as.integer(text(x$dim))
  if (x$type == "list") {
    out <- lapply(x$value, .dad_decode, store = store)
  } else if (!is.null(x$file)) {
    if (is.null(store) || !x$file %in% store$files || length(size) != 2L) {
      bad()
    }
    cells <- strsplit(
      readLines(file.path(store$dir, x$file), encoding = "UTF-8"),
      ",",
      fixed = TRUE
    )
    if (length(cells) != size[1L] || any(lengths(cells) != size[2L])) {
      bad()
    }
    cells <- matrix(unlist(cells), nrow = size[2L])
    cells[cells == "NA"] <- NA_character_
    out <- .dad_parse(as.vector(t(cells)), x$type)
  } else {
    out <- .dad_parse(text(x$value), x$type)
  }
  if (is.null(out) || (!is.null(size) && length(out) != prod(size))) {
    bad()
  }
  if (!is.null(size)) {
    dim(out) <- size
  }
  if (!is.null(x$dimnames)) {
    dimnames(out) <- lapply(x$dimnames, function(n) {
      if (!is.null(n)) text(n)
    })
  }
  if (!is.null(x$names)) {
    names(out) <- text(x$names)
  }
  if (!is.null(x$class)) {
    classes <- text(x$class)
    if (!all(classes %in% .dad_known_classes)) {
      bad()
    }
    if (!is.null(x$rows)) {
      attr(out, "row.names") <- .set_row_names(abs(as.integer(x$rows)))
    }
    class(out) <- classes
  }
  out
}

.dad_write_text <- function(lines, path) {
  con <- file(path, "wb")
  on.exit(close(con))
  writeLines(enc2utf8(lines), con, sep = "\n", useBytes = TRUE)
}

.dad_read_text <- function(path) {
  paste(readLines(path, encoding = "UTF-8", warn = FALSE), collapse = "\n")
}

.dad_write_json <- function(x, path) {
  .dad_write_text(
    jsonlite::toJSON(
      x,
      auto_unbox = TRUE,
      null = "null",
      na = "null",
      pretty = 1
    ),
    path
  )
}

.dad_read_json <- function(path, format, call = rlang::caller_env()) {
  if (!file.exists(path)) {
    cli::cli_abort("{.path {path}} does not exist.", call = call)
  }
  out <- tryCatch(
    .record_codec_parse_json(.dad_read_text(path)),
    error = function(e) NULL
  )
  if (!is.list(out) || !identical(out$format, format)) {
    cli::cli_abort("{.path {path}} is not a {.val {format}} file.", call = call)
  }
  if (!identical(as.integer(out$version), 1L)) {
    cli::cli_abort(
      "{.path {path}} has format version {.val {out$version}}; this version of measure reads 1.",
      call = call
    )
  }
  out
}

.dad_file_digest <- function(path) {
  digest::digest(path, algo = "sha256", file = TRUE)
}
