# Native profiles share one ASCII DCF record. The profile owns the field
# names, their canonical order, and the interpretation of each value.
.bundle_manifest_fields <- function(raw, expected, call = rlang::caller_env()) {
  if (!is.raw(raw) || length(raw) == 0L || any(raw == as.raw(0))) {
    cli::cli_abort("Bundle manifest is empty or malformed.", call = call)
  }
  if (any(as.integer(raw) > 127L)) {
    cli::cli_abort(
      "Bundle manifest must contain only ASCII fields.",
      call = call
    )
  }
  text <- sub("\n$", "", rawToChar(raw))
  if (!nzchar(text)) {
    cli::cli_abort("Bundle manifest is empty or malformed.", call = call)
  }
  lines <- sub("\r$", "", strsplit(text, "\n", fixed = TRUE)[[1L]])
  # Check before read.dcf() can combine repeated fields.
  field_lines <- lines[nzchar(lines) & !grepl("^[[:space:]]", lines)]
  field_keys <- sub(":.*$", "", field_lines)
  if (anyDuplicated(field_keys)) {
    cli::cli_abort("Bundle manifest has duplicate fields.", call = call)
  }
  connection <- textConnection(text, open = "r")
  on.exit(close(connection), add = TRUE)
  dcf <- tryCatch(
    read.dcf(connection, all = TRUE),
    error = function(error) {
      cli::cli_abort(
        "Bundle manifest is not a single fixed DCF record.",
        call = call
      )
    }
  )
  if (!is.data.frame(dcf) || nrow(dcf) != 1L) {
    cli::cli_abort(
      "Bundle manifest is not a single fixed DCF record.",
      call = call
    )
  }
  keys <- names(dcf)
  if (
    anyDuplicated(keys) ||
      length(keys) != length(expected) ||
      !setequal(keys, expected)
  ) {
    cli::cli_abort(
      "Bundle manifest has missing, duplicate, or unknown fields.",
      call = call
    )
  }
  fields <- unlist(dcf[1L, , drop = FALSE], use.names = TRUE)
  fields[expected]
}
