# Both Bruker readers use the same JCAMP parameter syntax. Hash the exact
# bytes that supply the parameter table, before interpreting line endings.
.bruker_parse_jcamp_params <- function(
  path,
  max_bytes = 4 * 1024^2,
  nul_message = "Bruker parameter file {.path {path}} contains a NUL byte.",
  call = rlang::caller_env()
) {
  if (!rlang::is_string(path) || !file.exists(path)) {
    cli::cli_abort(
      "Bruker parameter file {.path {path}} does not exist.",
      call = call
    )
  }
  bytes <- .record_read_raw(path, max_bytes, call = call)
  if (any(bytes == as.raw(0L))) {
    cli::cli_abort(nul_message, call = call)
  }
  lines <- strsplit(rawToChar(bytes), "\r\n|\r|\n", perl = TRUE)[[1L]]

  # Comments and malformed headers still end the preceding value.
  header <- startsWith(lines, "##")
  boundaries <- which(header | startsWith(lines, "$$"))
  ends <- c(boundaries[-1L] - 1L, length(lines))
  starts <- boundaries[header[boundaries]]
  ends <- ends[header[boundaries]]
  body <- substring(lines[starts], 3L)
  eq <- regexpr("=", body, fixed = TRUE)
  valid <- which(eq >= 2L)
  keys <- trimws(substr(body[valid], 1L, eq[valid] - 1L))
  values <- vapply(
    valid,
    function(i) {
      value <- trimws(substring(body[i], eq[i] + 1L))
      if (starts[i] < ends[i]) {
        continuation <- lines[(starts[i] + 1L):ends[i]]
        value <- paste(c(value, trimws(continuation)), collapse = " ")
      }
      value
    },
    character(1)
  )

  # Scalar lookups use the first occurrence. Preserve all entries in order.
  keep <- !duplicated(keys)
  list(
    params = as.list(stats::setNames(values[keep], keys[keep])),
    raw_params = tibble::tibble(key = keys, value = values),
    sha256 = digest::digest(bytes, algo = "sha256", serialize = FALSE)
  )
}

.bruker_strip_angle <- function(x) {
  if (is.na(x) || !nzchar(x)) {
    return(NA_character_)
  }
  sub("^<(.*)>$", "\\1", trimws(x))
}

.bruker_parse_scalar_num <- function(params, key) {
  val <- params[[key]]
  if (is.null(val) || is.na(val) || !nzchar(trimws(val))) {
    return(NA_real_)
  }
  suppressWarnings(as.numeric(trimws(val)))
}

.bruker_parse_scalar_int <- function(params, key) {
  num <- .bruker_parse_scalar_num(params, key)
  if (is.na(num) || !is.finite(num)) {
    return(NA_integer_)
  }
  as.integer(round(num))
}
