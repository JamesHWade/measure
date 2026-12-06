#!/usr/bin/env Rscript
# Command-line structural conformance checker for measure native bundles (#232).
#
# Usage:
#   Rscript check-measure-bundle.R <bundle_dir>
#     [--profile=auto|measure-record|measure-nd|measure-acquisition]
#     [--require-parser]
#     [--max-bytes=<integer>]
#     [--json]
#
# Exit codes:
#   0 = structurally conforming bundle
#   1 = conformance violations detected
#   2 = invalid command-line arguments

parse_cli_args <- function(args) {
  out <- list(
    path = NULL,
    profile = "auto",
    require_parser = FALSE,
    max_bytes = 100 * 1024^2,
    json = FALSE
  )
  for (arg in args) {
    if (identical(arg, "--require-parser")) {
      out$require_parser <- TRUE
    } else if (identical(arg, "--json")) {
      out$json <- TRUE
    } else if (startsWith(arg, "--profile=")) {
      prof <- sub("^--profile=", "", arg)
      if (
        !(prof %in%
          c("auto", "measure-record", "measure-nd", "measure-acquisition"))
      ) {
        stop(paste0("Unsupported --profile value: ", prof), call. = FALSE)
      }
      out$profile <- prof
    } else if (startsWith(arg, "--max-bytes=")) {
      raw_val <- sub("^--max-bytes=", "", arg)
      if (!grepl("^[0-9]+$", raw_val)) {
        stop(
          "Invalid --max-bytes value: must be a positive integer.",
          call. = FALSE
        )
      }
      val <- suppressWarnings(as.numeric(raw_val))
      if (
        is.na(val) ||
          !is.finite(val) ||
          val <= 0 ||
          val > .Machine$integer.max
      ) {
        stop(
          "Invalid --max-bytes value: out of supported integer range.",
          call. = FALSE
        )
      }
      out$max_bytes <- val
    } else if (startsWith(arg, "--")) {
      stop(paste0("Unknown flag: ", arg), call. = FALSE)
    } else if (is.null(out$path)) {
      out$path <- arg
    } else {
      stop(paste0("Unexpected positional argument: ", arg), call. = FALSE)
    }
  }
  if (is.null(out$path) || !nzchar(out$path)) {
    stop(
      "Usage: Rscript check-measure-bundle.R <bundle_dir> [--profile=auto|measure-record|measure-nd|measure-acquisition] [--require-parser] [--json]",
      call. = FALSE
    )
  }
  out
}

main <- function() {
  parsed <- tryCatch(
    parse_cli_args(commandArgs(trailingOnly = TRUE)),
    error = function(e) {
      message(conditionMessage(e))
      quit(status = 2L)
    }
  )

  result <- measure::check_measure_bundle(
    path = parsed$path,
    profile = parsed$profile,
    require_parser = parsed$require_parser,
    max_bytes = parsed$max_bytes
  )

  if (isTRUE(parsed$json)) {
    payload <- list(
      valid = result$valid,
      path = result$path,
      profile = result$profile,
      profile_version = result$profile_version,
      has_annotations = result$has_annotations,
      has_parser_declaration = result$has_parser_declaration,
      parser = if (is.null(result$parser)) {
        NULL
      } else {
        list(
          parser_name = result$parser$parser_name,
          parser_version = result$parser$parser_version,
          source_format = result$parser$source_format,
          instrument_family = result$parser$instrument_family
        )
      },
      violations = result$violations
    )
    cat(
      jsonlite::toJSON(payload, auto_unbox = TRUE, pretty = TRUE, na = "null"),
      "\n"
    )
  } else {
    print(result)
  }

  quit(status = if (isTRUE(result$valid)) 0L else 1L)
}

main()
