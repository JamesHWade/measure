# Decode one continuous infrared or 1D NMR spectrum using the declared layout.
jcamp_decode <- function(block) {
  headers <- block$headers
  get <- function(key, required = TRUE) {
    value <- unname(headers[names(headers) == key])
    if (!length(value) && !required) {
      return(NULL)
    }
    if (length(value) != 1L || !nzchar(value)) {
      cli::cli_abort(
        "Expected one nonblank JCAMP declaration for {.val {key}}."
      )
    }
    value
  }
  number <- function(key) .record_parse_double(get(key), key)
  mode <- block$mode
  title <- get("TITLE")
  data_type <- toupper(get("DATATYPE"))
  if (!data_type %in% c("INFRARED SPECTRUM", "NMR SPECTRUM")) {
    cli::cli_abort(
      "Expected a single INFRARED SPECTRUM or NMR SPECTRUM."
    )
  }
  version <- get("JCAMPDX")
  supported_versions <- if (data_type == "NMR SPECTRUM") {
    c("4.24", "5.00", "5.01", "6.00")
  } else {
    c("4.24", "5.00", "5.01")
  }
  if (!version %in% supported_versions) {
    cli::cli_abort("Unsupported JCAMP-DX version {.val {version}}.")
  }

  if (mode == "NTUPLES") {
    if (data_type != "NMR SPECTRUM") {
      cli::cli_abort("NTUPLES decoding is only supported for 1D NMR spectra.")
    }
    data_class <- get("DATACLASS", FALSE)
    if (!is.null(data_class) && toupper(data_class) != "NTUPLES") {
      cli::cli_abort(
        "Unsupported DATA CLASS {.val {data_class}} for {.val NTUPLES}."
      )
    }
    return(jcamp_decode_ntuples(block, get, title))
  }

  data_class <- get("DATACLASS", FALSE)
  if (!is.null(data_class) && toupper(data_class) != mode) {
    cli::cli_abort(
      "Unsupported DATA CLASS {.val {data_class}} for {.val {mode}}."
    )
  }
  form <- toupper(gsub("[[:space:]]", "", get(mode)))
  expected <- if (mode == "XYDATA") "(X++(Y..Y))" else "(XY..XY)"
  if (form != expected) {
    cli::cli_abort(
      "Expected uncompressed {.val {expected}} data in {.val {mode}}."
    )
  }

  n <- number("NPOINTS")
  if (n < 1 || n > 1000000L || n != trunc(n)) {
    cli::cli_abort("NPOINTS must be a whole number between 1 and 1,000,000.")
  }
  n <- as.integer(n)
  xf <- number("XFACTOR")
  yf <- number("YFACTOR")
  if (xf == 0 || yf == 0) {
    cli::cli_abort("JCAMP scale factors must be nonzero.")
  }
  first <- get("FIRSTX", mode == "XYDATA")
  last <- get("LASTX", mode == "XYDATA")
  if (xor(is.null(first), is.null(last))) {
    cli::cli_abort("Declare FIRSTX and LASTX together.")
  }
  if (!is.null(first)) {
    first <- .record_parse_double(first, "FIRSTX")
    last <- .record_parse_double(last, "LASTX")
  }
  if (mode == "XYPOINTS" && length(block$lines) > n) {
    cli::cli_abort("Data line count exceeds NPOINTS.")
  }

  if (mode == "XYDATA") {
    if (n == 1L && first != last) {
      cli::cli_abort("A one-point XYDATA grid must have equal endpoints.")
    }
    x <- seq(first, last, length.out = n)
    if (n > 1L && !(all(diff(x) > 0) || all(diff(x) < 0))) {
      cli::cli_abort("Coordinates must be strictly ascending or descending.")
    }
    has_asdf <- data_type == "NMR SPECTRUM" &&
      !jcamp_is_affn_xydata(block$lines)
    y <- if (has_asdf) {
      jcamp_decode_asdf(block$lines, x, xf, yf, n)
    } else {
      if (length(block$lines) > n) {
        cli::cli_abort("Data line count exceeds NPOINTS.")
      }
      jcamp_decode_xydata_affn(block$lines, x, xf, yf, n)
    }
  } else {
    pairs <- gsub("[[:blank:]]*,[[:blank:]]*", ",", block$lines, perl = TRUE)
    pairs <- unlist(
      strsplit(pairs, "[;[:blank:]]+", perl = TRUE),
      use.names = FALSE
    )
    if (length(pairs) != n) {
      cli::cli_abort("XYPOINTS point count disagrees with NPOINTS.")
    }
    comma <- regexpr(",", pairs, fixed = TRUE)
    if (any(comma <= 1L)) {
      cli::cli_abort("Expected an X,Y pair in XYPOINTS.")
    }
    x <- jcamp_scaled(substr(pairs, 1L, comma - 1L), xf, "XYPOINTS X")
    values <- substring(pairs, comma + 1L)
    if (!is.null(first)) {
      endpoints <- c(x[1L], x[n])
      declared <- c(first, last)
      gaps <- if (n == 1L) {
        c(Inf, Inf)
      } else {
        abs(c(x[2L] - x[1L], x[n] - x[n - 1L]))
      }
      error <- abs(endpoints - declared)
      rounding <- if (abs(xf) == 1) {
        0
      } else {
        2 * .Machine$double.eps * pmax(abs(declared), abs(endpoints))
      }
      if (any(error > rounding | (error != 0 & error >= gaps / 2))) {
        cli::cli_abort("XYPOINTS coordinates disagree with FIRSTX or LASTX.")
      }
    }
    if (n > 1L && !(all(diff(x) > 0) || all(diff(x) < 0))) {
      cli::cli_abort("Coordinates must be strictly ascending or descending.")
    }
    y <- rep(NA_real_, n)
    observed <- values != "?"
    y[observed] <- jcamp_scaled(values[observed], yf, "signal")
  }
  list(
    x = x,
    y = y,
    x_unit = get("XUNITS"),
    y_unit = get("YUNITS"),
    x_label = get("XLABEL", FALSE),
    y_label = get("YLABEL", FALSE),
    title = title
  )
}

jcamp_is_affn_xydata <- function(lines) {
  if (!length(lines)) {
    return(TRUE)
  }
  affn_re <- "^(?:\\?|[+-]?(?:[0-9]+(?:\\.[0-9]*)?|\\.[0-9]+)(?:[eE][+-]?[0-9]+)?)$"
  tokens <- unlist(
    strsplit(trimws(lines), "[[:space:]]+", perl = TRUE),
    use.names = FALSE
  )
  length(tokens) > 0L && all(grepl(affn_re, tokens, perl = TRUE))
}

jcamp_decode_xydata_affn <- function(lines, x, xf, yf, n) {
  rows <- strsplit(lines, "[[:space:]]+", perl = TRUE)
  sizes <- lengths(rows)
  if (any(sizes < 2L) || sum(sizes - 1L) != n) {
    cli::cli_abort(
      "XYDATA needs an X anchor per line and NPOINTS observations in total."
    )
  }
  tokens <- unlist(rows, use.names = FALSE)
  anchor_index <- cumsum(c(1L, utils::head(sizes, -1L)))
  anchors <- jcamp_scaled(tokens[anchor_index], xf, "XYDATA anchor")
  values <- tokens[-anchor_index]
  starts <- anchor_index - seq_along(anchor_index) + 1L
  # Historical instruments rounded line anchors. Each must still identify
  # the same grid point unambiguously. DELTAX is only nominal in JCAMP-DX.
  jcamp_check_anchors(anchors, x, starts)
  y <- rep(NA_real_, n)
  observed <- values != "?"
  y[observed] <- jcamp_scaled(values[observed], yf, "signal")
  y
}

jcamp_check_anchors <- function(anchors, x, starts) {
  n <- length(x)
  if (any(starts < 1L | starts > n)) {
    cli::cli_abort("XYDATA line anchor falls outside the declared grid.")
  }
  interval <- if (n == 1L) 0 else abs(x[2L] - x[1L])
  half_step <- if (is.infinite(interval)) {
    abs(x[2L] / 2 - x[1L] / 2)
  } else {
    interval / 2
  }
  error <- abs(anchors - x[starts])
  if (any(error != 0 & error >= half_step)) {
    cli::cli_abort(
      "XYDATA line anchor is inconsistent with the declared grid."
    )
  }
  invisible(NULL)
}

jcamp_decode_ntuples <- function(block, get, title) {
  num_dim <- get("NUMDIM", FALSE)
  if (!is.null(num_dim)) {
    dim_val <- .record_parse_double(num_dim, "NUM DIM")
    if (dim_val != 1) {
      cli::cli_abort(
        "Expected a 1D NMR spectrum; multidimensional NTUPLES are not supported."
      )
    }
  }
  split_tuple <- function(key) {
    raw <- get(key)
    parts <- trimws(strsplit(raw, ",", fixed = TRUE)[[1L]])
    if (grepl(",[[:space:]]*$", raw, perl = TRUE)) {
      parts <- c(parts, "")
    }
    parts
  }

  symbols <- toupper(split_tuple("SYMBOL"))
  var_names <- split_tuple("VARNAME")
  var_types <- toupper(split_tuple("VARTYPE"))
  var_forms <- toupper(split_tuple("VARFORM"))
  var_dims <- split_tuple("VARDIM")
  units <- split_tuple("UNITS")
  firsts <- split_tuple("FIRST")
  lasts <- split_tuple("LAST")
  factors <- split_tuple("FACTOR")

  k <- length(symbols)
  tuple_lengths <- c(
    length(var_names),
    length(var_types),
    length(var_forms),
    length(var_dims),
    length(units),
    length(firsts),
    length(lasts),
    length(factors)
  )
  if (k < 2L || any(tuple_lengths != k)) {
    cli::cli_abort(
      "NTUPLES variable metadata declarations must have matching lengths."
    )
  }
  if (sum(var_types == "INDEPENDENT") != 1L) {
    cli::cli_abort(
      "Expected a 1D NMR spectrum with exactly one INDEPENDENT NTUPLES axis."
    )
  }

  parsed_tables <- lapply(block$tables, function(tbl) {
    spec <- toupper(gsub("[[:space:]]", "", tbl$form))
    spec <- sub(",(XYDATA|PROFILE)$", "", spec, perl = TRUE)
    m <- regexec("^\\(([A-Z0-9]+)\\+\\+\\(([A-Z0-9]+)\\.\\.\\2\\)\\)$", spec)
    hit <- regmatches(spec, m)[[1L]]
    if (length(hit) != 3L) {
      return(NULL)
    }
    list(x_sym = hit[2L], y_sym = hit[3L], lines = tbl$lines)
  })
  parsed_tables <- Filter(Negate(is.null), parsed_tables)
  real_tables <- Filter(function(t) t$y_sym == "R", parsed_tables)
  if (!length(real_tables)) {
    real_tables <- Filter(function(t) t$y_sym == "Y", parsed_tables)
  }
  if (length(real_tables) != 1L) {
    cli::cli_abort(
      "Expected one 1D real-spectrum DATA TABLE in NTUPLES."
    )
  }
  tbl <- real_tables[[1L]]

  x_idx <- match(tbl$x_sym, symbols)
  y_idx <- match(tbl$y_sym, symbols)
  if (is.na(x_idx) || is.na(y_idx)) {
    cli::cli_abort(
      "DATA TABLE symbols {.val {tbl$x_sym}} and {.val {tbl$y_sym}} are missing from SYMBOL."
    )
  }
  if (var_types[x_idx] != "INDEPENDENT" || var_types[y_idx] != "DEPENDENT") {
    cli::cli_abort(
      "NTUPLES DATA TABLE must map an INDEPENDENT axis to a DEPENDENT ordinate."
    )
  }

  nx <- .record_parse_double(var_dims[x_idx], "VAR DIM")
  ny <- .record_parse_double(var_dims[y_idx], "VAR DIM")
  if (nx != ny || nx < 1 || nx > 1000000L || nx != trunc(nx)) {
    cli::cli_abort(
      "NTUPLES VAR DIM for X and Y must match and be whole numbers between 1 and 1,000,000."
    )
  }
  n <- as.integer(nx)

  first <- .record_parse_double(firsts[x_idx], "FIRST")
  last <- .record_parse_double(lasts[x_idx], "LAST")
  xf <- .record_parse_double(factors[x_idx], "FACTOR")
  yf <- .record_parse_double(factors[y_idx], "FACTOR")
  if (xf == 0 || yf == 0) {
    cli::cli_abort("NTUPLES scale factors must be nonzero.")
  }
  if (n == 1L && first != last) {
    cli::cli_abort("A one-point NTUPLES grid must have equal endpoints.")
  }
  x <- seq(first, last, length.out = n)
  if (n > 1L && !(all(diff(x) > 0) || all(diff(x) < 0))) {
    cli::cli_abort("Coordinates must be strictly ascending or descending.")
  }

  y_form <- var_forms[y_idx]
  if (!y_form %in% c("AFFN", "ASDF")) {
    cli::cli_abort("Unsupported NTUPLES VAR FORM {.val {y_form}}.")
  }
  y <- if (y_form == "ASDF") {
    jcamp_decode_asdf(tbl$lines, x, xf, yf, n)
  } else {
    jcamp_decode_xydata_affn(tbl$lines, x, xf, yf, n)
  }

  x_unit <- units[x_idx]
  y_unit <- units[y_idx]
  if (!nzchar(x_unit) || !nzchar(y_unit)) {
    cli::cli_abort("NTUPLES UNITS must be nonblank for X and Y.")
  }
  x_label <- if (nzchar(var_names[x_idx])) var_names[x_idx] else NULL
  y_label <- if (nzchar(var_names[y_idx])) var_names[y_idx] else NULL

  list(
    x = x,
    y = y,
    x_unit = x_unit,
    y_unit = y_unit,
    x_label = x_label,
    y_label = y_label,
    title = title
  )
}

jcamp_decode_asdf <- function(lines, x, xf, yf, n) {
  if (!length(lines)) {
    cli::cli_abort("ASDF table contains no data rows.")
  }
  sqz_pos <- c(
    "@" = 0L,
    A = 1L,
    B = 2L,
    C = 3L,
    D = 4L,
    E = 5L,
    F = 6L,
    G = 7L,
    H = 8L,
    I = 9L
  )
  sqz_neg <- c(
    a = -1L,
    b = -2L,
    c = -3L,
    d = -4L,
    e = -5L,
    f = -6L,
    g = -7L,
    h = -8L,
    i = -9L
  )
  dif_pos <- c(
    "%" = 0L,
    J = 1L,
    K = 2L,
    L = 3L,
    M = 4L,
    N = 5L,
    O = 6L,
    P = 7L,
    Q = 8L,
    R = 9L
  )
  dif_neg <- c(
    j = -1L,
    k = -2L,
    l = -3L,
    m = -4L,
    n = -5L,
    o = -6L,
    p = -7L,
    q = -8L,
    r = -9L
  )
  dup_map <- c(
    S = 1L,
    T = 2L,
    U = 3L,
    V = 4L,
    W = 5L,
    X = 6L,
    Y = 7L,
    Z = 8L,
    s = 9L
  )

  # In ASDF, `e` and `E` are SQZ digits (-5 and +5), so only signed exponents
  # (`e+`/`e-`/`E+`/`E-`) belong to a scientific-notation X anchor or number.
  anchor_re <- "^([+-]?(?:[0-9]+(?:\\.[0-9]*)?|\\.[0-9]+)(?:[eE][+-][0-9]+)?)(.*)$"
  tok_re <- "[@A-Ia-i%J-Rj-rS-Zs][0-9]*|\\?|[+-]?(?:[0-9]+(?:\\.[0-9]*)?|\\.[0-9]+)(?:[eE][+-][0-9]+)?"

  y_raw <- rep(NA_real_, n)
  anchors <- numeric(length(lines))
  starts <- integer(length(lines))
  out_pos <- 0L
  prev_last <- NA_real_
  prev_used_dif <- FALSE

  for (line_idx in seq_along(lines)) {
    ln <- lines[line_idx]
    m <- regexec(anchor_re, ln, perl = TRUE)
    hit <- regmatches(ln, m)[[1L]]
    if (length(hit) != 3L) {
      cli::cli_abort(
        "Expected a numeric X anchor on ASDF data line {line_idx}."
      )
    }
    anchors[line_idx] <- jcamp_scaled(hit[2L], xf, "XYDATA anchor")
    rest <- trimws(hit[3L])
    if (!nzchar(rest)) {
      cli::cli_abort("ASDF data line {line_idx} contains no ordinate tokens.")
    }
    tok_match <- gregexpr(tok_re, rest, perl = TRUE)
    tokens <- regmatches(rest, tok_match)[[1L]]
    leftover <- trimws(gsub(tok_re, "", rest, perl = TRUE))
    if (!length(tokens) || nzchar(leftover)) {
      cli::cli_abort(
        "Unrecognized ASDF token on data line {line_idx}: {.val {leftover}}."
      )
    }

    vals <- numeric()
    last_dif <- NA_real_
    line_used_dif <- FALSE

    for (tok in tokens) {
      ch <- substr(tok, 1L, 1L)
      rest_digits <- substring(tok, 2L)
      if (ch %in% names(sqz_pos)) {
        v <- as.numeric(paste0(sqz_pos[[ch]], rest_digits))
        vals <- c(vals, v)
        last_dif <- NA_real_
      } else if (ch %in% names(sqz_neg)) {
        v <- -as.numeric(paste0(-sqz_neg[[ch]], rest_digits))
        vals <- c(vals, v)
        last_dif <- NA_real_
      } else if (ch %in% names(dif_pos)) {
        if (!length(vals) || is.na(vals[length(vals)])) {
          cli::cli_abort(
            "ASDF DIF token {.val {tok}} has no preceding finite ordinate on line {line_idx}."
          )
        }
        d <- as.numeric(paste0(dif_pos[[ch]], rest_digits))
        vals <- c(vals, vals[length(vals)] + d)
        last_dif <- d
        line_used_dif <- TRUE
      } else if (ch %in% names(dif_neg)) {
        if (!length(vals) || is.na(vals[length(vals)])) {
          cli::cli_abort(
            "ASDF DIF token {.val {tok}} has no preceding finite ordinate on line {line_idx}."
          )
        }
        d <- -as.numeric(paste0(-dif_neg[[ch]], rest_digits))
        vals <- c(vals, vals[length(vals)] + d)
        last_dif <- d
        line_used_dif <- TRUE
      } else if (ch %in% names(dup_map)) {
        if (!length(vals)) {
          cli::cli_abort(
            "ASDF DUP token {.val {tok}} has no preceding ordinate on line {line_idx}."
          )
        }
        cnt <- as.numeric(paste0(dup_map[[ch]], rest_digits))
        if (!is.finite(cnt) || cnt < 1 || cnt > n + 1L) {
          cli::cli_abort(
            "ASDF DUP repeat count {.val {tok}} exceeds NPOINTS on line {line_idx}."
          )
        }
        repeats <- as.integer(cnt) - 1L
        if (repeats > 0L) {
          if (out_pos + length(vals) + repeats > n + 1L) {
            cli::cli_abort(
              "ASDF decoded point count exceeds NPOINTS on line {line_idx}."
            )
          }
          if (!is.na(last_dif)) {
            step_vals <- vals[length(vals)] + last_dif * seq_len(repeats)
            vals <- c(vals, step_vals)
          } else {
            vals <- c(vals, rep(vals[length(vals)], repeats))
          }
        }
      } else if (tok == "?") {
        vals <- c(vals, NA_real_)
        last_dif <- NA_real_
      } else {
        v <- .record_parse_double(tok, "signal")
        vals <- c(vals, v)
        last_dif <- NA_real_
      }
    }

    if (prev_used_dif) {
      if (is.na(vals[1L]) || is.na(prev_last) || vals[1L] != prev_last) {
        cli::cli_abort(
          "ASDF DIF checkpoint mismatch on line {line_idx}: expected {prev_last}, got {vals[1L]}."
        )
      }
      starts[line_idx] <- out_pos
      vals <- vals[-1L]
    } else {
      starts[line_idx] <- out_pos + 1L
    }

    n_new <- length(vals)
    if (n_new > 0L) {
      if (out_pos + n_new > n) {
        cli::cli_abort("ASDF decoded point count exceeds NPOINTS.")
      }
      y_raw[(out_pos + 1L):(out_pos + n_new)] <- vals
      out_pos <- out_pos + n_new
      prev_last <- y_raw[out_pos]
    }
    prev_used_dif <- line_used_dif
  }

  if (out_pos != n) {
    cli::cli_abort(
      "ASDF decoded {out_pos} point{?s}, expected {n} (NPOINTS)."
    )
  }
  jcamp_check_anchors(anchors, x, starts)

  y <- rep(NA_real_, n)
  observed <- !is.na(y_raw)
  scaled <- y_raw[observed] * yf
  if (!all(is.finite(scaled))) {
    cli::cli_abort("Scaled {.field signal} exceeds the finite range.")
  }
  if (any(scaled == 0 & y_raw[observed] != 0)) {
    cli::cli_abort("Scaling causes underflow in {.field signal}.")
  }
  y[observed] <- scaled
  y
}

jcamp_scaled <- function(tokens, factor, field) {
  values <- .record_parse_double(tokens, field)
  scaled <- values * factor
  if (!all(is.finite(scaled))) {
    cli::cli_abort("Scaled {.field {field}} exceeds the finite range.")
  }
  if (any(scaled == 0 & values != 0)) {
    cli::cli_abort("Scaling causes underflow in {.field {field}}.")
  }
  scaled
}
