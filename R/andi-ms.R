# ==============================================================================
# Pure-R ASTM E2077 / AIA ANDI-MS Classic NetCDF-3 Reader (GC-MS & LC-MS)
#
# Reads classic NetCDF-3 (CDF\x01) and 64-bit-offset NetCDF-3 (CDF\x02) ANDI-MS
# files using base R binary I/O with zero external dependencies. Rejects
# NetCDF-4/HDF5 and non-ANDI-MS files with explicit errors.
# ==============================================================================

#' Import an MS run from an ANDI-MS NetCDF-3 (`.cdf`) file
#'
#' Read an ASTM E2077 / AIA ANDI-MS classic NetCDF-3 (`CDF\x01` or `CDF\x02`)
#' GC-MS or LC-MS run from a trusted local file without external C or
#' Bioconductor dependencies. Supply experimental identifiers explicitly.
#'
#' @param path Path to a local ANDI-MS `.cdf` / `.CDF` NetCDF-3 file.
#' @param sample_id,injection_id,channel_id,stream_id,source_id Single nonblank
#'   character identifiers for the sample, injection, detector, stream, and
#'   source file.
#' @param technique Optional declared analytical technique for stream context
#'   metadata (for example, `"gc-ms"` or `"lc-ms"`). Leave `NULL` to keep
#'   technique undeclared rather than inferring it from ionization mode.
#' @param max_bytes Maximum input file size in bytes. Defaults to 64 MiB.
#'   The reader also enforces a ten-million-point ceiling.
#'
#' @details
#' Supports classic NetCDF-3 (`CDF\x01`) and 64-bit-offset NetCDF-3
#' (`CDF\x02`) files conforming to the ASTM E2077 / AIA ANDI-MS schema
#' (`scan_acquisition_time`, `scan_index`, `point_count`, `mass_values`, and
#' `intensity_values`, with optional `actual_scan_number`). Both fixed and
#' unlimited (interleaved record) `point_number` layouts are supported, along
#' with `scale_factor` and `add_offset` attributes when declared. NetCDF
#' `_FillValue` (or the NetCDF-3 type default when undeclared) and
#' `missing_value` sentinels are detected on raw stored values before scaling
#' is applied; missing intensities are preserved as ordinary `NA` (propagating
#' as `"missing_intensity"` in [measure_ms_trace()]), while missing m/z
#' coordinates or scan metadata are rejected.
#'
#' Per ASTM E2077, `scan_acquisition_time` is stored in seconds (`"s"`).
#' Intensity units are preserved verbatim from `intensity_values@units` (or
#' `NA_character_` if undeclared) rather than relabeled as `"counts"`. Global
#' attributes (`experiment_type`, `test_ionization_polarity`,
#' `test_scan_function`, `test_ionization_mode`, and instrument metadata) are
#' mapped explicitly without guessing missing fields.
#'
#' NetCDF-4/HDF5 files, multi-dimensional vendor extensions, and `mzXML` are
#' outside this reader's scope; use an optional `Spectra`/`mzR` adapter.
#'
#' @return A [measure_acquisition()] with the SHA-256 of the input bytes, a
#'   [measure_parser()] declaration, and (when non-empty stream context is
#'   declared) attached [measure_ms_metadata()]. Source rows give one-based
#'   indices into the file's `mass_values` / `intensity_values` arrays.
#'   Saturation stays unknown.
#'
#' @seealso [measure_read_mzml()], [measure_ms_trace()],
#'   [measure_retention_index()], [measure_get_ms_metadata()]
#' @examples
#' path <- system.file("extdata", "gcms-ei.cdf", package = "measure")
#' run <- measure_read_andi_ms(
#'   path,
#'   sample_id = "alkane-mix",
#'   injection_id = "inj-1",
#'   channel_id = "gcms",
#'   stream_id = "ei-1",
#'   source_id = "file-1",
#'   technique = "gc-ms"
#' )
#' measure_get_ms_metadata(run)
#' measure_ms_trace(run, "ei-1", "positive", 1L, c(90.5, 91.5))
#' @references ASTM E2077-00, Standard Specification for Analytical Data
#'   Interchange Protocol for Mass Spectrometric Data.
#' @export
measure_read_andi_ms <- function(
  path,
  sample_id,
  injection_id,
  channel_id,
  stream_id,
  source_id,
  technique = NULL,
  max_bytes = 64 * 1024^2
) {
  call <- rlang::current_env()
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
  if (!is.null(technique)) {
    .ms_trace_validate_text_selector(technique, "technique")
  }

  bytes <- .record_read_raw(path, max_bytes, call = call)
  sha <- digest::digest(bytes, algo = "sha256", serialize = FALSE)
  nc <- .andi_nc3_parse(bytes, call = call)
  parsed <- .andi_ms_extract(nc, bytes, call = call)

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
    time_unit = "s",
    mz_unit = parsed$mz_unit,
    value_name = "intensity",
    value_unit = parsed$value_unit
  )
  parsed$scans$stream_id <- stream_id
  acquisition <- measure_acquisition(record, streams, parsed$scans)

  omitted <- c(
    "Source-reported total_intensity, mass_range_min/max, and flag_count",
    "Optional per-point time_values and vendor instrument/method text tables",
    if (!parsed$has_actual_scan_number) {
      "actual_scan_number absent; source_scan_id left unknown"
    }
  )
  assumptions <- c(
    paste0(
      "Classic NetCDF-3 format version ",
      nc$version,
      " decoded in base R (ASTM E2077 / AIA ANDI-MS)"
    ),
    "scan_acquisition_time interpreted as seconds per ASTM E2077",
    "Sample, injection, channel, stream, and source IDs supplied by caller",
    "One-based source_rows index mass_values and intensity_values arrays",
    "Saturation unknown"
  )
  declaration <- measure_parser_declaration(
    parser_name = "measure_read_andi_ms",
    parser_version = as.character(utils::packageVersion("measure")),
    source_format = paste0("ANDI-MS NetCDF-3 (v", nc$version, ")"),
    profile = "measure-acquisition",
    source_digests = stats::setNames(sha, source_id),
    omitted_fields = omitted,
    assumptions = assumptions
  )
  acquisition <- measure_set_parser(acquisition, declaration)

  tech_val <- technique %||% NA_character_
  if (
    !is.na(tech_val) ||
      !is.na(parsed$ionization_mode) ||
      !is.na(parsed$instrument_model)
  ) {
    ctx <- tibble::tibble(
      stream_id = stream_id,
      technique = tech_val,
      ionization_mode = parsed$ionization_mode,
      instrument_model = parsed$instrument_model
    )
    acquisition <- measure_set_ms_metadata(
      acquisition,
      measure_ms_metadata(stream_context = ctx)
    )
  }

  acquisition
}

# ------------------------------------------------------------------------------
# Pure-R classic NetCDF-3 (CDF\x01 and CDF\x02) binary parser
# ------------------------------------------------------------------------------

.andi_nc3_type_sizes <- c(
  `1` = 1L, # NC_BYTE
  `2` = 1L, # NC_CHAR
  `3` = 2L, # NC_SHORT
  `4` = 4L, # NC_INT
  `5` = 4L, # NC_FLOAT
  `6` = 8L # NC_DOUBLE
)

# The float and double value is written as a product because R misreads
# 9.9692099683868690e+36 on platforms without extended precision, such as
# Apple Silicon.
.andi_nc3_default_fill <- list(
  `3` = -32767L, # NC_FILL_SHORT
  `4` = -2147483647L, # NC_FILL_INT
  `5` = 15 * 2^119, # NC_FILL_FLOAT
  `6` = 15 * 2^119 # NC_FILL_DOUBLE
)

.andi_nc3_parse <- function(bytes, call = rlang::caller_env()) {
  n_bytes <- length(bytes)
  if (n_bytes < 8L) {
    cli::cli_abort(
      "File is too small to be a NetCDF-3 ANDI-MS file.",
      call = call
    )
  }
  if (
    n_bytes >= 4L &&
      identical(bytes[1:4], as.raw(c(0x89, 0x48, 0x44, 0x46)))
  ) {
    cli::cli_abort(
      "NetCDF-4/HDF5 files are unsupported by the core reader; use an optional Spectra/mzR adapter.",
      call = call
    )
  }
  magic <- bytes[1:4]
  if (identical(magic, as.raw(c(0x43, 0x44, 0x46, 0x01)))) {
    version <- 1L
  } else if (identical(magic, as.raw(c(0x43, 0x44, 0x46, 0x02)))) {
    version <- 2L
  } else {
    cli::cli_abort(
      "File does not begin with a NetCDF-3 magic header (CDF\\x01 or CDF\\x02).",
      call = call
    )
  }

  state <- new.env(parent = emptyenv())
  state$pos <- 5L
  check_avail <- function(k) {
    if (state$pos + k - 1 > n_bytes) {
      cli::cli_abort("Truncated NetCDF-3 header.", call = call)
    }
  }
  read_u32 <- function() {
    check_avail(4L)
    slice <- bytes[state$pos:(state$pos + 3L)]
    state$pos <- state$pos + 4L
    # Decode big-endian unsigned 32-bit as exact double to avoid signed overflow
    hi <- as.double(readBin(
      slice[1:2],
      what = "integer",
      n = 1L,
      size = 2L,
      signed = FALSE,
      endian = "big"
    ))
    lo <- as.double(readBin(
      slice[3:4],
      what = "integer",
      n = 1L,
      size = 2L,
      signed = FALSE,
      endian = "big"
    ))
    hi * 65536 + lo
  }
  read_u64 <- function() {
    hi <- read_u32()
    lo <- read_u32()
    val <- hi * 4294967296 + lo
    if (!is.finite(val) || val > 9007199254740991) {
      cli::cli_abort(
        "NetCDF-3 64-bit offset exceeds safe precision.",
        call = call
      )
    }
    val
  }
  read_str <- function() {
    len <- read_u32()
    if (len > n_bytes) {
      cli::cli_abort("Truncated NetCDF-3 string.", call = call)
    }
    len_int <- as.integer(len)
    if (len_int == 0L) {
      return("")
    }
    check_avail(len_int)
    raw_str <- bytes[state$pos:(state$pos + len_int - 1L)]
    pad <- (4L - (len_int %% 4L)) %% 4L
    state$pos <- state$pos + len_int + pad
    # Strip trailing NUL padding in fixed-width attribute strings
    non_nul <- raw_str != as.raw(0)
    if (!any(non_nul)) {
      return("")
    }
    raw_str <- raw_str[seq_len(max(which(non_nul)))]
    if (any(raw_str == as.raw(0))) {
      raw_str[raw_str == as.raw(0)] <- charToRaw(" ")
    }
    txt <- rawToChar(raw_str)
    if (validUTF8(txt)) {
      Encoding(txt) <- "UTF-8"
      txt
    } else {
      iconv(txt, from = "latin1", to = "UTF-8")
    }
  }
  read_typed <- function(nc_type, nelems) {
    type_key <- as.character(as.integer(nc_type))
    if (!type_key %in% names(.andi_nc3_type_sizes)) {
      cli::cli_abort(
        "Unknown NetCDF-3 data type code {.val {nc_type}}.",
        call = call
      )
    }
    elem_size <- .andi_nc3_type_sizes[[type_key]]
    n_el <- as.integer(nelems)
    total <- as.double(n_el) * elem_size
    if (total > n_bytes) {
      cli::cli_abort("Truncated NetCDF-3 attribute payload.", call = call)
    }
    total_int <- as.integer(total)
    pad <- (4L - (total_int %% 4L)) %% 4L
    if (total_int == 0L) {
      return(if (nc_type == 2) "" else numeric())
    }
    check_avail(total_int + pad)
    raw_val <- bytes[state$pos:(state$pos + total_int - 1L)]
    state$pos <- state$pos + total_int + pad
    if (nc_type == 2) {
      non_nul <- raw_val != as.raw(0)
      if (!any(non_nul)) {
        return("")
      }
      raw_val <- raw_val[seq_len(max(which(non_nul)))]
      if (any(raw_val == as.raw(0))) {
        raw_val[raw_val == as.raw(0)] <- charToRaw(" ")
      }
      txt <- rawToChar(raw_val)
      if (validUTF8(txt)) {
        Encoding(txt) <- "UTF-8"
        txt
      } else {
        iconv(txt, from = "latin1", to = "UTF-8")
      }
    } else if (nc_type == 1) {
      readBin(raw_val, what = "integer", n = n_el, size = 1L, signed = TRUE)
    } else if (nc_type == 3) {
      readBin(
        raw_val,
        what = "integer",
        n = n_el,
        size = 2L,
        signed = TRUE,
        endian = "big"
      )
    } else if (nc_type == 4) {
      readBin(
        raw_val,
        what = "integer",
        n = n_el,
        size = 4L,
        signed = TRUE,
        endian = "big"
      )
    } else if (nc_type == 5) {
      readBin(
        raw_val,
        what = "numeric",
        n = n_el,
        size = 4L,
        endian = "big"
      )
    } else {
      readBin(
        raw_val,
        what = "numeric",
        n = n_el,
        size = 8L,
        endian = "big"
      )
    }
  }
  read_attr_list <- function() {
    tag <- read_u32()
    if (tag == 0) {
      cnt <- read_u32()
      if (cnt != 0) {
        cli::cli_abort("Malformed empty NetCDF-3 attribute list.", call = call)
      }
      return(list())
    }
    if (tag != 12) {
      cli::cli_abort("Expected NetCDF-3 attribute list tag (12).", call = call)
    }
    n_attr <- as.integer(read_u32())
    attrs <- vector("list", n_attr)
    anames <- character(n_attr)
    for (i in seq_len(n_attr)) {
      anames[[i]] <- read_str()
      nc_type <- read_u32()
      nelems <- read_u32()
      attrs[[i]] <- read_typed(nc_type, nelems)
    }
    names(attrs) <- anames
    attrs
  }

  numrecs <- read_u32()

  # Dimension list
  dim_tag <- read_u32()
  dims <- list()
  if (dim_tag == 0) {
    if (read_u32() != 0) {
      cli::cli_abort("Malformed empty NetCDF-3 dimension list.", call = call)
    }
  } else if (dim_tag == 10) {
    n_dim <- as.integer(read_u32())
    dim_names <- character(n_dim)
    dim_lens <- numeric(n_dim)
    for (i in seq_len(n_dim)) {
      dim_names[[i]] <- read_str()
      dim_lens[[i]] <- read_u32()
    }
    dims <- list(name = dim_names, length = dim_lens)
  } else {
    cli::cli_abort("Expected NetCDF-3 dimension list tag (10).", call = call)
  }

  # Global attributes
  gatts <- read_attr_list()

  # Variable list
  var_tag <- read_u32()
  vars <- list()
  if (var_tag == 0) {
    if (read_u32() != 0) {
      cli::cli_abort("Malformed empty NetCDF-3 variable list.", call = call)
    }
  } else if (var_tag == 11) {
    n_var <- as.integer(read_u32())
    vnames <- character(n_var)
    vars <- vector("list", n_var)
    for (i in seq_len(n_var)) {
      vnames[[i]] <- read_str()
      ndims <- as.integer(read_u32())
      dim_ids <- integer(ndims)
      for (d in seq_len(ndims)) {
        dim_ids[[d]] <- as.integer(read_u32()) + 1L
      }
      if (
        length(dim_ids) > 0L && any(dim_ids < 1L | dim_ids > length(dims$name))
      ) {
        cli::cli_abort(
          "NetCDF-3 variable {.val {vnames[[i]]}} references an invalid dimension.",
          call = call
        )
      }
      vatts <- read_attr_list()
      nc_type <- as.integer(read_u32())
      vsize <- read_u32()
      begin <- if (version == 1L) read_u32() else read_u64()
      is_record <- length(dim_ids) > 0L && dims$length[[dim_ids[[1L]]]] == 0
      vars[[i]] <- list(
        name = vnames[[i]],
        dim_ids = dim_ids,
        dim_names = if (length(dim_ids) > 0L) {
          dims$name[dim_ids]
        } else {
          character()
        },
        dim_lengths = if (length(dim_ids) > 0L) {
          dims$length[dim_ids]
        } else {
          numeric()
        },
        attrs = vatts,
        nc_type = nc_type,
        vsize = vsize,
        begin = begin,
        is_record = is_record
      )
    }
    names(vars) <- vnames
  } else {
    cli::cli_abort("Expected NetCDF-3 variable list tag (11).", call = call)
  }

  # Compute record slab stride for unlimited-dimension record variables
  rec_vars <- Filter(function(v) isTRUE(v$is_record), vars)
  rec_size <- if (length(rec_vars) == 0L) {
    0
  } else if (length(rec_vars) == 1L) {
    v <- rec_vars[[1L]]
    elem_sz <- .andi_nc3_type_sizes[[as.character(v$nc_type)]]
    shape <- if (length(v$dim_lengths) > 1L) prod(v$dim_lengths[-1L]) else 1
    shape * elem_sz
  } else {
    sum(vapply(rec_vars, function(v) as.double(v$vsize), numeric(1)))
  }

  list(
    version = version,
    numrecs = numrecs,
    dims = dims,
    gatts = gatts,
    vars = vars,
    rec_size = rec_size
  )
}

.andi_nc3_read_1d_numeric <- function(
  nc,
  bytes,
  var_name,
  call = rlang::caller_env()
) {
  if (!var_name %in% names(nc$vars)) {
    cli::cli_abort(
      "ANDI-MS file is missing required variable {.field {var_name}}.",
      call = call
    )
  }
  v <- nc$vars[[var_name]]
  if (length(v$dim_ids) != 1L) {
    cli::cli_abort(
      "ANDI-MS variable {.field {var_name}} must be one-dimensional.",
      call = call
    )
  }
  if (!v$nc_type %in% c(3L, 4L, 5L, 6L)) {
    cli::cli_abort(
      "ANDI-MS variable {.field {var_name}} has unsupported NetCDF numeric type {.val {v$nc_type}}.",
      call = call
    )
  }
  elem_size <- .andi_nc3_type_sizes[[as.character(v$nc_type)]]
  n_el <- if (v$is_record) nc$numrecs else v$dim_lengths[[1L]]
  if (n_el > .Machine$integer.max) {
    cli::cli_abort(
      "ANDI-MS variable {.field {var_name}} exceeds integer index bounds.",
      call = call
    )
  }

  # Validate fill/missing and scaling attributes up front so invalid
  # declarations are rejected even on empty arrays and never silently ignored.
  sentinels <- list()
  if ("_FillValue" %in% names(v$attrs)) {
    fv <- v$attrs[["_FillValue"]]
    if (!is.numeric(fv) || length(fv) != 1L) {
      cli::cli_abort(
        "ANDI-MS variable {.field {var_name}} has an invalid {.field _FillValue} attribute.",
        call = call
      )
    }
    sentinels <- c(sentinels, list(fv))
  } else {
    default_fv <- .andi_nc3_default_fill[[as.character(v$nc_type)]]
    if (!is.null(default_fv)) {
      sentinels <- c(sentinels, list(default_fv))
    }
  }
  if ("missing_value" %in% names(v$attrs)) {
    mv <- v$attrs[["missing_value"]]
    if (!is.numeric(mv) || length(mv) < 1L) {
      cli::cli_abort(
        "ANDI-MS variable {.field {var_name}} has an invalid {.field missing_value} attribute.",
        call = call
      )
    }
    sentinels <- c(sentinels, list(mv))
  }

  has_scale <- FALSE
  scale_val <- 1
  if ("scale_factor" %in% names(v$attrs)) {
    scale <- v$attrs[["scale_factor"]]
    if (!is.numeric(scale) || length(scale) != 1L || !is.finite(scale)) {
      cli::cli_abort(
        "ANDI-MS variable {.field {var_name}} has an invalid {.field scale_factor} attribute.",
        call = call
      )
    }
    scale_val <- as.double(scale)
    has_scale <- scale_val != 1
  }
  has_offset <- FALSE
  offset_val <- 0
  if ("add_offset" %in% names(v$attrs)) {
    offset <- v$attrs[["add_offset"]]
    if (!is.numeric(offset) || length(offset) != 1L || !is.finite(offset)) {
      cli::cli_abort(
        "ANDI-MS variable {.field {var_name}} has an invalid {.field add_offset} attribute.",
        call = call
      )
    }
    offset_val <- as.double(offset)
    has_offset <- offset_val != 0
  }

  n_int <- as.integer(n_el)
  if (n_int == 0L) {
    return(
      if (!has_scale && !has_offset && v$nc_type %in% c(3L, 4L)) {
        integer()
      } else {
        double()
      }
    )
  }

  n_bytes <- length(bytes)
  if (!v$is_record || nc$rec_size == elem_size) {
    start <- as.integer(v$begin) + 1L
    end <- start + n_int * elem_size - 1L
    if (start < 1L || end > n_bytes) {
      cli::cli_abort(
        "Truncated NetCDF-3 data section for {.field {var_name}}.",
        call = call
      )
    }
    raw_vec <- bytes[start:end]
  } else {
    # Interleaved record variables: vectorize slice via a rec_size x n_int matrix
    rec_vars <- Filter(function(rv) isTRUE(rv$is_record), nc$vars)
    rec_start <- min(vapply(rec_vars, function(rv) rv$begin, numeric(1)))
    rel_off <- as.integer(v$begin - rec_start)
    rec_stride <- as.integer(nc$rec_size)
    slab_start <- as.integer(rec_start) + 1L
    slab_end <- slab_start + as.double(rec_stride) * n_int - 1
    if (
      rel_off < 0L ||
        rel_off + elem_size > rec_stride ||
        slab_start < 1L ||
        slab_end > n_bytes
    ) {
      cli::cli_abort(
        "Truncated NetCDF-3 record section for {.field {var_name}}.",
        call = call
      )
    }
    slab <- bytes[slab_start:as.integer(slab_end)]
    dim(slab) <- c(rec_stride, n_int)
    raw_vec <- as.vector(slab[
      (rel_off + 1L):(rel_off + elem_size),
      ,
      drop = FALSE
    ])
  }

  what <- if (v$nc_type %in% c(3L, 4L)) "integer" else "numeric"
  vals <- readBin(
    raw_vec,
    what = what,
    n = n_int,
    size = elem_size,
    signed = TRUE,
    endian = "big"
  )

  # Detect NetCDF _FillValue / missing_value sentinels on raw stored values
  # before applying scale_factor / add_offset per NetCDF attribute conventions.
  # readBin() maps signed 32-bit INT_MIN (-2^31) to NA_integer_; distinguish
  # declared INT_MIN sentinels from ordinary negative INT_MIN values.
  sentinel_has_int32_min <- any(vapply(
    sentinels,
    function(s) {
      (is.integer(s) && anyNA(s)) ||
        (is.double(s) && any(!is.na(s) & s == -2147483648))
    },
    logical(1)
  ))
  sentinel_has_nan <- any(vapply(
    sentinels,
    function(s) is.double(s) && any(is.nan(s)),
    logical(1)
  ))
  non_na_sentinels <- unlist(
    lapply(sentinels, function(s) {
      if (is.integer(s)) {
        as.double(s[!is.na(s)])
      } else {
        s[!is.na(s)]
      }
    }),
    use.names = FALSE
  )
  if (v$nc_type == 5L && length(non_na_sentinels) > 0L) {
    in_f32 <- is.finite(non_na_sentinels) &
      abs(non_na_sentinels) <= 3.4028234663852886e+38
    if (any(in_f32)) {
      f32_rounded <- readBin(
        writeBin(non_na_sentinels[in_f32], raw(), size = 4L, endian = "big"),
        what = "numeric",
        n = sum(in_f32),
        size = 4L,
        endian = "big"
      )
      non_na_sentinels <- unique(c(non_na_sentinels, f32_rounded))
    }
  }

  is_missing <- rep(FALSE, n_int)
  if (v$nc_type == 4L && anyNA(vals)) {
    if (sentinel_has_int32_min) {
      is_missing <- is_missing | is.na(vals)
    } else {
      vals <- as.double(vals)
      vals[is.na(vals)] <- -2147483648
    }
  }
  if (sentinel_has_nan && is.double(vals)) {
    is_missing <- is_missing | is.nan(vals)
  }
  if (length(non_na_sentinels) == 1L) {
    is_missing <- is_missing | (!is.na(vals) & vals == non_na_sentinels)
  } else if (length(non_na_sentinels) > 1L) {
    is_missing <- is_missing |
      (!is.na(vals) & as.double(vals) %in% non_na_sentinels)
  }
  if (any(is_missing)) {
    vals[is_missing] <- if (typeof(vals) == "integer") {
      NA_integer_
    } else {
      NA_real_
    }
  }

  if (has_scale || has_offset) {
    vals <- as.double(vals)
    if (has_scale) {
      vals <- vals * scale_val
    }
    if (has_offset) {
      vals <- vals + offset_val
    }
    if (any(is_missing)) {
      vals[is_missing] <- NA_real_
    }
  }
  vals
}

# ------------------------------------------------------------------------------
# ASTM E2077 / AIA ANDI-MS semantic extraction
# ------------------------------------------------------------------------------

.andi_validate_whole_int <- function(
  x,
  field,
  allow_negative = FALSE,
  call = rlang::caller_env()
) {
  if (
    anyNA(x) ||
      !all(is.finite(x)) ||
      any(x != floor(x)) ||
      any(abs(x) > .Machine$integer.max) ||
      (!allow_negative && any(x < 0))
  ) {
    qualifier <- if (allow_negative) {
      "representable whole numbers"
    } else {
      "nonnegative representable whole numbers"
    }
    cli::cli_abort(
      "ANDI-MS {.field {field}} must contain finite {qualifier}.",
      call = call
    )
  }
  as.integer(x)
}

.andi_ms_extract <- function(nc, bytes, call = rlang::caller_env()) {
  rt <- as.double(.andi_nc3_read_1d_numeric(
    nc,
    bytes,
    "scan_acquisition_time",
    call = call
  ))
  scan_index <- .andi_nc3_read_1d_numeric(nc, bytes, "scan_index", call = call)
  point_count <- .andi_nc3_read_1d_numeric(
    nc,
    bytes,
    "point_count",
    call = call
  )
  n_scans <- length(rt)
  if (n_scans == 0L) {
    cli::cli_abort("ANDI-MS file must contain at least one scan.", call = call)
  }
  if (length(scan_index) != n_scans || length(point_count) != n_scans) {
    cli::cli_abort(
      "ANDI-MS scan_acquisition_time, scan_index, and point_count lengths must match.",
      call = call
    )
  }
  if (!all(is.finite(rt)) || any(rt < 0)) {
    cli::cli_abort(
      "ANDI-MS scan_acquisition_time must be finite and nonnegative.",
      call = call
    )
  }
  scan_index <- .andi_validate_whole_int(
    scan_index,
    "scan_index",
    allow_negative = FALSE,
    call = call
  )
  point_count <- .andi_validate_whole_int(
    point_count,
    "point_count",
    allow_negative = FALSE,
    call = call
  )

  total_points <- sum(as.double(point_count))
  if (total_points > 1e7) {
    cli::cli_abort(
      "The ANDI-MS run exceeds the limit of ten million points.",
      call = call
    )
  }

  mass_values <- .andi_nc3_read_1d_numeric(
    nc,
    bytes,
    "mass_values",
    call = call
  )
  intensity_values <- .andi_nc3_read_1d_numeric(
    nc,
    bytes,
    "intensity_values",
    call = call
  )
  if (length(mass_values) != length(intensity_values)) {
    cli::cli_abort(
      "ANDI-MS mass_values and intensity_values must have equal length.",
      call = call
    )
  }
  n_pts_total <- length(mass_values)
  if (any(as.double(scan_index) + as.double(point_count) > n_pts_total)) {
    cli::cli_abort(
      "ANDI-MS scan_index + point_count exceeds available mass_values length.",
      call = call
    )
  }
  # Files that were cut down without updating point_count do this. Reading them
  # would give the same points to two scans.
  filled <- which(point_count > 0L)
  filled <- filled[order(scan_index[filled])]
  scan_end <- as.double(scan_index[filled]) + point_count[filled]
  if (any(scan_index[filled][-1L] < scan_end[-length(filled)])) {
    cli::cli_abort(
      c(
        "Some ANDI-MS scans share the same stored points.",
        i = "The file's {.field scan_index} and {.field point_count} disagree."
      ),
      call = call
    )
  }

  has_asn <- "actual_scan_number" %in% names(nc$vars)
  if (has_asn) {
    asn <- .andi_nc3_read_1d_numeric(
      nc,
      bytes,
      "actual_scan_number",
      call = call
    )
    if (length(asn) != n_scans) {
      cli::cli_abort(
        "ANDI-MS actual_scan_number must align with scan_acquisition_time.",
        call = call
      )
    }
    asn <- .andi_validate_whole_int(
      asn,
      "actual_scan_number",
      allow_negative = TRUE,
      call = call
    )
    source_scan_id <- paste0("scan=", asn)
    scan_id <- if (!anyDuplicated(source_scan_id)) {
      source_scan_id
    } else {
      paste0("scan=", seq_len(n_scans))
    }
  } else {
    source_scan_id <- rep(NA_character_, n_scans)
    scan_id <- paste0("scan=", seq_len(n_scans))
  }

  # Global attribute mapping (never guessed when absent or unrecognized)
  get_gatt <- function(name) {
    val <- nc$gatts[[name]]
    if (is.null(val) || !is.character(val) || length(val) != 1L) {
      return(NA_character_)
    }
    val <- trimws(val)
    if (!nzchar(val)) NA_character_ else val
  }

  exp_type <- tolower(get_gatt("experiment_type") %||% "")
  spectrum_type <- if (identical(exp_type, "centroided mass spectrum")) {
    "centroid"
  } else if (identical(exp_type, "continuum mass spectrum")) {
    "profile"
  } else {
    NA_character_
  }

  pol_raw <- tolower(get_gatt("test_ionization_polarity") %||% "")
  polarity <- if (identical(pol_raw, "positive polarity")) {
    "positive"
  } else if (identical(pol_raw, "negative polarity")) {
    "negative"
  } else {
    NA_character_
  }

  scan_fn <- tolower(get_gatt("test_scan_function") %||% "")
  ms_level <- if (identical(scan_fn, "mass scan")) 1L else NA_integer_

  ion_raw <- get_gatt("test_ionization_mode")
  ion_key <- tolower(ion_raw %||% "")
  ion_map <- c(
    "electron impact" = "ei",
    "electron ionization" = "ei",
    "chemical ionization" = "ci",
    "electrospray ionization" = "esi",
    "atmospheric pressure chemical ionization" = "apci",
    "fast atom bombardment" = "fab",
    "matrix-assisted laser desorption ionization" = "maldi"
  )
  ionization_mode <- if (ion_key %in% names(ion_map)) {
    unname(ion_map[[ion_key]])
  } else if (!is.na(ion_raw)) {
    ion_raw
  } else {
    NA_character_
  }

  instrument_model <- get_gatt("instrument_model")
  if (is.na(instrument_model)) {
    instrument_model <- get_gatt("instrument_name")
  }

  mz_attr <- nc$vars$mass_values$attrs$units
  mz_unit <- if (
    is.character(mz_attr) &&
      length(mz_attr) == 1L &&
      nzchar(trimws(mz_attr))
  ) {
    if (tolower(trimws(mz_attr)) == "m/z") "m/z" else trimws(mz_attr)
  } else {
    "m/z"
  }
  int_attr <- nc$vars$intensity_values$attrs$units
  value_unit <- if (
    is.character(int_attr) &&
      length(int_attr) == 1L &&
      nzchar(trimws(int_attr))
  ) {
    trimws(int_attr)
  } else {
    NA_character_
  }

  # Validate used points and slice into per-scan measure_tbl payloads
  measures <- vector("list", n_scans)
  source_rows <- vector("list", n_scans)
  empty_mz <- if (typeof(mass_values) == "integer") integer() else double()
  empty_iv <- if (typeof(intensity_values) == "integer") integer() else double()

  for (i in seq_len(n_scans)) {
    cnt <- point_count[[i]]
    if (cnt == 0L) {
      measures[[i]] <- new_measure_tbl(empty_mz, empty_iv)
      source_rows[[i]] <- integer()
    } else {
      idx <- seq.int(scan_index[[i]] + 1L, length.out = cnt)
      mz_i <- mass_values[idx]
      iv_i <- intensity_values[idx]
      if (!all(is.finite(mz_i)) || any(mz_i <= 0)) {
        cli::cli_abort(
          "ANDI-MS scan {.val {scan_id[[i]]}} contains missing, non-finite, or non-positive m/z values.",
          call = call
        )
      }
      invalid_iv <- is.nan(iv_i) |
        is.infinite(iv_i) |
        (!is.na(iv_i) & iv_i < 0)
      if (any(invalid_iv)) {
        cli::cli_abort(
          "ANDI-MS scan {.val {scan_id[[i]]}} contains non-finite or negative intensities.",
          call = call
        )
      }
      measures[[i]] <- new_measure_tbl(mz_i, iv_i)
      source_rows[[i]] <- as.integer(idx)
    }
  }

  list(
    mz_unit = mz_unit,
    value_unit = value_unit,
    ionization_mode = ionization_mode,
    instrument_model = instrument_model,
    has_actual_scan_number = has_asn,
    scans = tibble::tibble(
      scan_id = scan_id,
      source_scan_id = source_scan_id,
      scan_index = seq_len(n_scans),
      scan_status = rep("acquired", n_scans),
      polarity = rep(polarity, n_scans),
      ms_level = rep(ms_level, n_scans),
      spectrum_type = rep(spectrum_type, n_scans),
      retention_time = rt,
      .measures = measures,
      .source_rows = source_rows
    )
  )
}
