gcms_example <- function() {
  system.file("extdata", "gcms-ei.cdf", package = "measure", mustWork = TRUE)
}

test_that("measure_read_andi_ms reads GC-MS EI CDF, links to traces/targets/RI, and round-trips through native bundles", {
  path <- gcms_example()
  run <- measure_read_andi_ms(
    path,
    sample_id = "alkane-mix",
    injection_id = "inj-1",
    channel_id = "gcms",
    stream_id = "ei-1",
    source_id = "cdf-1",
    technique = "gc-ms"
  )

  expect_true(is_measure_acquisition(run))
  expect_identical(nrow(run$scans), 8L)
  expect_identical(run$scans$scan_id, paste0("scan=", 1:8))
  expect_identical(run$scans$source_scan_id, paste0("scan=", 1:8))
  expect_identical(run$scans$polarity, rep("positive", 8L))
  expect_identical(run$scans$ms_level, rep(1L, 8L))
  expect_identical(run$scans$spectrum_type, rep("centroid", 8L))
  expect_identical(
    run$scans$retention_time,
    c(110, 120, 150, 175, 180, 185, 240, 260)
  )
  expect_identical(run$streams$time_unit, "s")
  expect_identical(run$streams$mz_unit, "m/z")
  expect_identical(run$streams$value_unit, "Arbitrary Intensity Units")

  # Acquired-empty scan 1 preserved cleanly
  expect_identical(nrow(run$scans$.measures[[1L]]), 0L)
  expect_identical(run$scans$.source_rows[[1L]], integer())

  # Provenance and MS metadata sidecar
  sha <- digest::digest(file = path, algo = "sha256")
  expect_identical(run$record$sources$source_sha256, sha)
  parser <- measure_parser(run)
  expect_identical(parser$parser_name, "measure_read_andi_ms")
  expect_identical(parser$source_format, "ANDI-MS NetCDF-3 (v1)")
  expect_identical(parser$source_digests$source_sha256, sha)

  meta <- measure_get_ms_metadata(run)
  expect_true(is_measure_ms_metadata(meta))
  expect_identical(meta$stream_context$technique, "gc-ms")
  expect_identical(meta$stream_context$ionization_mode, "ei")
  expect_identical(
    meta$stream_context$instrument_model,
    "Synthetic EI Quadrupole"
  )

  # TIC and XIC extraction + GC Van den Dool-Kratz retention index
  tic <- measure_ms_trace(run, "ei-1", "positive", 1L)
  expect_identical(tic$status[[1L]], "empty_scan")
  expect_equal(
    tic$value,
    c(0, 2030, 25, 500, 2500, 535, 2230, 20),
    tolerance = 1e-6
  )

  xic91 <- measure_ms_trace(run, "ei-1", "positive", 1L, c(90.5, 91.5))
  expect_equal(xic91$value, c(0, 0, 0, 300, 1500, 320, 0, 0), tolerance = 1e-6)

  targets <- data.frame(
    candidate_id = "alkylbenzene",
    ion_id = "m91",
    mz = 91
  )
  tgt <- measure_ms_targets(
    run,
    "ei-1",
    "positive",
    targets,
    time_range = c(170, 190),
    tolerance = 0.5,
    tolerance_unit = "mz"
  )
  expect_identical(tgt$summary$status, "detected")
  expect_identical(tgt$summary$apex_time, 180)

  alkanes <- data.frame(carbon = c(10, 12), location = c(120, 240))
  ri <- measure_retention_index(
    tgt$summary$apex_time,
    standards = alkanes,
    method = "linear"
  )
  expect_equal(ri$retention_index, 1100)

  # Native acquisition bundle round-trip + conformance
  bundle <- file.path(withr::local_tempdir(), "gcms-bundle")
  write_measure_acquisition(run, bundle)
  restored <- read_measure_acquisition(bundle)
  expect_identical(restored, run)
  chk <- check_measure_bundle(bundle)
  expect_true(chk$valid)
  expect_true(chk$has_parser_declaration)
  expect_true(chk$has_ms_metadata)
})

test_that("measure_read_andi_ms rejects NetCDF-4/HDF5, truncated files, and malformed inputs", {
  # HDF5 / NetCDF-4 magic rejected with guidance
  hdf5 <- withr::local_tempfile(fileext = ".cdf")
  writeBin(as.raw(c(0x89, 0x48, 0x44, 0x46, 0x0d, 0x0a, 0x1a, 0x0a)), hdf5)
  expect_error(
    measure_read_andi_ms(hdf5, "s", "i", "c", "st", "src"),
    "NetCDF-4/HDF5"
  )

  # Non-CDF file rejected
  bad <- withr::local_tempfile(fileext = ".cdf")
  writeBin(charToRaw("NOT_A_NETCDF_FILE"), bad)
  expect_error(
    measure_read_andi_ms(bad, "s", "i", "c", "st", "src"),
    "NetCDF-3 magic"
  )

  # Truncated CDF rejected cleanly
  raw_ok <- readBin(
    gcms_example(),
    what = "raw",
    n = file.info(gcms_example())$size
  )
  trunc <- withr::local_tempfile(fileext = ".cdf")
  writeBin(raw_ok[1:120], trunc)
  expect_error(
    measure_read_andi_ms(trunc, "s", "i", "c", "st", "src"),
    "Truncated"
  )

  # URL rejected
  expect_error(
    measure_read_andi_ms(
      "https://example.org/run.cdf",
      "s",
      "i",
      "c",
      "st",
      "src"
    ),
    "local"
  )
})

test_that("measure_read_andi_ms rejects fractional, nonfinite, and out-of-range scan offsets and counts", {
  expect_error(
    .andi_validate_whole_int(c(0, 1.5), "scan_index"),
    "whole numbers"
  )
  expect_error(
    .andi_validate_whole_int(c(1, 0.5), "point_count"),
    "whole numbers"
  )
  expect_error(
    .andi_validate_whole_int(c(0, NaN), "scan_index"),
    "whole numbers"
  )
  expect_error(
    .andi_validate_whole_int(c(0, Inf), "scan_index"),
    "whole numbers"
  )
  expect_error(
    .andi_validate_whole_int(c(0, 3e9), "scan_index"),
    "whole numbers"
  )
  expect_error(.andi_validate_whole_int(c(-1), "scan_index"), "nonnegative")
  expect_identical(.andi_validate_whole_int(c(0, 3), "scan_index"), c(0L, 3L))
  expect_identical(
    .andi_validate_whole_int(
      c(-1, 2),
      "actual_scan_number",
      allow_negative = TRUE
    ),
    c(-1L, 2L)
  )

  # End-to-end NetCDF-3 file with NC_DOUBLE fractional scan_index and point_count
  make_nc3_file <- function(scan_index_vals, point_count_vals) {
    u32 <- function(v) {
      hi <- as.integer(floor(v / 65536))
      lo <- as.integer(v %% 65536)
      c(
        writeBin(hi, raw(), size = 2L, endian = "big"),
        writeBin(lo, raw(), size = 2L, endian = "big")
      )
    }
    nc_str <- function(s) {
      b <- charToRaw(s)
      pad <- (4L - (length(b) %% 4L)) %% 4L
      c(u32(length(b)), b, raw(pad))
    }
    absent <- c(u32(0), u32(0))

    n_scans <- length(scan_index_vals)
    mz <- c(100, 200)
    iv <- c(10, 20)
    rt <- seq_len(n_scans) * 10
    n_pts <- length(mz)

    rt_bytes <- writeBin(as.double(rt), raw(), size = 8L, endian = "big")
    si_bytes <- writeBin(
      as.double(scan_index_vals),
      raw(),
      size = 8L,
      endian = "big"
    )
    pc_bytes <- writeBin(
      as.double(point_count_vals),
      raw(),
      size = 8L,
      endian = "big"
    )
    mz_bytes <- writeBin(as.double(mz), raw(), size = 8L, endian = "big")
    iv_bytes <- writeBin(as.double(iv), raw(), size = 8L, endian = "big")

    build <- function(data_start) {
      offsets <- data_start +
        c(
          0,
          length(rt_bytes),
          length(rt_bytes) + length(si_bytes),
          length(rt_bytes) + length(si_bytes) + length(pc_bytes),
          length(rt_bytes) +
            length(si_bytes) +
            length(pc_bytes) +
            length(mz_bytes)
        )
      var_def <- function(name, dim_id, nc_type, vsize, begin) {
        c(
          nc_str(name),
          u32(1),
          u32(dim_id),
          absent,
          u32(nc_type),
          u32(vsize),
          u32(begin)
        )
      }
      c(
        as.raw(c(0x43, 0x44, 0x46, 0x01)),
        u32(0),
        u32(10),
        u32(2),
        nc_str("scan_number"),
        u32(n_scans),
        nc_str("point_number"),
        u32(n_pts),
        absent,
        u32(11),
        u32(5),
        var_def("scan_acquisition_time", 0, 6, length(rt_bytes), offsets[1]),
        var_def("scan_index", 0, 6, length(si_bytes), offsets[2]),
        var_def("point_count", 0, 6, length(pc_bytes), offsets[3]),
        var_def("mass_values", 1, 6, length(mz_bytes), offsets[4]),
        var_def("intensity_values", 1, 6, length(iv_bytes), offsets[5])
      )
    }
    hdr_len <- length(build(0))
    bytes <- c(build(hdr_len), rt_bytes, si_bytes, pc_bytes, mz_bytes, iv_bytes)
    tf <- withr::local_tempfile(fileext = ".cdf", .local_envir = parent.frame())
    writeBin(bytes, tf)
    tf
  }

  frac_si <- make_nc3_file(c(0, 1.5), c(1, 0))
  expect_error(
    measure_read_andi_ms(frac_si, "s", "i", "c", "st", "src"),
    "scan_index"
  )

  frac_pc <- make_nc3_file(c(0, 1), c(1, 0.5))
  expect_error(
    measure_read_andi_ms(frac_pc, "s", "i", "c", "st", "src"),
    "point_count"
  )

  shared <- make_nc3_file(c(0, 0), c(1, 1))
  expect_error(
    measure_read_andi_ms(shared, "s", "i", "c", "st", "src"),
    "share the same stored points"
  )

  oob_si <- make_nc3_file(c(0, 3e9), c(1, 0))
  expect_error(
    measure_read_andi_ms(oob_si, "s", "i", "c", "st", "src"),
    "scan_index"
  )
})

test_that("measure_read_andi_ms detects NetCDF _FillValue and missing_value before scaling", {
  u32 <- function(v) {
    hi <- as.integer(floor(v / 65536))
    lo <- as.integer(v %% 65536)
    c(
      writeBin(hi, raw(), size = 2L, endian = "big"),
      writeBin(lo, raw(), size = 2L, endian = "big")
    )
  }
  nc_str <- function(s) {
    b <- charToRaw(s)
    pad <- (4L - (length(b) %% 4L)) %% 4L
    c(u32(length(b)), b, raw(pad))
  }
  encode_vals <- function(vals, nc_type) {
    if (nc_type == 2L) {
      b <- charToRaw(vals)
      pad <- (4L - (length(b) %% 4L)) %% 4L
      return(list(nelems = length(b), raw = c(b, raw(pad))))
    }
    raw_v <- if (nc_type == 3L) {
      writeBin(as.integer(vals), raw(), size = 2L, endian = "big")
    } else if (nc_type == 4L) {
      if (is.raw(vals)) {
        vals
      } else {
        writeBin(as.integer(vals), raw(), size = 4L, endian = "big")
      }
    } else if (nc_type == 5L) {
      writeBin(as.double(vals), raw(), size = 4L, endian = "big")
    } else {
      writeBin(as.double(vals), raw(), size = 8L, endian = "big")
    }
    nelems <- if (is.raw(vals)) length(vals) %/% 4L else length(vals)
    pad <- (4L - (length(raw_v) %% 4L)) %% 4L
    list(nelems = nelems, raw = c(raw_v, raw(pad)))
  }
  encode_attrs <- function(attr_list) {
    if (length(attr_list) == 0L) {
      return(c(u32(0), u32(0)))
    }
    chunks <- lapply(names(attr_list), function(nm) {
      spec <- attr_list[[nm]]
      enc <- encode_vals(spec$val, spec$type)
      c(nc_str(nm), u32(spec$type), u32(enc$nelems), enc$raw)
    })
    c(u32(12), u32(length(attr_list)), unlist(chunks, use.names = FALSE))
  }

  build_nc3 <- function(
    rt = c(10),
    si = c(0L),
    pc = c(3L),
    mz = c(100, 200, 300),
    iv = c(100, 99999, 199998),
    iv_type = 6L,
    mz_type = 6L,
    rt_attrs = list(),
    si_attrs = list(),
    pc_attrs = list(),
    mz_attrs = list(),
    iv_attrs = list()
  ) {
    gatts <- encode_attrs(list(
      experiment_type = list(type = 2L, val = "Centroided Mass Spectrum"),
      test_ionization_polarity = list(type = 2L, val = "Positive Polarity"),
      test_scan_function = list(type = 2L, val = "Mass Scan")
    ))

    rt_b <- encode_vals(rt, 6L)$raw
    si_b <- encode_vals(si, 4L)$raw
    pc_b <- encode_vals(pc, 4L)$raw
    mz_b <- encode_vals(mz, mz_type)$raw
    iv_b <- encode_vals(iv, iv_type)$raw

    n_scans <- length(rt)
    n_pts <- length(mz)

    build <- function(data_start) {
      lens <- c(
        length(rt_b),
        length(si_b),
        length(pc_b),
        length(mz_b),
        length(iv_b)
      )
      offsets <- data_start + c(0, cumsum(lens)[-length(lens)])
      var_def <- function(name, dim_id, vattrs, nc_type, vsize, begin) {
        c(
          nc_str(name),
          u32(1),
          u32(dim_id),
          encode_attrs(vattrs),
          u32(nc_type),
          u32(vsize),
          u32(begin)
        )
      }
      c(
        as.raw(c(0x43, 0x44, 0x46, 0x01)),
        u32(0),
        u32(10),
        u32(2),
        nc_str("scan_number"),
        u32(n_scans),
        nc_str("point_number"),
        u32(n_pts),
        gatts,
        u32(11),
        u32(5),
        var_def("scan_acquisition_time", 0, rt_attrs, 6L, lens[1], offsets[1]),
        var_def("scan_index", 0, si_attrs, 4L, lens[2], offsets[2]),
        var_def("point_count", 0, pc_attrs, 4L, lens[3], offsets[3]),
        var_def("mass_values", 1, mz_attrs, mz_type, lens[4], offsets[4]),
        var_def("intensity_values", 1, iv_attrs, iv_type, lens[5], offsets[5])
      )
    }
    hdr_len <- length(build(0))
    bytes <- c(build(hdr_len), rt_b, si_b, pc_b, mz_b, iv_b)
    tf <- withr::local_tempfile(fileext = ".cdf", .local_envir = parent.frame())
    writeBin(bytes, tf)
    tf
  }

  # 1. Positive finite _FillValue with scale_factor: detect BEFORE scaling
  # Raw 99999 -> NA_real_ (not 49999.5); raw 199998 -> 99999 (not falsely masked)
  f_fill_scale <- build_nc3(
    iv = c(100, 99999, 199998),
    iv_attrs = list(
      `_FillValue` = list(type = 6L, val = 99999),
      scale_factor = list(type = 6L, val = 0.5)
    )
  )
  run <- measure_read_andi_ms(f_fill_scale, "s", "i", "c", "st", "src")
  vals <- run$scans$.measures[[1L]]$value
  expect_identical(vals, c(50, NA_real_, 99999))
  expect_false(is.nan(vals[[2L]]))

  tic <- measure_ms_trace(run, "st", "positive", 1L)
  expect_identical(tic$status, "missing_intensity")
  expect_true(is.na(tic$value))

  xic_missing <- measure_ms_trace(run, "st", "positive", 1L, c(199.5, 200.5))
  expect_identical(xic_missing$status, "missing_intensity")
  expect_true(is.na(xic_missing$value))

  xic_valid1 <- measure_ms_trace(run, "st", "positive", 1L, c(99.5, 100.5))
  expect_identical(xic_valid1$status, "calculated")
  expect_equal(xic_valid1$value, 50)

  xic_valid3 <- measure_ms_trace(run, "st", "positive", 1L, c(299.5, 300.5))
  expect_identical(xic_valid3$status, "calculated")
  expect_equal(xic_valid3$value, 99999)

  # Native bundle round-trip preserves ordinary NA intensity identically
  bundle <- file.path(withr::local_tempdir(), "fill-bundle")
  write_measure_acquisition(run, bundle)
  expect_identical(read_measure_acquisition(bundle), run)

  # 2. Negative _FillValue with large add_offset: must NOT scale to +1
  f_neg_offset <- build_nc3(
    iv = c(100, -9999, 200),
    iv_attrs = list(
      `_FillValue` = list(type = 6L, val = -9999),
      add_offset = list(type = 6L, val = 10000)
    )
  )
  run_off <- measure_read_andi_ms(f_neg_offset, "s", "i", "c", "st", "src")
  expect_identical(
    run_off$scans$.measures[[1L]]$value,
    c(10100, NA_real_, 10200)
  )
  expect_identical(
    measure_ms_trace(run_off, "st", "positive", 1L)$status,
    "missing_intensity"
  )

  # 3. Multi-value missing_value attribute
  f_mv <- build_nc3(
    iv = c(10, 88888, 99999),
    iv_attrs = list(
      missing_value = list(type = 6L, val = c(88888, 99999))
    )
  )
  run_mv <- measure_read_andi_ms(f_mv, "s", "i", "c", "st", "src")
  expect_identical(
    run_mv$scans$.measures[[1L]]$value,
    c(10, NA_real_, NA_real_)
  )

  # 4. Default NetCDF-3 NC_FILL_FLOAT when _FillValue is undeclared
  f_default_f32 <- build_nc3(
    iv = c(10, 9.9692099683868690e+36, 30),
    iv_type = 5L
  )
  run_f32 <- measure_read_andi_ms(f_default_f32, "s", "i", "c", "st", "src")
  expect_identical(run_f32$scans$.measures[[1L]]$value, c(10, NA_real_, 30))

  # The double default needs the exact value, which R cannot parse from decimal
  # digits on every platform.
  f_default_f64 <- build_nc3(iv = c(10, 15 * 2^119, 30), iv_type = 6L)
  run_f64 <- measure_read_andi_ms(f_default_f64, "s", "i", "c", "st", "src")
  expect_identical(run_f64$scans$.measures[[1L]]$value, c(10, NA_real_, 30))

  # 5. Undeclared NaN intensity is still rejected
  f_nan <- build_nc3(iv = c(10, NaN, 30))
  expect_error(
    measure_read_andi_ms(f_nan, "s", "i", "c", "st", "src"),
    "intensities"
  )

  # 6. _FillValue on coordinates or scan metadata is rejected explicitly
  f_mz_fill <- build_nc3(
    mz = c(100, 99999, 300),
    iv = c(10, 20, 30),
    mz_attrs = list(`_FillValue` = list(type = 6L, val = 99999))
  )
  expect_error(
    measure_read_andi_ms(f_mz_fill, "s", "i", "c", "st", "src"),
    "m/z"
  )

  f_rt_fill <- build_nc3(
    rt = c(99999),
    iv = c(10, 20, 30),
    rt_attrs = list(`_FillValue` = list(type = 6L, val = 99999))
  )
  expect_error(
    measure_read_andi_ms(f_rt_fill, "s", "i", "c", "st", "src"),
    "scan_acquisition_time"
  )

  f_pc_fill <- build_nc3(
    pc = c(99999L),
    iv = c(10, 20, 30),
    pc_attrs = list(`_FillValue` = list(type = 4L, val = 99999L))
  )
  expect_error(
    measure_read_andi_ms(f_pc_fill, "s", "i", "c", "st", "src"),
    "point_count"
  )

  # 7. Unused trailing fill points outside scan slices do not fail
  f_unused_fill <- build_nc3(
    pc = c(2L),
    mz = c(100, 200, 99999),
    iv = c(10, 20, 99999),
    mz_attrs = list(`_FillValue` = list(type = 6L, val = 99999)),
    iv_attrs = list(`_FillValue` = list(type = 6L, val = 99999))
  )
  run_unused <- measure_read_andi_ms(f_unused_fill, "s", "i", "c", "st", "src")
  expect_identical(run_unused$scans$.measures[[1L]]$value, c(10, 20))

  # 8. NC_INT INT_MIN (0x80000000): sentinel vs non-sentinel
  int32_min_raw <- as.raw(c(0x80, 0x00, 0x00, 0x00))
  iv_i4_raw <- c(
    writeBin(10L, raw(), size = 4L, endian = "big"),
    int32_min_raw,
    writeBin(30L, raw(), size = 4L, endian = "big")
  )
  f_i4_sent <- build_nc3(
    iv = iv_i4_raw,
    iv_type = 4L,
    iv_attrs = list(`_FillValue` = list(type = 4L, val = int32_min_raw))
  )
  run_i4_sent <- measure_read_andi_ms(f_i4_sent, "s", "i", "c", "st", "src")
  expect_identical(
    run_i4_sent$scans$.measures[[1L]]$value,
    c(10L, NA_integer_, 30L)
  )

  f_i4_neg <- build_nc3(
    iv = iv_i4_raw,
    iv_type = 4L
  )
  expect_error(
    measure_read_andi_ms(f_i4_neg, "s", "i", "c", "st", "src"),
    "intensities"
  )

  # 9. Invalid scale_factor and add_offset attributes are rejected explicitly
  f_inf_scale <- build_nc3(
    iv = c(10, 20, 30),
    iv_attrs = list(scale_factor = list(type = 6L, val = Inf))
  )
  expect_error(
    measure_read_andi_ms(f_inf_scale, "s", "i", "c", "st", "src"),
    "scale_factor"
  )

  f_nan_offset <- build_nc3(
    iv = c(10, 20, 30),
    iv_attrs = list(add_offset = list(type = 6L, val = NaN))
  )
  expect_error(
    measure_read_andi_ms(f_nan_offset, "s", "i", "c", "st", "src"),
    "add_offset"
  )

  f_str_scale <- build_nc3(
    iv = c(10, 20, 30),
    iv_attrs = list(scale_factor = list(type = 2L, val = "bad"))
  )
  expect_error(
    measure_read_andi_ms(f_str_scale, "s", "i", "c", "st", "src"),
    "scale_factor"
  )

  f_vec_offset <- build_nc3(
    iv = c(10, 20, 30),
    iv_attrs = list(add_offset = list(type = 6L, val = c(1, 2)))
  )
  expect_error(
    measure_read_andi_ms(f_vec_offset, "s", "i", "c", "st", "src"),
    "add_offset"
  )
})
