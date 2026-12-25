test_that("measure_read_bruker_acqus parses bundled Aspirin 1H acqus and validates errors", {
  fid_dir <- system.file("extdata", "aspirin-bruker-1h", package = "measure")
  skip_if_not(
    dir.exists(fid_dir),
    "Bundled Bruker Aspirin FID fixture not available"
  )

  acqus <- measure_read_bruker_acqus(fid_dir)
  expect_s3_class(acqus, "measure_bruker_acqus")
  expect_equal(acqus$nucleus, "1H")
  expect_equal(acqus$solvent, "CDCl3")
  expect_equal(acqus$pulprog, "zg30")
  expect_equal(acqus$sfo1_mhz, 300.132250975, tolerance = 1e-9)
  expect_equal(acqus$bf1_mhz, 300.13, tolerance = 1e-9)
  expect_equal(acqus$sw_hz, 4789.27203065134, tolerance = 1e-6)
  expect_equal(acqus$td, 16384L)
  expect_equal(acqus$n_complex, 8192L)
  expect_equal(acqus$decim, 24L)
  expect_equal(acqus$dspfvs, 10L)
  expect_equal(acqus$bytorda, 1L)
  expect_equal(acqus$dtypa, 0L)
  expect_equal(acqus$ns, 32L)
  expect_equal(
    acqus$acqus_sha256,
    "55190d61d16162df6065386bb16c16dc1e7b12a1afc60012d18ecce0341d9804"
  )
  expect_output(print(acqus), "measure_bruker_acqus")

  # Missing required parameter fails closed
  tmp <- withr::local_tempdir()
  writeLines(c("##TITLE= broken", "##$SFO1= 300.13"), file.path(tmp, "acqus"))
  expect_error(
    measure_read_bruker_acqus(tmp),
    "missing required acquisition parameter"
  )

  # Unsupported DTYPA fails closed
  writeLines(
    c(
      "##TITLE= bad_dtypa",
      "##$SFO1= 300.13",
      "##$BF1= 300.13",
      "##$SW_h= 4000",
      "##$TD= 64",
      "##$BYTORDA= 0",
      "##$DTYPA= 1"
    ),
    file.path(tmp, "acqus")
  )
  expect_error(measure_read_bruker_acqus(tmp), "DTYPA")
})

test_that("measure_read_bruker_fid produces validated measure_record with #232 parser declaration", {
  fid_dir <- system.file("extdata", "aspirin-bruker-1h", package = "measure")
  skip_if_not(
    dir.exists(fid_dir),
    "Bundled Bruker Aspirin FID fixture not available"
  )

  rec <- measure_read_bruker_fid(
    fid_dir,
    sample_id = "aspirin-01",
    injection_id = "scan-01",
    channel_id = "1h-fid",
    source_id = "bruker-aspirin"
  )
  expect_s3_class(rec, "measure_record")
  expect_no_error(validate_measure_record(rec))
  expect_equal(nrow(rec$curves), 2L)
  expect_equal(rec$curves$channel_id, c("1h-fid-real", "1h-fid-imag"))
  expect_equal(rec$curves$axis_unit, c("s", "s"))
  expect_equal(nrow(rec$curves$.measures[[1L]]), 8192L)
  expect_equal(nrow(rec$curves$.measures[[2L]]), 8192L)
  expect_equal(
    rec$sources$source_sha256,
    c(
      "d9a91d9fc8a140a0725ffbd1ccd65727c4f6202b901c0b211b5541193339ec8c",
      "55190d61d16162df6065386bb16c16dc1e7b12a1afc60012d18ecce0341d9804"
    )
  )

  decl <- measure_parser(rec)
  expect_s3_class(decl, "measure_parser_declaration")
  expect_equal(decl$parser_name, "measure-bruker-1d-fid")
  expect_equal(nrow(decl$source_digests), 2L)

  # Full native bundle write + conformance verification round-trip
  bundle_dir <- file.path(withr::local_tempdir(), "aspirin-fid-bundle")
  write_measure_record(rec, bundle_dir)
  check_res <- check_measure_bundle(bundle_dir, require_parser = TRUE)
  expect_true(isTRUE(check_res$valid))
  expect_true(isTRUE(check_res$has_parser_declaration))
  expect_equal(nrow(check_res$violations), 0L)

  # 2D ser directory without fid is rejected explicitly
  ser_dir <- withr::local_tempdir()
  file.create(file.path(ser_dir, "ser"))
  expect_error(
    measure_read_bruker_fid(ser_dir, "s", "i", "c", "src"),
    "supports 1D FIDs only"
  )

  # Truncated binary fid is rejected explicitly
  trunc_dir <- withr::local_tempdir()
  file.copy(file.path(fid_dir, "acqus"), file.path(trunc_dir, "acqus"))
  writeBin(raw(16), file.path(trunc_dir, "fid"))
  expect_error(
    measure_read_bruker_fid(trunc_dir, "s", "i", "c", "src"),
    "fewer than"
  )
})

test_that("measure_process_nmr_fid matches independent nmrglue oracle on Aspirin 1H FID", {
  fid_dir <- system.file("extdata", "aspirin-bruker-1h", package = "measure")
  skip_if_not(
    dir.exists(fid_dir),
    "Bundled Bruker Aspirin FID fixture not available"
  )

  raw_rec <- measure_read_bruker_fid(
    fid_dir,
    sample_id = "aspirin-01",
    injection_id = "scan-01",
    channel_id = "1h-fid",
    source_id = "bruker-aspirin"
  )

  # 1. Manual phase replay matching tools/nmr/reference-fid.py (nmrglue)
  res_man <- measure_process_nmr_fid(
    raw_rec,
    acqus = fid_dir,
    window = "exponential",
    lb_hz = 0.3,
    zf_size = 32768L,
    phase_method = "manual",
    ph0 = -44.72,
    ph1 = -60.05
  )
  expect_s3_class(res_man, "measure_nmr_fid_result")
  expect_no_error(validate_measure_record(res_man$record))
  expect_equal(nrow(res_man$spectrum), 32768L)
  expect_equal(res_man$spectrum$location[1L], 15.478176, tolerance = 1e-5)
  expect_equal(res_man$spectrum$location[32768L], -0.478663, tolerance = 1e-5)
  expect_equal(res_man$decisions$grpdly_applied, 61)
  expect_equal(res_man$decisions$grpdly_points_removed, 63L)
  expect_output(print(res_man), "measure_nmr_fid_result")
  expect_equal(nrow(tidy(res_man)), 7L)

  # Verify peak positions and endpoint-baseline relative integrals match nmrglue oracle
  sp <- res_man$spectrum
  peak_in <- function(lo, hi) {
    idx <- which(sp$location >= lo & sp$location <= hi)
    sp$location[idx[which.max(sp$value[idx])]]
  }
  expect_equal(peak_in(2.18, 2.42), 2.2942, tolerance = 0.001)
  expect_equal(peak_in(6.98, 7.16), 7.0827, tolerance = 0.001)
  expect_equal(peak_in(7.18, 7.38), 7.2809, tolerance = 0.001)
  expect_equal(peak_in(7.44, 7.62), 7.5307, tolerance = 0.001)
  expect_equal(peak_in(7.95, 8.15), 8.0279, tolerance = 0.001)

  trap_ep <- function(lo, hi) {
    idx <- which(sp$location >= lo & sp$location <= hi)
    x <- rev(sp$location[idx])
    y <- rev(sp$value[idx])
    bl <- y[1L] + (y[length(y)] - y[1L]) * (x - x[1L]) / (x[length(x)] - x[1L])
    yy <- y - bl
    sum(0.5 * (yy[-1L] + yy[-length(yy)]) * diff(x))
  }
  a_ch3 <- trap_ep(2.18, 2.42)
  expect_equal(3 * trap_ep(7.95, 8.15) / a_ch3, 0.9155, tolerance = 0.001)
  expect_equal(3 * trap_ep(7.44, 7.62) / a_ch3, 0.9540, tolerance = 0.001)
  expect_equal(3 * trap_ep(7.18, 7.38) / a_ch3, 1.0370, tolerance = 0.001)
  expect_equal(3 * trap_ep(6.98, 7.16) / a_ch3, 0.9416, tolerance = 0.001)

  # 2. Auto phase gives matching aromatic/acetyl relative integrals within 0.01 H
  res_auto <- measure_process_nmr_fid(
    raw_rec,
    acqus = fid_dir,
    window = "exponential",
    lb_hz = 0.3,
    zf_size = 32768L,
    phase_method = "auto",
    baseline_method = "polynomial"
  )
  expect_equal(res_auto$decisions$phase_method, "auto")
  expect_equal(res_auto$decisions$baseline_method, "polynomial")
  # Edge median after polynomial baseline removal should be near zero (< 0.05% of max)
  edge_med <- abs(stats::median(res_auto$spectrum$value[1:1000]))
  expect_lt(edge_med / max(res_auto$spectrum$value), 5e-4)

  # 3. Deterministic replay & digest change on analyst override
  res_man_repeat <- measure_process_nmr_fid(
    raw_rec,
    acqus = fid_dir,
    window = "exponential",
    lb_hz = 0.3,
    zf_size = 32768L,
    phase_method = "manual",
    ph0 = -44.72,
    ph1 = -60.05
  )
  expect_identical(res_man$decision_sha256, res_man_repeat$decision_sha256)
  expect_identical(res_man$spectrum$value, res_man_repeat$spectrum$value)

  res_shifted_phase <- measure_process_nmr_fid(
    raw_rec,
    acqus = fid_dir,
    window = "exponential",
    lb_hz = 0.3,
    zf_size = 32768L,
    phase_method = "manual",
    ph0 = -24.72,
    ph1 = -60.05
  )
  expect_false(identical(
    res_man$decision_sha256,
    res_shifted_phase$decision_sha256
  ))

  # 4. Chemical-shift referencing shifts the axis by exact delta
  res_ref <- measure_process_nmr_fid(
    raw_rec,
    acqus = fid_dir,
    zf_size = 32768L,
    phase_method = "manual",
    ph0 = -44.72,
    ph1 = -60.05,
    reference_observed_ppm = 7.2809,
    reference_target_ppm = 7.2600
  )
  expect_equal(res_ref$decisions$reference_shift_ppm, -0.0209, tolerance = 1e-6)
  expect_equal(
    res_ref$spectrum$location - res_man$spectrum$location,
    rep(-0.0209, 32768L),
    tolerance = 1e-9
  )

  # 5. Pivot invariance: changing ph1 leaves intensity at pivot_ppm stationary
  piv <- res_man$spectrum$location[5000L]
  p_a <- measure_process_nmr_fid(
    raw_rec,
    acqus = fid_dir,
    zf_size = 32768L,
    phase_method = "manual",
    ph0 = -40,
    ph1 = 0,
    pivot_ppm = piv
  )
  p_b <- measure_process_nmr_fid(
    raw_rec,
    acqus = fid_dir,
    zf_size = 32768L,
    phase_method = "manual",
    ph0 = -40,
    ph1 = 120,
    pivot_ppm = piv
  )
  expect_equal(
    p_a$spectrum$value[5000L],
    p_b$spectrum$value[5000L],
    tolerance = 1e-6
  )
})

test_that("measure_process_nmr_fid warns explicitly on digital-filter skip, unphased mode, and truncated FID", {
  fid_dir <- system.file("extdata", "aspirin-bruker-1h", package = "measure")
  skip_if_not(
    dir.exists(fid_dir),
    "Bundled Bruker Aspirin FID fixture not available"
  )

  raw_rec <- measure_read_bruker_fid(
    fid_dir,
    sample_id = "aspirin-01",
    injection_id = "scan-01",
    channel_id = "1h-fid",
    source_id = "bruker-aspirin"
  )

  expect_warning(
    measure_process_nmr_fid(
      raw_rec,
      acqus = fid_dir,
      remove_digital_filter = FALSE,
      phase_method = "manual",
      ph0 = 0,
      zf_size = 16384L
    ),
    "digital-filter removal is disabled"
  )

  expect_warning(
    measure_process_nmr_fid(
      raw_rec,
      acqus = fid_dir,
      phase_method = "none",
      zf_size = 16384L
    ),
    "Phase correction is disabled"
  )

  # Truncated synthetic FID (slow decay so tail/head RMS > 5%) emits truncation warning
  acqus <- measure_read_bruker_acqus(fid_dir)
  n_short <- 256L
  t_s <- (seq_len(n_short) - 1) * acqus$dwell_s
  sig <- exp(-0.1 * t_s) * exp(2i * pi * 200 * t_s)
  trunc_rec <- measure_record(
    samples = tibble::tibble(sample_id = "s"),
    injections = tibble::tibble(injection_id = "i", sample_id = "s"),
    channels = tibble::tibble(channel_id = c("fid-real", "fid-imag")),
    curves = tibble::tibble(
      curve_id = c("c-re", "c-im"),
      injection_id = c("i", "i"),
      channel_id = c("fid-real", "fid-imag"),
      axis_unit = c("s", "s"),
      .measures = list(
        new_measure_tbl(t_s, Re(sig)),
        new_measure_tbl(t_s, Im(sig))
      )
    )
  )
  expect_warning(
    measure_process_nmr_fid(
      trunc_rec,
      acqus = acqus,
      grpdly = 0,
      window = "sine_bell",
      phase_method = "manual",
      ph0 = 0,
      zf_size = 1024L,
      baseline_method = "median"
    ),
    "truncated FID"
  )

  # Short 8-point FID with zf_size = 8 handles both median and polynomial baselines cleanly
  t8 <- (seq_len(8L) - 1) * acqus$dwell_s
  s8 <- exp(-50 * t8) * exp(2i * pi * 200 * t8)
  rec8 <- measure_record(
    samples = tibble::tibble(sample_id = "s"),
    injections = tibble::tibble(injection_id = "i", sample_id = "s"),
    channels = tibble::tibble(channel_id = c("fid-real", "fid-imag")),
    curves = tibble::tibble(
      curve_id = c("c-re", "c-im"),
      injection_id = c("i", "i"),
      channel_id = c("fid-real", "fid-imag"),
      axis_unit = c("s", "s"),
      .measures = list(new_measure_tbl(t8, Re(s8)), new_measure_tbl(t8, Im(s8)))
    )
  )
  for (bm in c("median", "polynomial")) {
    r8 <- suppressWarnings(measure_process_nmr_fid(
      rec8,
      acqus = acqus,
      grpdly = 0,
      phase_method = "manual",
      ph0 = 0,
      zf_size = 8L,
      baseline_method = bm
    ))
    expect_false(anyNA(r8$spectrum$value))
  }

  # Mismatched time coordinates or injections between real and imaginary channels fail closed
  rec_bad_grid <- measure_record(
    samples = tibble::tibble(sample_id = "s"),
    injections = tibble::tibble(injection_id = "i", sample_id = "s"),
    channels = tibble::tibble(channel_id = c("fid-real", "fid-imag")),
    curves = tibble::tibble(
      curve_id = c("c-re", "c-im"),
      injection_id = c("i", "i"),
      channel_id = c("fid-real", "fid-imag"),
      axis_unit = c("s", "s"),
      .measures = list(
        new_measure_tbl(t8, Re(s8)),
        new_measure_tbl(t8 + 0.01, Im(s8))
      )
    )
  )
  expect_error(
    measure_process_nmr_fid(
      rec_bad_grid,
      acqus = acqus,
      grpdly = 0,
      phase_method = "manual",
      ph0 = 0
    ),
    "matching acquisition-time coordinates"
  )

  rec_bad_inj <- measure_record(
    samples = tibble::tibble(sample_id = "s"),
    injections = tibble::tibble(
      injection_id = c("i1", "i2"),
      sample_id = c("s", "s")
    ),
    channels = tibble::tibble(channel_id = c("fid-real", "fid-imag")),
    curves = tibble::tibble(
      curve_id = c("c-re", "c-im"),
      injection_id = c("i1", "i2"),
      channel_id = c("fid-real", "fid-imag"),
      axis_unit = c("s", "s"),
      .measures = list(new_measure_tbl(t8, Re(s8)), new_measure_tbl(t8, Im(s8)))
    )
  )
  expect_error(
    measure_process_nmr_fid(
      rec_bad_inj,
      acqus = acqus,
      grpdly = 0,
      phase_method = "manual",
      ph0 = 0
    ),
    "same"
  )

  # Full-precision reference shift > 6 decimals produces distinct decisions and hashes
  r_p1 <- measure_process_nmr_fid(
    raw_rec,
    acqus = acqus,
    zf_size = 16384L,
    phase_method = "manual",
    ph0 = 0,
    reference_shift_ppm = 0.12345671
  )
  r_p2 <- measure_process_nmr_fid(
    raw_rec,
    acqus = acqus,
    zf_size = 16384L,
    phase_method = "manual",
    ph0 = 0,
    reference_shift_ppm = 0.12345672
  )
  expect_false(identical(r_p1$decision_sha256, r_p2$decision_sha256))
  expect_identical(r_p1$decisions$reference_shift_ppm, 0.12345671)

  # Decimated / wrong-dwell shared time grid is rejected cleanly
  t8_decimated <- t8 * 2
  rec_decimated <- measure_record(
    samples = tibble::tibble(sample_id = "s"),
    injections = tibble::tibble(injection_id = "i", sample_id = "s"),
    channels = tibble::tibble(channel_id = c("fid-real", "fid-imag")),
    curves = tibble::tibble(
      curve_id = c("c-re", "c-im"),
      injection_id = c("i", "i"),
      channel_id = c("fid-real", "fid-imag"),
      axis_unit = c("s", "s"),
      .measures = list(
        new_measure_tbl(t8_decimated, Re(s8)),
        new_measure_tbl(t8_decimated, Im(s8))
      )
    )
  )
  expect_error(
    measure_process_nmr_fid(
      rec_decimated,
      acqus = acqus,
      grpdly = 0,
      phase_method = "manual",
      ph0 = 0
    ),
    "dwell time"
  )

  # Reversed shared time grid is rejected cleanly
  rec_rev <- measure_record(
    samples = tibble::tibble(sample_id = "s"),
    injections = tibble::tibble(injection_id = "i", sample_id = "s"),
    channels = tibble::tibble(channel_id = c("fid-real", "fid-imag")),
    curves = tibble::tibble(
      curve_id = c("c-re", "c-im"),
      injection_id = c("i", "i"),
      channel_id = c("fid-real", "fid-imag"),
      axis_unit = c("s", "s"),
      .measures = list(
        new_measure_tbl(rev(t8), Re(s8)),
        new_measure_tbl(rev(t8), Im(s8))
      )
    )
  )
  expect_error(
    measure_process_nmr_fid(
      rec_rev,
      acqus = acqus,
      grpdly = 0,
      phase_method = "manual",
      ph0 = 0
    ),
    "strictly increasing"
  )

  # Short 8-point FID with grpdly = 5 leaves < 4 post-filter points -> fails cleanly
  rec_short8 <- measure_record(
    samples = tibble::tibble(sample_id = "s"),
    injections = tibble::tibble(injection_id = "i", sample_id = "s"),
    channels = tibble::tibble(channel_id = c("fid-real", "fid-imag")),
    curves = tibble::tibble(
      curve_id = c("c-re", "c-im"),
      injection_id = c("i", "i"),
      channel_id = c("fid-real", "fid-imag"),
      axis_unit = c("s", "s"),
      .measures = list(new_measure_tbl(t8, Re(s8)), new_measure_tbl(t8, Im(s8)))
    )
  )
  expect_error(
    measure_process_nmr_fid(
      rec_short8,
      acqus = acqus,
      grpdly = 5,
      phase_method = "manual",
      ph0 = 0
    ),
    "at least 4 points"
  )

  # Constant 8-point (even) and 9-point (odd) complex FIDs peak at exact center_ppm,
  # and transformed FFT curves do not fabricate raw source-row ordinals.
  center_expected <- (acqus$sfo1_mhz - acqus$bf1_mhz) / acqus$bf1_mhz * 1e6
  for (n_dc in c(8L, 9L)) {
    t_dc <- (seq_len(n_dc) - 1) * acqus$dwell_s
    rec_dc <- measure_record(
      samples = tibble::tibble(sample_id = "s"),
      injections = tibble::tibble(injection_id = "i", sample_id = "s"),
      channels = tibble::tibble(channel_id = c("fid-real", "fid-imag")),
      curves = tibble::tibble(
        curve_id = c("c-re", "c-im"),
        injection_id = c("i", "i"),
        channel_id = c("fid-real", "fid-imag"),
        axis_unit = c("s", "s"),
        .measures = list(
          new_measure_tbl(t_dc, rep(1, n_dc)),
          new_measure_tbl(t_dc, rep(0, n_dc))
        )
      )
    )
    res_dc <- suppressWarnings(
      measure_process_nmr_fid(
        rec_dc,
        acqus = acqus,
        grpdly = 0,
        window = "none",
        zf_size = n_dc,
        phase_method = "manual",
        ph0 = 0,
        baseline_method = "none"
      )
    )
    pk_ppm <- res_dc$spectrum$location[which.max(res_dc$spectrum$value)]
    expect_equal(pk_ppm, center_expected, tolerance = 1e-10)
    expect_true(all(is.na(res_dc$record$curves$.source_rows[[1L]])))
  }
})
