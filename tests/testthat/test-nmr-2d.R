test_that("measure_nmr_2d_spec validates 2D NMR conventions and sign modes", {
  spec <- measure_nmr_2d_spec(
    experiment = "HSQC",
    f2_nucleus = "1H",
    f1_nucleus = "13C",
    f2_freq_mhz = 600.13,
    f1_freq_mhz = 150.903,
    solvent = "CDCl3",
    sign_convention = "edited_ch_neg_ch2_pos",
    pulse_program = "hsqcedetgpsisp2.3"
  )
  expect_s3_class(spec, "measure_nmr_2d_spec")
  expect_equal(spec$f2_dim_name, "F2_1H")
  expect_equal(spec$f1_dim_name, "F1_13C")
  expect_equal(spec$f2_unit, "ppm")
  expect_equal(spec$f1_unit, "ppm")
  expect_output(print(spec), "measure_nmr_2d_spec")

  expect_error(
    measure_nmr_2d_spec("INVALID", "1H", "13C", 600, 150),
    "must be one of"
  )
  expect_error(
    measure_nmr_2d_spec("COSY", "1H", "1H", -600, 600),
    "positive finite"
  )
})

test_that("measure_read_bruker_2d imports Ibuprofen edited HSQC into bundle-conformant measure_acquisition", {
  hsqc_dir <- system.file(
    "extdata",
    "ibuprofen-bruker-hsqc",
    package = "measure"
  )
  skip_if_not(
    dir.exists(hsqc_dir),
    "Bundled Bruker Ibuprofen HSQC fixture not available"
  )

  pl <- measure_read_bruker_2d(
    hsqc_dir,
    sample_id = "ibuprofen-cdcl3",
    injection_id = "exp-04",
    source_id = "bruker-ibuprofen-hsqc",
    experiment = "HSQC",
    sign_convention = "edited_ch_neg_ch2_pos"
  )
  expect_s3_class(pl, "measure_nmr_2d")
  expect_s3_class(pl$acquisition, "measure_acquisition")
  expect_no_error(validate_measure_acquisition(pl$acquisition))
  expect_output(print(pl), "measure_nmr_2d")

  # Verify exact SHA-256 checksums matching tools/nmr/reference-2d.py
  expect_equal(
    unname(pl$digests["data_file"]),
    "e23e0a4b7a595e61b7a5bf60f3bd80948a88448997f278767cf2b71c33ac4176"
  )
  expect_equal(
    unname(pl$digests["uncompressed_2rr"]),
    "6363421f4aad87b7f90d9ae0293633d3355cf40c3474d217d99a5a5610e2430c"
  )
  expect_equal(dim(pl$matrix), c(512L, 512L))
  expect_equal(pl$f2_ppm[1L], 9.506928, tolerance = 1e-5)
  expect_equal(pl$f2_ppm[512L], -0.487370, tolerance = 1e-4)
  expect_equal(pl$f1_ppm[1L], 152.827, tolerance = 1e-4)
  expect_equal(pl$f1_ppm[512L], -12.51896, tolerance = 1e-3)
  expect_equal(min(pl$matrix), -46705538.75, tolerance = 1e-2)
  expect_equal(max(pl$matrix), 17900402.0, tolerance = 1e-2)

  # Verify measure_nd_tbl dimension metadata and parser declaration (#232)
  nd <- pl$acquisition$arrays$.measures[[1L]]
  expect_true(is_measure_nd_tbl(nd))
  expect_equal(attr(nd, "dim_names"), c("F2_1H", "F1_13C"))
  expect_equal(attr(nd, "dim_units"), c("ppm", "ppm"))
  expect_equal(nrow(pl$acquisition$record$curves), 2L)

  decl <- measure_parser(pl$acquisition)
  expect_s3_class(decl, "measure_parser_declaration")
  expect_equal(decl$profile, "measure-acquisition")
  expect_equal(nrow(decl$source_digests), 5L)

  # Auto sign detection stays phase_sensitive (never guesses CH/CH2 polarity from amplitude)
  pl_auto <- measure_read_bruker_2d(
    hsqc_dir,
    sample_id = "ibuprofen-cdcl3",
    injection_id = "exp-04",
    source_id = "bruker-ibuprofen-hsqc",
    experiment = "HSQC",
    sign_convention = "auto"
  )
  expect_equal(pl_auto$spec$sign_convention, "phase_sensitive")

  # Verify multi-tile XDIM un-tiling helper on a 4x4 tiled synthetic matrix
  tile_vals <- c(
    1,
    2,
    5,
    6,
    3,
    4,
    7,
    8,
    9,
    10,
    13,
    14,
    11,
    12,
    15,
    16
  )
  expected_mat <- matrix(1:16, nrow = 4L, ncol = 4L, byrow = TRUE)
  expect_equal(.bruker_untile_2d(tile_vals, 4L, 4L, 2L, 2L), expected_mat)
})

test_that("measure_nmr_2d_slice and measure_nmr_2d_projections preserve axes, signs, and bounds", {
  hsqc_dir <- system.file(
    "extdata",
    "ibuprofen-bruker-hsqc",
    package = "measure"
  )
  skip_if_not(
    dir.exists(hsqc_dir),
    "Bundled Bruker Ibuprofen HSQC fixture not available"
  )

  pl <- measure_read_bruker_2d(
    hsqc_dir,
    sample_id = "ibu",
    injection_id = "exp-04",
    source_id = "src",
    experiment = "HSQC",
    sign_convention = "edited_ch_neg_ch2_pos"
  )

  # Bounded slice around the 44.87 ppm CH2/CH overlap (order-insensitive bounds)
  win_asc <- measure_nmr_2d_slice(
    pl,
    f2_range = c(2.0, 4.0),
    f1_range = c(38, 52)
  )
  win_desc <- measure_nmr_2d_slice(
    pl,
    f2_range = c(4.0, 2.0),
    f1_range = c(52, 38)
  )
  expect_identical(win_asc$matrix, win_desc$matrix)
  expect_true(is_measure_nd_tbl(win_asc$nd_tbl))
  expect_equal(attr(win_asc$nd_tbl, "dim_names"), c("F2_1H", "F1_13C"))
  expect_gt(max(win_asc$matrix), 1.5e7)
  expect_lt(min(win_asc$matrix), -7e6)

  # Point-budget guard fails closed when exceeded
  expect_error(
    measure_nmr_2d_slice(pl, max_points = 100L),
    "exceeding"
  )

  # Projections across all 4 aggregation modes
  for (m in c("skyline_abs", "skyline_signed", "sum_abs", "sum")) {
    pr <- measure_nmr_2d_projections(pl, method = m)
    expect_equal(nrow(pr$f2), 512L)
    expect_equal(nrow(pr$f1), 512L)
  }
  pr_signed <- measure_nmr_2d_projections(pl, method = "skyline_signed")
  expect_gt(max(pr_signed$f2$value), 1.7e7)
  expect_lt(min(pr_signed$f2$value), -4.6e7)

  # Native acquisition conformance round-trip on a compact sliced acquisition
  compact_acq <- measure_acquisition(
    record = measure_record(
      samples = tibble::tibble(sample_id = "ibu"),
      injections = tibble::tibble(injection_id = "exp-04", sample_id = "ibu"),
      channels = tibble::tibble(channel_id = "hsqc"),
      sources = tibble::tibble(
        source_id = "s1",
        source_name = "2rr.gz",
        source_sha256 = unname(pl$digests["data_file"])
      )
    ),
    streams = tibble::tibble(
      stream_id = "st1",
      injection_id = "exp-04",
      channel_id = "hsqc",
      kind = "nd",
      source_id = "s1"
    ),
    arrays = tibble::tibble(
      array_id = "arr1",
      stream_id = "st1",
      .measures = list(win_asc$nd_tbl)
    )
  )
  decl <- measure_parser_declaration(
    parser_name = "measure-bruker-2d-pdata",
    parser_version = "0.1.0",
    source_format = "Bruker 2D processed real plane",
    profile = "measure-acquisition",
    source_digests = c(s1 = unname(pl$digests["data_file"]))
  )
  compact_acq <- measure_set_parser(compact_acq, decl)
  bdir <- file.path(withr::local_tempdir(), "hsqc-bundle")
  write_measure_acquisition(compact_acq, bdir)
  chk <- check_measure_bundle(bdir, require_parser = TRUE)
  expect_true(isTRUE(chk$valid))
  expect_true(isTRUE(chk$has_parser_declaration))
})

test_that("measure_nmr_2d_peaks reproduces all 7 Ibuprofen edited-HSQC peaks, 1D linkage, and artifact flags", {
  hsqc_dir <- system.file(
    "extdata",
    "ibuprofen-bruker-hsqc",
    package = "measure"
  )
  skip_if_not(
    dir.exists(hsqc_dir),
    "Bundled Bruker Ibuprofen HSQC fixture not available"
  )

  pl <- measure_read_bruker_2d(
    hsqc_dir,
    sample_id = "ibuprofen-cdcl3",
    injection_id = "exp-04",
    source_id = "bruker-ibuprofen-hsqc",
    experiment = "HSQC",
    sign_convention = "edited_ch_neg_ch2_pos"
  )

  f2_1d <- tibble::tribble(
    ~region_id     , ~shift_ppm ,
    "Ar-H(2,6)"    , 7.248      ,
    "Ar-H(3,5)"    , 7.129      ,
    "alpha-CH"     , 3.733      ,
    "benzylic-CH2" , 2.471      ,
    "iBu-CH"       , 1.867      ,
    "alpha-CH3"    , 1.524      ,
    "iBu-CH3"      , 0.922
  )
  f1_1d <- tibble::tribble(
    ~region_id        , ~shift_ppm ,
    "C(3,5)-Ar"       , 129.42     ,
    "C(2,6)-Ar"       , 127.30     ,
    "C-45ppm-overlap" ,  45.04     ,
    "C-iBu-CH"        ,  30.21     ,
    "C-iBu-CH3"       ,  22.42     ,
    "C-alpha-CH3"     ,  18.11
  )

  # At 5% threshold: exactly the 7 real Ibuprofen cross-peaks, matching tools/nmr/reference-2d.py
  pks5 <- measure_nmr_2d_peaks(
    pl,
    threshold_fraction = 0.05,
    f2_1d_regions = f2_1d,
    f1_1d_regions = f1_1d
  )
  expect_equal(nrow(pks5), 7L)
  expect_true(!any(pks5$flag_t1_noise))
  expect_true(!any(pks5$flag_edge_aliased))

  expected_f2 <- c(0.9208, 7.2381, 1.5271, 7.1208, 2.4659, 3.7372, 1.8596)
  expected_f1 <- c(
    22.4269,
    127.2647,
    18.2204,
    129.5297,
    45.0771,
    45.0771,
    30.1927
  )
  expected_sign <- c(-1L, -1L, -1L, -1L, 1L, -1L, -1L)
  expected_mult <- c(
    "CH/CH3",
    "CH/CH3",
    "CH/CH3",
    "CH/CH3",
    "CH2",
    "CH/CH3",
    "CH/CH3"
  )

  expect_equal(pks5$f2_ppm, expected_f2, tolerance = 0.005)
  expect_equal(pks5$f1_ppm, expected_f1, tolerance = 0.05)
  expect_identical(pks5$sign, expected_sign)
  expect_identical(pks5$multiplicity_class, expected_mult)

  # Both peaks sharing the 45.04 ppm 1D 13C region are flagged as competing 1D F1 assignment
  overlap_rows <- pks5[pks5$linked_f1_region == "C-45ppm-overlap", ]
  expect_equal(nrow(overlap_rows), 2L)
  expect_true(all(overlap_rows$flag_competing_assignment))
  expect_setequal(overlap_rows$multiplicity_class, c("CH2", "CH/CH3"))

  # Lowering threshold to 3% picks up weak dispersive/t1 side-lobes, all flagged flag_t1_noise = TRUE
  pks3 <- measure_nmr_2d_peaks(
    pl,
    threshold_fraction = 0.03,
    f2_1d_regions = f2_1d,
    f1_1d_regions = f1_1d
  )
  expect_gt(nrow(pks3), 7L)
  weak_extra <- pks3[seq.int(8L, nrow(pks3)), ]
  expect_true(all(weak_extra$flag_t1_noise))

  # Edge-aliasing flag triggers when a peak lies near the spectral-width boundary
  pl_alias <- pl
  pl_alias$matrix[2L, 250L] <- 3.0e7
  pks_alias <- measure_nmr_2d_peaks(pl_alias, threshold_fraction = 0.05)
  edge_hit <- pks_alias[pks_alias$f1_row == 2L & pks_alias$f2_col == 250L, ]
  expect_equal(nrow(edge_hit), 1L)
  expect_true(isTRUE(edge_hit$flag_edge_aliased))

  # Flat-topped 2D plateau collapses into a single deterministic cross-peak
  pl_flat <- pl
  pl_flat$matrix[,] <- 0
  pl_flat$matrix[100L:101L, 200L:201L] <- 1000
  pks_flat <- measure_nmr_2d_peaks(pl_flat, threshold_fraction = 0.1)
  expect_equal(nrow(pks_flat), 1L)
  expect_false(pks_flat$flag_competing_assignment[1L])

  # Auto sign detection preserves weak negative peaks (< 5% of max |I|)
  tmp_dir <- withr::local_tempdir()
  for (fn in c("acqus", "acqu2s", "procs", "proc2s")) {
    file.copy(file.path(hsqc_dir, fn), file.path(tmp_dir, fn))
  }
  f1_si <- pl$spec$f1_processing$si
  f2_si <- pl$spec$f2_processing$si
  f1_xd <- pl$spec$f1_processing$xdim
  f2_xd <- pl$spec$f2_processing$xdim
  weak_mat <- matrix(0L, nrow = f1_si, ncol = f2_si)
  weak_mat[100L, 200L] <- 1000L
  weak_mat[200L, 400L] <- -40L
  # Tile matrix back into Bruker XDIM submatrices and write uncompressed 2rr
  n_rf <- f1_si %/% f1_xd
  n_cf <- f2_si %/% f2_xd
  tiled <- integer(f1_si * f2_si)
  pos <- 1L
  for (br in seq_len(n_rf)) {
    r_idx <- ((br - 1L) * f1_xd + 1L):(br * f1_xd)
    for (bc in seq_len(n_cf)) {
      c_idx <- ((bc - 1L) * f2_xd + 1L):(bc * f2_xd)
      block <- as.vector(t(weak_mat[r_idx, c_idx, drop = FALSE]))
      tiled[pos:(pos + length(block) - 1L)] <- block
      pos <- pos + length(block)
    }
  }
  con_2rr <- file(file.path(tmp_dir, "2rr"), "wb")
  on.exit(close(con_2rr), add = TRUE)
  writeBin(tiled, con_2rr, size = 4L, endian = "little")
  close(con_2rr)
  on.exit(NULL, add = FALSE)

  pl_weak <- measure_read_bruker_2d(
    tmp_dir,
    sample_id = "weak-neg",
    injection_id = "exp-05",
    source_id = "bruker-weak-neg",
    sign_convention = "auto"
  )
  expect_identical(pl_weak$spec$sign_convention, "phase_sensitive")
  pks_weak <- measure_nmr_2d_peaks(pl_weak, threshold_fraction = 0.01)
  expect_equal(nrow(pks_weak), 2L)
  expect_setequal(pks_weak$sign, c(1L, -1L))

  # Wide 3-cell flat-topped plateau collapses to a single deterministic peak even with neighborhood = 1
  plat_obj <- pl_weak
  plat_obj$matrix[] <- 0
  plat_obj$matrix[8L, 6:8] <- 100
  plat_obj$spec$sign_convention <- "unsigned"
  pks_plat <- measure_nmr_2d_peaks(
    plat_obj,
    threshold_fraction = 0.5,
    neighborhood = 1L
  )
  expect_equal(nrow(pks_plat), 1L)
  expect_equal(unname(pks_plat$f1_row), 8L)
  expect_equal(unname(pks_plat$f2_col), 6L)
})
