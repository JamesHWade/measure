# ==============================================================================
# Tests for the processed 1D NMR pilot (#286)
#
# Covers:
# - JCAMP-DX 1D NMR NTUPLES + ASDF (SQZ/DIF/DUP) decoding and fail-closed checks
# - step_measure_exclude(mode = "mask") and gap-safe integration
# - NA-safe and flat-top-safe peak detection
# - Referenced 1D 1H NMR workflow on inst/extdata/PCRF.jdx vs 60-digit oracle
# ==============================================================================

test_that("measure_read_jcamp decodes the 1D NMR NTUPLES/ASDF fixture PCRF.jdx", {
  path <- system.file(
    "extdata",
    "PCRF.jdx",
    package = "measure",
    mustWork = TRUE
  )
  rec <- measure_read_jcamp(
    path,
    sample_id = "pcrf",
    injection_id = "nmr-2016-11-22",
    channel_id = "1h-nmr",
    curve_id = "pcrf-1h",
    source_id = "PCRF.jdx"
  )

  expect_identical(validate_measure_record(rec), rec)
  expect_identical(
    rec$sources$source_sha256,
    "ec4bab2b5f8fdd1949918162af4bf46ecf9a4377735f1aafed7fe79e1fe70bea"
  )
  expect_identical(rec$curves$axis_name, "FREQUENCY")
  expect_identical(rec$curves$axis_unit, "PPM")
  expect_identical(rec$curves$value_name, "SPECTRUM/REAL")
  expect_identical(rec$curves$value_unit, "ARBITRARY UNITS")

  spec <- rec$curves$.measures[[1L]]
  expect_identical(nrow(spec), 7014L)
  expect_identical(rec$curves$.source_rows[[1L]], seq_len(7014L))
  expect_true(all(diff(spec$location) < 0))
  expect_equal(spec$location[1L], 6.18933112051544, tolerance = 1e-12)
  expect_equal(spec$location[7014L], -0.825621905703917, tolerance = 1e-12)
  expect_equal(
    spec$value[1L],
    -5074642 * 2.0188056109481e-10,
    tolerance = 1e-15
  )
  expect_equal(
    spec$value[7014L],
    -5296229 * 2.0188056109481e-10,
    tolerance = 1e-15
  )

  hdr <- measure_jcamp_headers(path)
  expect_identical(hdr$value[hdr$label == "OWNER"], "Public Domain")
  expect_identical(hdr$value[hdr$label == ".OBSERVE NUCLEUS"], "^1H")
  expect_identical(hdr$value[hdr$label == ".SOLVENT NAME"], "CHLOROFORM-D")
  expect_equal(
    as.numeric(hdr$value[hdr$label == ".OBSERVE FREQUENCY"]),
    399.78219837825,
    tolerance = 1e-11
  )
})

test_that("ASDF SQZ/DIF/DUP decoding supports NMR XYDATA and fails closed on corruption", {
  # Encodes raw integers: [10, 12, 14, 14, 11, 11, 11] across two lines with DIF checkpoint
  # Line 1: anchor 10 -> A0 (10), K (12), T (+2 repeated -> 14), % (14)
  # Line 2: anchor 7 (checkpoint at index 4) -> A4 (14), l (11), U (repeat 11 -> 3 total: 11, 11, 11)
  # Wait: DUP after DIF repeats the DIF; use SQZ before DUP to repeat value!
  # Line 1: 10 A0 K T % -> [10, 12, 14, 14] (4 points; last_dif = 0)
  # Line 2: 7  A4 l S0? No, use a1 (-1) then U (3 copies of -1)
  # Let's encode [10, 12, 14, 14, -1, -1, -1]:
  # Line 1: 10A0KT%     -> [10, 12, 14, 14] (last=14, used_dif=TRUE)
  # Line 2: 7A4aU       -> checkpoint A4 (14), a (-1), U (-1, -1) -> [-1, -1, -1]
  # Grid: FIRSTX=10, LASTX=4, NPOINTS=7, XFACTOR=1, YFACTOR=0.5 -> x = 10,9,8,7,6,5,4
  make_nmr_jdx <- function(data_lines, extra_headers = character()) {
    c(
      "##TITLE=Synthetic NMR",
      "##JCAMP-DX=5.00",
      "##DATA TYPE=NMR SPECTRUM",
      "##$FLAG",
      "##XUNITS=PPM",
      "##YUNITS=ARBITRARY UNITS",
      "##XFACTOR=1",
      "##YFACTOR=0.5",
      "##FIRSTX=10",
      "##LASTX=4",
      "##NPOINTS=7",
      extra_headers,
      "##XYDATA=(X++(Y..Y))",
      data_lines,
      "##END="
    )
  }

  path <- withr::local_tempfile(fileext = ".jdx")
  writeLines(make_nmr_jdx(c("10A0KT%", "7A4aU")), path)
  rec <- measure_read_jcamp(path, "s1", "i1", "nmr", "c1", "src1")
  m <- rec$curves$.measures[[1L]]
  expect_identical(m$location, c(10, 9, 8, 7, 6, 5, 4))
  expect_equal(m$value, c(5, 6, 7, 7, -0.5, -0.5, -0.5))

  # Corrupt DIF checkpoint on line 2 (A5 = 15 instead of A4 = 14)
  writeLines(make_nmr_jdx(c("10A0KT%", "7A5aU")), path)
  expect_error(
    measure_read_jcamp(path, "s1", "i1", "nmr", "c1", "src1"),
    "checkpoint"
  )

  # Corrupt X anchor on line 2 (5 instead of 7)
  writeLines(make_nmr_jdx(c("10A0KT%", "5A4aU")), path)
  expect_error(
    measure_read_jcamp(path, "s1", "i1", "nmr", "c1", "src1"),
    "anchor"
  )

  # Oversized DUP token rejected before allocation
  writeLines(make_nmr_jdx(c("10A0S999999")), path)
  expect_error(
    measure_read_jcamp(path, "s1", "i1", "nmr", "c1", "src1"),
    "DUP|NPOINTS"
  )

  # Uncompressed NMR XYDATA with unsigned scientific notation (1E3, 2e2) stays AFFN
  affn_sci <- c(
    "##TITLE=AFFN Scientific NMR",
    "##JCAMP-DX=5.00",
    "##DATA TYPE=NMR SPECTRUM",
    "##XUNITS=PPM",
    "##YUNITS=ARBITRARY UNITS",
    "##XFACTOR=1",
    "##YFACTOR=1",
    "##FIRSTX=5",
    "##LASTX=3",
    "##NPOINTS=3",
    "##XYDATA=(X++(Y..Y))",
    "5 1E3 2e2 3E+1",
    "##END="
  )
  writeLines(affn_sci, path)
  rec_sci <- measure_read_jcamp(path, "s1", "i1", "nmr", "c1", "src1")
  expect_identical(rec_sci$curves$.measures[[1L]]$location, c(5, 4, 3))
  expect_equal(rec_sci$curves$.measures[[1L]]$value, c(1000, 200, 30))

  # 2D NTUPLES rejected cleanly
  ntup_2d <- c(
    "##TITLE=2D test",
    "##JCAMP-DX=6.00",
    "##DATA TYPE=NMR SPECTRUM",
    "##DATA CLASS=NTUPLES",
    "##NUM DIM=2",
    "##NTUPLES=nD NMR SPECTRUM",
    "##VAR NAME=F1, F2, Y",
    "##SYMBOL=F1, F2, Y",
    "##VAR TYPE=INDEPENDENT, INDEPENDENT, DEPENDENT",
    "##VAR FORM=AFFN, AFFN, AFFN",
    "##VAR DIM=2, 2, 2",
    "##UNITS=PPM, PPM, ARBITRARY UNITS",
    "##FIRST=10, 10, 0",
    "##LAST=0, 0, 0",
    "##FACTOR=1, 1, 1",
    "##DATA TABLE=(F2++(Y..Y)), PROFILE",
    "10 1 2",
    "##END NTUPLES=",
    "##END="
  )
  writeLines(ntup_2d, path)
  expect_error(
    measure_read_jcamp(path, "s1", "i1", "nmr", "c1", "src1"),
    "1D NMR|multidimensional"
  )
})

test_that("step_measure_exclude mode = 'mask' keeps coordinates and blocks gap-bridging integrals", {
  spec <- new_measure_tbl(
    location = seq(0, 10, by = 0.5),
    value = rep(2, 21)
  )
  df <- tibble::tibble(id = "s1", signal = new_measure_list(list(spec)))

  masked_rec <- recipes::recipe(~., data = df) |>
    recipes::update_role(id, new_role = "id") |>
    step_measure_exclude(
      ranges = list(c(4, 6)),
      mode = "mask",
      measures = "signal"
    ) |>
    recipes::prep()

  expect_message(print(masked_rec$steps[[1]]), "Mask 1 range")
  td <- recipes::tidy(masked_rec, number = 1)
  expect_identical(td$mode, "mask")

  baked <- recipes::bake(masked_rec, new_data = NULL)
  m <- baked$signal[[1L]]
  expect_identical(m$location, spec$location)
  in_ex <- m$location >= 4 & m$location <= 6
  expect_true(all(is.na(m$value[in_ex])))
  expect_true(all(m$value[!in_ex] == 2))

  # Integrating over a window that overlaps the masked gap returns NA_real_
  int_rec <- recipes::recipe(~., data = baked) |>
    recipes::update_role(id, new_role = "id") |>
    step_measure_integrals(
      regions = list(clean = c(0, 3), bridged = c(3, 7)),
      measures = "signal",
      prefix = "area_"
    ) |>
    recipes::prep()
  areas <- recipes::bake(int_rec, new_data = NULL)
  expect_equal(areas$area_clean, 6, tolerance = 1e-12)
  expect_true(is.na(areas$area_bridged))

  # Positional 3rd argument continues to bind to `measures` for backward compatibility
  pos_rec <- recipes::recipe(~., data = df) |>
    recipes::update_role(id, new_role = "id") |>
    step_measure_exclude(list(c(4, 6)), "signal") |>
    recipes::prep()
  pos_baked <- recipes::bake(pos_rec, new_data = NULL)
  expect_false(any(
    pos_baked$signal[[1L]]$location >= 4 & pos_baked$signal[[1L]]$location <= 6
  ))
})

test_that("peak detection handles NA masked gaps and clipped flat-top NMR peaks", {
  # Two Lorentzian peaks separated by a masked solvent interval, plus a flat-top peak
  x <- seq(0, 6, by = 0.01)
  y <- 1 / (1 + ((x - 1.5) / 0.05)^2) + 0.8 / (1 + ((x - 4.5) / 0.05)^2)
  # Mask [2.5, 3.5] with NA and clip the apex at 1.5 across 3 points
  y[x >= 2.5 & x <= 3.5] <- NA_real_
  apex <- which.min(abs(x - 1.5))
  y[(apex - 1L):(apex + 1L)] <- 0.9

  df <- tibble::tibble(
    id = "s1",
    signal = new_measure_list(list(new_measure_tbl(x, y)))
  )

  for (alg in c("prominence", "derivative")) {
    pk_rec <- recipes::recipe(~., data = df) |>
      recipes::update_role(id, new_role = "id") |>
      step_measure_peaks_detect(
        measures = "signal",
        algorithm = alg,
        min_height = 0.5
      ) |>
      recipes::prep()
    pks <- recipes::bake(pk_rec, new_data = NULL)$.peaks[[1L]]
    expect_equal(nrow(pks), 2L)
    expect_equal(sort(pks$location), c(1.5, 4.5), tolerance = 0.02)
  }
})

test_that("processed 1D NMR pilot reproduces 60-digit oracle and passes acceptance controls", {
  path <- system.file(
    "extdata",
    "PCRF.jdx",
    package = "measure",
    mustWork = TRUE
  )
  rec <- measure_read_jcamp(
    path,
    sample_id = "pcrf",
    injection_id = "nmr-2016-11-22",
    channel_id = "1h-nmr",
    curve_id = "pcrf-1h",
    source_id = "PCRF.jdx"
  )
  hdr <- measure_jcamp_headers(path)
  freq_mhz <- as.numeric(hdr$value[hdr$label == ".OBSERVE FREQUENCY"])
  raw_spec <- rec$curves$.measures[[1L]]

  # Locate TMS reference peak in [-0.15, 0.15] ppm
  find_reference_shift <- function(spec, window = c(-0.15, 0.15), target = 0) {
    sub <- spec[
      spec$location >= window[1L] &
        spec$location <= window[2L] &
        is.finite(spec$value),
    ]
    if (nrow(sub) == 0L) {
      return(NA_real_)
    }
    target - sub$location[which.max(sub$value)]
  }

  shift_ppm <- find_reference_shift(raw_spec)
  expect_equal(shift_ppm, 0.016396610080, tolerance = 1e-11)

  # Missing reference peak check
  trimmed_no_tms <- new_measure_tbl(
    raw_spec$location[raw_spec$location >= 1.0],
    raw_spec$value[raw_spec$location >= 1.0]
  )
  expect_true(is.na(find_reference_shift(trimmed_no_tms)))

  # Apply referencing and masked solvent/water exclusion via core recipe
  sample_df <- tibble::tibble(
    sample_id = rec$samples$sample_id,
    spectrum = rec$curves$.measures
  )
  nmr_recipe <- recipes::recipe(~., data = sample_df) |>
    recipes::update_role(sample_id, new_role = "id") |>
    step_measure_calibrate_x(
      calibration = function(x) x + shift_ppm,
      measures = "spectrum"
    ) |>
    step_measure_exclude(
      ranges = list(c(1.52, 1.68)),
      mode = "mask",
      measures = "spectrum"
    ) |>
    recipes::prep()

  processed <- recipes::bake(nmr_recipe, new_data = NULL)
  spec <- processed$spectrum[[1L]]

  # Verify TMS sits at 0.000000 ppm after referencing
  tms_after <- spec[spec$location >= -0.15 & spec$location <= 0.15, ]
  expect_equal(
    tms_after$location[which.max(tms_after$value)],
    0,
    tolerance = 1e-12
  )

  # Verify recipe replays identically on ascending ppm order
  asc_df <- tibble::tibble(
    sample_id = "pcrf-asc",
    spectrum = new_measure_list(list(new_measure_tbl(
      rev(raw_spec$location),
      rev(raw_spec$value)
    )))
  )
  spec_asc <- recipes::bake(nmr_recipe, new_data = asc_df)$spectrum[[1L]]
  expect_equal(rev(spec$location), spec_asc$location, tolerance = 1e-12)
  expect_identical(rev(spec$value), spec_asc$value)

  # Endpoint-baseline region integration helper (matches tools/nmr/reference-1d.py)
  integrate_window <- function(s, lim) {
    sub <- s[s$location >= lim[1L] & s$location <= lim[2L], ]
    sub <- sub[order(sub$location), ]
    if (nrow(sub) < 2L || anyNA(sub$value)) {
      return(NA_real_)
    }
    bl <- stats::approx(
      range(sub$location),
      c(sub$value[1L], sub$value[nrow(sub)]),
      sub$location
    )$y
    corr <- new_measure_tbl(sub$location, sub$value - bl)
    df_w <- tibble::tibble(signal = new_measure_list(list(corr)))
    ir <- recipes::recipe(~., data = df_w) |>
      step_measure_integrals(
        regions = list(win = lim),
        measures = "signal",
        prefix = "area_"
      ) |>
      recipes::prep()
    recipes::bake(ir, new_data = df_w)$area_win[[1L]]
  }

  # Match 60-digit Python reference within 1e-12 on both descending and ascending inputs
  area_alpha <- integrate_window(spec, c(2.22, 2.40))
  area_bis <- integrate_window(spec, c(2.68, 2.86))
  area_glyc <- integrate_window(spec, c(4.06, 4.38))

  expect_equal(area_alpha, 0.003177626096829, tolerance = 1e-12)
  expect_equal(area_bis, 0.001778720058202, tolerance = 1e-12)
  expect_equal(area_glyc, 0.002122012174032, tolerance = 1e-12)
  expect_equal(
    integrate_window(spec_asc, c(2.22, 2.40)),
    area_alpha,
    tolerance = 1e-12
  )
  expect_equal(area_alpha / area_glyc, 1.497458938132, tolerance = 1e-9)

  # Window overlapping masked [1.52, 1.68] interval fails closed as NA_real_
  expect_true(is.na(integrate_window(spec, c(1.45, 1.75))))

  # Lorentzian deconvolution of the overlapping alpha-CH2 triplet on descending & ascending axes
  sub <- spec[spec$location >= 2.22 & spec$location <= 2.40, ]
  sub_asc <- sub[order(sub$location), ]
  bl <- stats::approx(
    range(sub_asc$location),
    c(sub_asc$value[1L], sub_asc$value[nrow(sub_asc)]),
    sub_asc$location
  )$y
  corr_asc <- new_measure_tbl(sub_asc$location, sub_asc$value - bl)
  df_trip <- tibble::tibble(signal = new_measure_list(list(corr_asc)))
  deconv_rec <- recipes::recipe(~., data = df_trip) |>
    step_measure_peaks_detect(
      measures = "signal",
      min_height = 0.02,
      min_prominence = 0.01
    ) |>
    step_measure_peaks_deconvolve(model = "lorentzian", measures = "signal") |>
    recipes::prep()
  pks <- recipes::bake(deconv_rec, new_data = df_trip)$.peaks[[1L]]
  expect_identical(nrow(pks), 3L)
  expect_true(all(pks$fit_r_squared > 0.98))
  j_hz <- diff(sort(pks$location)) * freq_mhz
  expect_equal(j_hz, c(7.4, 7.3), tolerance = 0.5)
  expect_equal(pks$area / pks$area[1L], c(1, 2.1, 1), tolerance = 0.15)

  # Provenance preserved via measure_results(source_record = rec)
  res <- measure_results(
    processed,
    measures = "spectrum",
    id_cols = "sample_id",
    source_record = rec
  )
  expect_identical(
    res$provenance$sources$source_sha256,
    "ec4bab2b5f8fdd1949918162af4bf46ecf9a4377735f1aafed7fe79e1fe70bea"
  )
})
