# One injection seen by a UV detector and a mass spectrometer. The recorded MS
# times run 0.1 min late. Ions A and B follow the UV peaks at 2.0 and 2.1 min.
# Ion C has no UV peak.
match_fixture <- function(
  ms_offset = 0.1,
  uv_offset = 0,
  unit = "min",
  uv_injection = "inj-1"
) {
  time <- seq(180, 260, by = 1) / 100
  peak <- function(at, sd = 0.02) 100 * exp(-0.5 * ((time - at) / sd)^2)
  signal <- cbind(peak(2.1), peak(2.2), peak(2.4))
  record <- measure_record(
    samples = tibble::tibble(sample_id = "mix"),
    injections = tibble::tibble(
      injection_id = c("inj-1", "inj-2"),
      sample_id = "mix"
    ),
    channels = tibble::tibble(channel_id = c("uv", "ms"))
  )
  x <- measure_acquisition(
    record,
    streams = tibble::tibble(
      stream_id = c("uv", "ms"),
      injection_id = c(uv_injection, "inj-1"),
      channel_id = c("uv", "ms"),
      kind = c("nd", "ms"),
      time_unit = c(NA, "min"),
      mz_unit = c(NA, "m/z")
    ),
    scans = tibble::tibble(
      scan_id = paste0("scan=", seq_along(time)),
      stream_id = "ms",
      scan_index = seq_along(time),
      scan_status = "acquired",
      retention_time = time,
      polarity = "positive",
      ms_level = 1L,
      spectrum_type = "centroid",
      .measures = lapply(seq_along(time), function(i) {
        new_measure_tbl(c(200, 300, 400), signal[i, ])
      })
    )
  )
  if (is.null(ms_offset)) {
    return(x)
  }
  measure_set_ms_metadata(
    x,
    measure_ms_metadata(tibble::tibble(
      stream_id = c("uv", "ms"),
      detector_offset = c(uv_offset, ms_offset),
      detector_offset_unit = ifelse(
        is.na(c(uv_offset, ms_offset)),
        NA_character_,
        unit
      )
    ))
  )
}

match_targets <- data.frame(
  candidate_id = c("A", "B", "C"),
  ion_id = c("A1", "B1", "C1"),
  mz = c(200, 300, 400)
)
match_ions <- function(x, targets = match_targets, ...) {
  measure_ms_targets(
    x,
    "ms",
    "positive",
    targets,
    time_range = c(1.8, 2.6),
    tolerance = 0.01,
    tolerance_unit = "mz",
    ...
  )
}
uv_peaks <- data.frame(peak_id = 1:2, location = c(2.0, 2.1))

test_that("recorded offsets decide which detector peak an ion matches", {
  delayed <- match_fixture(ms_offset = 0.1)
  result <- measure_ms_match_peaks(
    delayed,
    match_ions(delayed),
    uv_peaks,
    "uv",
    max_delta = 0.02
  )
  expect_identical(result$ions$peak_ids, list(1L, 2L, integer()))
  expect_identical(
    result$ions$match_status,
    c("one_peak", "one_peak", "no_peak")
  )
  expect_identical(result$peaks$candidate_ids, list("A", "B"))
  expect_equal(result$links$delta, c(0, -0.1, 0.1, 0, 0.3, 0.2))

  # A shared clock would pair ion A with the second peak instead.
  together <- match_fixture(ms_offset = 0)
  result <- measure_ms_match_peaks(
    together,
    match_ions(together),
    uv_peaks,
    "uv",
    max_delta = 0.02
  )
  expect_identical(result$ions$peak_ids, list(2L, integer(), integer()))
  expect_identical(result$peaks$match_status, c("no_ion", "one_candidate"))
})

test_that("only the difference between the two offsets matters", {
  x <- match_fixture(ms_offset = 0.35, uv_offset = 0.25)
  result <- measure_ms_match_peaks(
    x,
    match_ions(x),
    uv_peaks,
    "uv",
    max_delta = 0.02
  )
  expect_identical(result$ions$peak_ids, list(1L, 2L, integer()))
  expect_equal(result$links$peak_time[1:2], c(1.75, 1.85))
  expect_identical(
    result$processing$detector_offset,
    c(ms = 0.35, detector = 0.25)
  )

  negative <- match_fixture(ms_offset = -0.1)
  result <- measure_ms_match_peaks(
    negative,
    match_ions(negative),
    data.frame(peak_id = "late", location = 2.2),
    "uv",
    max_delta = 0.02
  )
  expect_identical(result$peaks$ion_ids, list("A1"))
})

test_that("several matches in either direction are all kept", {
  x <- match_fixture()
  targets <- rbind(
    match_targets,
    data.frame(candidate_id = "A", ion_id = "A2", mz = 200.005)
  )
  result <- measure_ms_match_peaks(
    x,
    match_ions(x, targets),
    uv_peaks,
    "uv",
    max_delta = 0.1
  )
  expect_identical(result$ions$peak_ids[[1]], 1:2)
  expect_identical(result$ions$match_status[[1]], "several_peaks")
  # Two ions of one candidate do not make a peak ambiguous. Another does.
  expect_identical(result$peaks$ion_ids[[1]], c("A1", "B1", "A2"))
  expect_identical(result$peaks$candidate_ids[[1]], c("A", "B"))
  expect_identical(result$peaks$match_status[[1]], "several_candidates")

  one <- measure_ms_match_peaks(
    x,
    match_ions(x, targets),
    uv_peaks,
    "uv",
    max_delta = 0.02
  )
  expect_identical(one$peaks$ion_ids[[1]], c("A1", "A2"))
  expect_identical(one$peaks$match_status[[1]], "one_candidate")
})

test_that("ions keep their own status and are compared only with an apex", {
  x <- match_fixture()
  shared <- rbind(
    match_targets,
    data.frame(candidate_id = "isobar", ion_id = "I1", mz = 200),
    data.frame(candidate_id = "control", ion_id = "N1", mz = 500)
  )
  result <- measure_ms_match_peaks(
    x,
    match_ions(x, shared),
    uv_peaks,
    "uv",
    max_delta = 0.02
  )
  expect_identical(
    result$ions$ion_status,
    c("ambiguous", "detected", "detected", "ambiguous", "no_evidence")
  )
  expect_identical(
    result$ions$match_status,
    c("one_peak", "one_peak", "no_peak", "one_peak", "not_compared")
  )
  expect_identical(result$peaks$match_status[[1]], "several_candidates")
  control <- result$links[result$links$ion_id == "N1", ]
  expect_identical(control$decision, rep("no_ion_apex", 2))

  saturated <- x
  saturated$scans$.saturated[[31]] <- c(TRUE, FALSE, FALSE)
  result <- measure_ms_match_peaks(
    saturated,
    match_ions(saturated),
    uv_peaks,
    "uv",
    max_delta = 0.02
  )
  expect_identical(result$ions$ion_status[[1]], "saturated")
  expect_identical(result$ions$match_status[[1]], "not_compared")
  expect_identical(result$peaks$match_status[[1]], "no_ion")
})

test_that("the time limit is inclusive after removing the offset", {
  x <- match_fixture()
  peaks <- data.frame(peak_id = 1:2, location = c(1.98, 1.97))
  result <- measure_ms_match_peaks(
    x,
    match_ions(x),
    peaks,
    "uv",
    max_delta = 0.02
  )
  expect_identical(
    result$links$decision[1:2],
    c("matched", "time_mismatch")
  )
})

test_that("a width limit separates peaks of different shape", {
  x <- match_fixture()
  ions <- match_ions(x, peak_shape = TRUE)
  width <- ions$summary$fwhm[[1]]
  peaks <- data.frame(
    peak_id = c("same", "wide", "narrow", "unknown"),
    location = 2,
    fwhm = c(width, 3 * width, width / 3, NA)
  )
  result <- measure_ms_match_peaks(
    x,
    ions,
    peaks,
    "uv",
    max_delta = 0.02,
    max_width_ratio = 1.5
  )
  expect_identical(
    result$links$decision[1:4],
    c("matched", "width_mismatch", "width_mismatch", "width_unavailable")
  )
  expect_equal(result$links$width_ratio[1:4], c(1, 3, 3, NA))
  # The width is not needed to rule out a peak at another time.
  expect_identical(result$links$decision[5:8], rep("time_mismatch", 4))
})

test_that("a detector without peaks leaves every ion unmatched", {
  x <- match_fixture()
  result <- measure_ms_match_peaks(
    x,
    match_ions(x),
    data.frame(peak_id = integer(), location = numeric()),
    "uv",
    max_delta = 0.02
  )
  expect_identical(result$ions$match_status, rep("no_peak", 3))
  expect_identical(nrow(result$links), 0L)
  expect_identical(nrow(result$peaks), 0L)
})

test_that("detected UV peaks and offsets survive a native bundle", {
  time <- seq(1.8, 2.3, by = 0.01)
  uv <- 80 *
    exp(-0.5 * ((time - 2) / 0.02)^2) +
    60 * exp(-0.5 * ((time - 2.1) / 0.02)^2)
  detected <- recipes::recipe(~., data.frame(id = "inj-1", time, uv)) |>
    recipes::update_role(id, new_role = "id") |>
    step_measure_input_long(uv, location = vars(time)) |>
    step_measure_peaks_detect(min_height = 10, min_prominence = 5) |>
    recipes::prep() |>
    recipes::bake(new_data = NULL)

  path <- file.path(withr::local_tempdir(), "run")
  write_measure_acquisition(match_fixture(), path)
  x <- read_measure_acquisition(path)
  result <- measure_ms_match_peaks(
    x,
    match_ions(x),
    detected$.peaks[[1]],
    "uv",
    max_delta = 0.02
  )
  expect_identical(result$peaks$candidate_ids, list("A", "B"))
})

test_that("unusable inputs are explained", {
  x <- match_fixture()
  ions <- match_ions(x)
  call_match <- function(x, ions, peaks = uv_peaks, detector = "uv", ...) {
    measure_ms_match_peaks(x, ions, peaks, detector, max_delta = 0.02, ...)
  }
  no_offset <- match_fixture(ms_offset = NULL)
  half <- match_fixture(uv_offset = NA)
  seconds <- match_fixture(unit = "s")
  other <- match_fixture(uv_injection = "inj-2")
  renamed <- x
  renamed$scans$scan_id <- paste0("other=", seq_len(nrow(x$scans)))

  expect_snapshot(error = TRUE, {
    call_match(no_offset, match_ions(no_offset))
    call_match(half, match_ions(half))
    call_match(seconds, match_ions(seconds))
    call_match(other, match_ions(other))
    call_match(renamed, ions)
    call_match(x, ions$summary)
    call_match(x, ions, detector = "dad")
    call_match(x, ions, detector = "ms")
    call_match(x, ions, peaks = data.frame(location = 2))
    call_match(x, ions, peaks = data.frame(peak_id = c(1, 1), location = 2:3))
    call_match(x, ions, max_width_ratio = 1.5)
    call_match(x, match_ions(x, peak_shape = TRUE), max_width_ratio = 0.5)
  })
})
