.coherence_panel <- tibble::tibble(
  candidate_id = c("compound", "compound", "background"),
  ion_id = c("A1", "A2", "B1"),
  mz = c(100, 101, 120)
)

.coherence_review <- function(
  companion = c(1, 4, 1, 1, 1),
  reference = c(1, 5, 2, 1, 1),
  targets = .coherence_panel,
  saturation = FALSE,
  anchor = "A1",
  max_apex_delta = 0,
  min_cosine = 0.95,
  min_prominence = 0
) {
  record <- measure_record(
    samples = tibble::tibble(sample_id = "s"),
    injections = tibble::tibble(injection_id = "i", sample_id = "s"),
    channels = tibble::tibble(channel_id = "ms")
  )
  spectra <- Map(
    function(a, b) {
      new_measure_tbl(c(100, 101, 120), c(a, b, 3))
    },
    reference,
    companion
  )
  x <- measure_acquisition(
    record,
    streams = tibble::tibble(
      stream_id = "ms1",
      injection_id = "i",
      channel_id = "ms",
      kind = "ms",
      time_unit = "s",
      mz_unit = "m/z"
    ),
    scans = tibble::tibble(
      scan_id = paste0("scan-", 1:5),
      stream_id = "ms1",
      scan_index = 1:5,
      scan_status = "acquired",
      retention_time = 1:5,
      polarity = "positive",
      ms_level = 1L,
      spectrum_type = "centroid",
      .measures = spectra,
      .saturated = rep(list(c(FALSE, saturation, FALSE)), 5)
    )
  )
  measure_ms_coherence(
    x,
    "ms1",
    "positive",
    targets,
    c(1, 5),
    anchor = anchor,
    tolerance = 0.1,
    tolerance_unit = "mz",
    max_apex_delta = max_apex_delta,
    min_cosine = min_cosine,
    min_prominence = min_prominence
  )
}

test_that("coherence retains both the original scan and the reduced spectrum", {
  result <- .coherence_review(saturation = NA)
  expect_identical(result$summary$decision, c("anchor", "included", "tie"))
  expect_identical(result$summary$included, c(TRUE, TRUE, FALSE))
  expect_identical(result$summary$saturation_unknown, c(FALSE, TRUE, FALSE))
  expect_equal(result$summary$apex_delta[1:2], c(0, 0))
  expect_equal(result$summary$cosine[1:2], c(1, 4 / sqrt(17)))
  expect_identical(result$apex_scan$scan_id, "scan-2")
  expect_equal(result$apex_scan$.measures[[1]]$value, c(5, 4, 3))
  expect_identical(result$spectrum$ion_id, c("A1", "A2"))
  expect_equal(result$spectrum$mz, c(100, 101))
  expect_equal(result$spectrum$intensity, c(5, 4))
  expect_length(result$traces, 3L)
  expect_identical(result$processing$target_analysis$time_unit, "s")
  expect_identical(result$processing$identity_claim, "none")
})

test_that("the retained intensity is measured at the anchor time", {
  shifted <- c(1, 3, 5, 1, 1)
  result <- .coherence_review(
    shifted,
    max_apex_delta = 1,
    min_cosine = 0,
    min_prominence = 4
  )
  expect_equal(result$summary$apex_delta[2], 1)
  expect_equal(result$summary$height[2], 5)
  expect_equal(result$spectrum$intensity, c(5, 3))
  expect_identical(
    .coherence_review(shifted)$summary$decision[2],
    "apex_mismatch"
  )
  absent <- .coherence_review(
    c(0, 0, 5, 0, 0),
    max_apex_delta = 1,
    min_cosine = 0
  )
  expect_identical(absent$summary$decision[2], "no_anchor_signal")
})

test_that("shape, prominence, missingness and saturation remain distinct", {
  shape <- .coherence_review(c(1, 5, 4.9, 1, 1))
  expect_identical(shape$summary$decision[2], "shape_mismatch")
  weak <- .coherence_review(min_prominence = 4)
  expect_identical(weak$summary$decision[2], "low_prominence")
  multiple <- .coherence_review(c(1, 5, 1, 4.9, 1))
  expect_identical(multiple$summary$decision[2], "multiple_peaks")
  expect_equal(multiple$summary$apex_delta[2], 0)
  expect_identical(multiple$summary$cosine[2], NA_real_)
  missing <- .coherence_review(c(1, NA, 1, 1, 1))
  expect_identical(missing$summary$decision[2], "missing")
  saturated <- .coherence_review(saturation = TRUE)
  expect_identical(saturated$summary$decision[2], "saturated")
})

test_that("failed anchors and reused centroids cannot populate a spectrum", {
  flat <- .coherence_review(reference = rep(3, 5))
  expect_identical(flat$summary$decision, c("tie", "anchor_unavailable", "tie"))
  expect_equal(nrow(flat$spectrum), 0L)
  expect_equal(nrow(flat$apex_scan), 0L)
  panel <- .coherence_panel[1:2, ]
  panel$mz[2] <- 100.05
  shared <- .coherence_review(targets = panel)
  expect_identical(shared$summary$decision, rep("shared_points", 2))
  expect_equal(nrow(shared$spectrum), 0L)
  panel$candidate_id[2] <- "competitor"
  ambiguous <- .coherence_review(targets = panel)
  expect_identical(ambiguous$summary$decision, rep("ambiguous", 2))
  expect_equal(nrow(ambiguous$spectrum), 0L)
})

test_that("coherence validates panel, thresholds and output labels", {
  duplicate <- .coherence_panel
  duplicate$ion_id[3] <- "A1"
  conflict <- .coherence_panel
  conflict$decision <- "label"
  expect_snapshot(error = TRUE, .coherence_review(anchor = "missing"))
  expect_snapshot(error = TRUE, .coherence_review(targets = duplicate))
  expect_snapshot(error = TRUE, .coherence_review(targets = conflict))
  expect_snapshot(error = TRUE, .coherence_review(max_apex_delta = -1))
  expect_snapshot(error = TRUE, .coherence_review(min_cosine = 2))
  expect_snapshot(error = TRUE, .coherence_review(min_prominence = Inf))
})
