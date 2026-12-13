test_that("coherent ion panels track a swap, intensity change and missing feature", {
  record <- measure_record(
    samples = tibble::tibble(sample_id = "mixture"),
    injections = tibble::tibble(
      injection_id = c("A", "B"),
      sample_id = "mixture"
    ),
    channels = tibble::tibble(channel_id = "ms")
  )
  panel <- data.frame(
    candidate_id = "unknown",
    ion_id = c("anchor", "a", "b", "c"),
    mz = c(100, 110, 120, 130)
  )
  make_run <- function(id, companions, multiplier) {
    scans <- lapply(1:13, function(i) {
      signal <- numeric(4)
      # Triangles at t = 3, 7 and 11, with 2:1 companion-to-anchor intensity.
      for (j in seq_along(companions)) {
        height <- multiplier * max(0, 2 - abs(i - (4 * j - 1)))
        if (height > 0) {
          signal[c(1, companions[j])] <- c(height, 2 * height)
        }
      }
      new_measure_tbl(panel$mz, signal)
    })
    measure_acquisition(
      record,
      streams = tibble::tibble(
        stream_id = id,
        injection_id = id,
        channel_id = "ms",
        kind = "ms",
        time_unit = "s",
        mz_unit = "m/z"
      ),
      scans = tibble::tibble(
        scan_id = paste0(id, 1:13),
        stream_id = id,
        scan_index = 1:13,
        scan_status = "acquired",
        retention_time = 1:13,
        polarity = "positive",
        ms_level = 1L,
        spectrum_type = "centroid",
        .measures = scans
      )
    )
  }
  runs <- list(A = make_run("A", c(2, 3, 4), 1), B = make_run("B", c(3, 2), 10))
  extract <- function(id, start) {
    measure_ms_coherence(
      runs[[id]],
      id,
      "positive",
      panel,
      c(start, start + 4),
      anchor = "anchor",
      tolerance = 0.01,
      tolerance_unit = "mz",
      min_cosine = 0.95,
      max_apex_delta = 0
    )
  }
  windows <- expand.grid(
    start = c(1, 5, 9),
    id = names(runs),
    stringsAsFactors = FALSE
  )
  reviews <- Map(extract, windows$id, windows$start)
  expect_identical(reviews[[6]]$summary$status, rep("no_evidence", 4L))
  expect_equal(nrow(reviews[[6]]$spectrum), 0L)
  expect_equal(reviews[[1]]$spectrum$mz, c(100, 110))
  expect_equal(reviews[[5]]$spectrum$intensity, c(20, 40))
  obs <- lapply(seq_along(reviews), function(i) {
    review <- reviews[[i]]
    if (nrow(review$spectrum) == 0L) {
      return(NULL)
    }
    peak <- review$summary[review$summary$decision == "anchor", ]
    tibble::tibble(
      run_id = windows$id[i],
      feature_id = paste0("window-", windows$start[i]),
      record_level = "ion_feature",
      polarity = "positive",
      location = peak$apex_time,
      width = peak$fwhm,
      area = peak$area,
      ms_spectrum = list(review$spectrum)
    )
  })
  tracks <- measure_correspondence(
    dplyr::bind_rows(obs),
    rt_weight = 0,
    ms_weight = 1,
    mz_tol = 0.01,
    min_ms_cosine = 0.95,
    assignment_revision = "panel-v1"
  )
  assignment <- tracks$assignments
  expect_identical(
    assignment$assignment_status,
    c("matched", "matched", "singleton", "matched", "matched")
  )
  expect_identical(assignment$track_id[1:2], assignment$track_id[5:4])
  expect_equal(length(unique(assignment$track_id)), 3L)
  expect_equal(assignment$area[5], 10 * assignment$area[1])
  missing <- tracks$matrix[tracks$matrix$detection_status == "missing", ]
  expect_identical(missing$run_id, "B")
  expect_identical(missing$track_id, assignment$track_id[3])
  expect_identical(missing$area, NA_real_)
  expect_equal(sort(tracks$edges$ms_cosine), c(rep(0.2, 4), 1, 1))
})
