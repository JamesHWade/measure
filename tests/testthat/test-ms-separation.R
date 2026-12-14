.separation_panel <- data.frame(
  candidate_id = c("early", "late"),
  ion_id = c("a", "b"),
  mz = c(100, 101),
  time_min = c(0, 4),
  time_max = c(4, 8)
)

.separation_run <- function(
  early = c(0, 5, 10, 5, 0, 0, 0, 0, 0),
  late = c(0, 0, 0, 0, 0, 6, 12, 6, 0),
  saturated = FALSE,
  unit = "s"
) {
  record <- measure_record(
    samples = data.frame(sample_id = "sample"),
    injections = data.frame(injection_id = "inj", sample_id = "sample"),
    channels = data.frame(channel_id = "ms"),
    sources = data.frame(source_id = "raw", source_sha256 = strrep("a", 64))
  )
  measure_acquisition(
    record,
    streams = data.frame(
      stream_id = "ms1",
      injection_id = "inj",
      channel_id = "ms",
      source_id = "raw",
      kind = "ms",
      time_unit = unit,
      mz_unit = "m/z",
      value_unit = "counts",
      value_name = "intensity"
    ),
    scans = tibble::tibble(
      scan_id = paste0("s", 1:9),
      stream_id = "ms1",
      scan_index = 1:9,
      scan_status = "acquired",
      retention_time = 0:8,
      polarity = "positive",
      ms_level = 1L,
      spectrum_type = "centroid",
      .measures = Map(
        \(a, b) new_measure_tbl(c(100, 101), c(a, b)),
        early,
        late
      ),
      .saturated = rep(list(c(FALSE, saturated)), 9)
    )
  )
}

.separation_review <- function(
  run = .separation_run(),
  targets = .separation_panel,
  min_resolution = 1,
  ...
) {
  measure_ms_separation(
    run,
    "ms1",
    "positive",
    targets,
    tolerance = 10,
    tolerance_unit = "ppm",
    min_resolution = min_resolution,
    ...
  )
}

test_that("resolution uses actual widths, order and trace provenance", {
  result <- .separation_review(targets = .separation_panel[2:1, ])
  expect_s3_class(result, "measure_separation_objectives")
  expect_true(summary(result)$acceptance_pass)
  expect_equal(result$summary$critical_resolution, sqrt(2 * log(2)))
  expect_identical(result$peaks$target_row, 2:1)
  expect_identical(result$peaks$apex_scan_id, c("s3", "s7"))
  expect_identical(result$peaks$width, c(2, 2))
  expect_identical(result$pairs$peak_1, "early")
  expect_identical(result$pairs$peak_2, "late")
  expect_identical(result$method$source_sha256, strrep("a", 64))
  expect_identical(result$method$time_unit, "s")
  expect_identical(result$method$width_convention, "fwhm")
  expect_true(is.na(result$resources$total_solvent_volume))
  expect_true(is.na(result$resources$gradient_runtime))
  expect_false(result$summary$saturation_unknown)
  links <- result$evidence$summary$point_links[[result$peaks$target_row[1]]]
  expect_identical(links$scan_id, paste0("s", 1:5))
  expect_equal(links$.point_indices[[3]], 1L)
  expect_identical(
    result$evidence$processing$targets$trace_processing[[1]]$injection_id,
    "inj"
  )
  threshold <- result$summary$critical_resolution
  expect_true(
    .separation_review(min_resolution = threshold)$summary$acceptance_pass
  )
  expect_false(
    .separation_review(
      min_resolution = threshold + 1e-6
    )$summary$acceptance_pass
  )
})

test_that("an ion in two disjoint windows can describe two different peaks", {
  run <- .separation_run(early = c(0, 5, 10, 5, 0, 6, 12, 6, 0))
  panel <- transform(.separation_panel, mz = 100, ion_id = "same-ion")
  result <- .separation_review(run, panel)

  expect_true(result$summary$acceptance_pass)
  expect_equal(result$peaks$apex_scan_id, c("s3", "s7"))
  expect_equal(result$evidence$summary$sampled_time_start, c(0, 4))
  expect_equal(result$evidence$summary$sampled_time_end, c(4, 8))
  expect_true(all(
    lengths(result$evidence$summary$competing_candidate_ids) == 0
  ))
})

test_that("distinct coeluting traces and reused points have different outcomes", {
  both <- .separation_panel
  both$time_min <- 0
  both$time_max <- 4
  run <- .separation_run(late = c(0, 1, 8, 1, 0, 0, 0, 0, 0))
  same_time <- .separation_review(run, both)
  expect_identical(same_time$summary$critical_resolution, 0)
  expect_identical(same_time$summary$status, "fail_insufficient_resolution")
  expect_false(same_time$summary$acceptance_pass)

  both$mz <- 100
  reused <- .separation_review(run, both)
  expect_identical(reused$peaks$extraction_status, rep("ambiguous", 2))
  expect_identical(reused$summary$critical_resolution, NA_real_)
  expect_false(reused$summary$acceptance_pass)
  expect_true(all(is.finite(reused$peaks$width)))
})

test_that("missing required signal blocks even a well-separated surviving pair", {
  panel <- rbind(
    .separation_panel,
    data.frame(
      candidate_id = "missing",
      ion_id = "c",
      mz = 125,
      time_min = 1,
      time_max = 7
    )
  )
  result <- .separation_review(targets = panel)
  expect_identical(result$method$missing_analytes, "missing")
  expect_identical(result$summary$critical_resolution, NA_real_)
  expect_identical(result$summary$n_detected, 2L)
  expect_equal(nrow(result$pairs), 0L)
  expect_equal(result$summary$tier_2_separation, 0)
  expect_false(result$summary$acceptance_pass)
  expect_equal(result$peaks$extraction_status[3], "no_evidence")
})

test_that("saturation, weak peaks, ties and multiple peaks cannot earn a pass", {
  sat <- .separation_review(.separation_run(saturated = TRUE))
  expect_equal(sat$summary$n_saturated, 1L)
  expect_equal(sat$summary$status, "fail_saturated_peaks")
  unknown <- .separation_review(.separation_run(saturated = NA))
  expect_true(unknown$summary$saturation_unknown)
  expect_true(unknown$summary$acceptance_pass)
  expect_true(.separation_review(min_prominence = 10)$summary$acceptance_pass)
  weak <- .separation_review(min_prominence = 10.01)
  expect_identical(weak$peaks$status[1], "not_detected")
  expect_identical(weak$peaks$extraction_status[1], "detected")
  split <- .separation_review(.separation_run(
    early = c(0, 7, 2, 10, rep(0, 5))
  ))
  expect_identical(split$peaks$shape_status[1], "multiple_peaks")
  tied <- .separation_review(.separation_run(early = c(0, 7, 7, rep(0, 6))))
  expect_true("tie" %in% tied$peaks$extraction_status)
  for (result in list(sat, weak, split, tied)) {
    expect_false(result$summary$acceptance_pass)
    expect_identical(result$summary$critical_resolution, NA_real_)
  }
})

test_that("runtime and solvent costs stay separate from measured separation", {
  program <- measure_gradient_program(
    data.frame(time = c(0, 10), A = c(0.8, 0.2), B = c(0.2, 0.8)),
    time_unit = "s",
    flow_rate = 0.6,
    flow_unit = "mL/min",
    post_flush_time = 2,
    method_revision = "run-2"
  )
  result <- .separation_review(
    method_program = program,
    max_runtime = 9,
    runtime_reference = 20
  )
  expect_equal(result$resources$total_instrument_time, 12)
  expect_equal(result$resources$total_solvent_volume, 0.12)
  expect_identical(result$method$method_revision, "run-2")
  expect_identical(result$method$program, program)
  expect_false(result$summary$acceptance_pass)
  expect_identical(result$summary$status, "fail_runtime_exceeded")
  expect_equal(result$summary$tier_score, 2.5)
  expect_error(.separation_review(max_runtime = 9), "method_program")
  short <- measure_gradient_program(
    data.frame(time = c(0, 1), A = 1),
    time_unit = "s",
    post_flush_time = 10
  )
  expect_error(
    .separation_review(
      method_program = short,
      max_runtime = 2,
      runtime_reference = 10
    ),
    "analytical runtime"
  )
  expect_error(
    .separation_review(.separation_run(unit = "min"), method_program = program),
    "mismatch"
  )
})

test_that("separation requires explicit candidates, windows, units and cutoffs", {
  panel <- .separation_panel
  expect_error(.separation_review(targets = panel[1, ]), "two rows")
  expect_error(
    .separation_review(targets = transform(panel, candidate_id = "x")),
    "candidate_id"
  )
  expect_error(.separation_review(targets = panel[-4]), "time_min")
  expect_error(
    .separation_review(targets = transform(panel, time_max = 0)),
    "time_min"
  )
  expect_error(
    .separation_review(.separation_run(unit = NA_character_)),
    "time unit"
  )
  expect_error(.separation_review(min_prominence = -1), "min_prominence")
  expect_error(.separation_review(min_resolution = 0), "min_resolution")
})

test_that("MS1 evidence survives a failed occupancy limit", {
  gradient <- data.frame(time = c(0, 10), A = c(0.8, 0.2), B = c(0.2, 0.8))
  plan <- measure_gradient_program(gradient, time_unit = "s")
  program <- measure_gradient_program(
    gradient,
    time_unit = "s",
    post_flush_time = 2
  )
  space <- measure_method_space(
    list(A = c(0, 1), B = c(0, 1)),
    c(5, 10),
    c(5, 10),
    time_unit = "s",
    max_instrument_time = 11
  )
  review <- .separation_review(
    method_program = program,
    intended_program = plan,
    method_space = space
  )
  expect_identical(review$summary$status, "fail_method_infeasible")
  expect_identical(review$peaks$apex_scan_id, c("s3", "s7"))
  expect_identical(review$evidence, .separation_review()$evidence)
  expect_equal(review$comparison$difference, c(0, 2, 2, 2 / 60))
})
