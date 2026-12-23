# ==============================================================================
# Tests for measure_separation_objectives() (#93)
# ==============================================================================

test_that("measure_separation_objectives verifies exact width conversions across baseline, fwhm, and sigma", {
  # Construct 3 Gaussian peaks with known sigma -> exact equivalent FWHM and USP baseline width
  rts <- c(3.0, 4.5, 6.2)
  sigmas <- c(0.10, 0.125, 0.15)
  wb <- 4 * sigmas
  fwhm <- 2 * sqrt(2 * log(2)) * sigmas

  obj_b <- measure_separation_objectives(
    tibble::tibble(analyte = c("A", "B", "C"), location = rts, width = wb),
    width_convention = "baseline",
    expected_analytes = c("A", "B", "C")
  )
  obj_f <- measure_separation_objectives(
    tibble::tibble(analyte = c("A", "B", "C"), location = rts, fwhm = fwhm),
    width_convention = "fwhm",
    expected_analytes = c("A", "B", "C")
  )
  obj_s <- measure_separation_objectives(
    tibble::tibble(analyte = c("A", "B", "C"), location = rts, sigma = sigmas),
    width_convention = "sigma",
    expected_analytes = c("A", "B", "C")
  )

  expect_s3_class(obj_b, "measure_separation_objectives")
  expect_true(is_measure_separation_objectives(obj_b))
  expect_false(is_measure_separation_objectives(list()))

  # All three width conventions produce identical exact USP resolution
  expected_rs <- c(
    2 * (4.5 - 3.0) / (wb[1] + wb[2]),
    2 * (6.2 - 4.5) / (wb[2] + wb[3])
  )
  expect_equal(tidy(obj_b, "pairs")$resolution, expected_rs, tolerance = 1e-12)
  expect_equal(tidy(obj_f, "pairs")$resolution, expected_rs, tolerance = 1e-12)
  expect_equal(tidy(obj_s, "pairs")$resolution, expected_rs, tolerance = 1e-12)
  expect_equal(
    summary(obj_b)$critical_resolution,
    min(expected_rs),
    tolerance = 1e-12
  )
  expect_true(summary(obj_b)$acceptance_pass)

  # Also works directly from left_base / right_base columns
  obj_lr <- measure_separation_objectives(
    tibble::tibble(
      analyte = c("A", "B", "C"),
      location = rts,
      left_base = rts - wb / 2,
      right_base = rts + wb / 2
    ),
    width_convention = "baseline",
    expected_analytes = c("A", "B", "C")
  )
  expect_equal(tidy(obj_lr, "pairs")$resolution, expected_rs, tolerance = 1e-12)
})

test_that("measure_separation_objectives preserves hierarchical priorities and resource costs separately", {
  # Slow complete well-resolved method vs fast incomplete method that drops an analyte
  grad_slow <- measure_gradient_program(
    tibble::tibble(time = c(0, 10), A = c(0.9, 0.2), B = c(0.1, 0.8)),
    flow_rate = 0.8,
    post_flush_time = 2,
    equilibration_time = 3
  )
  grad_fast <- measure_gradient_program(
    tibble::tibble(time = c(0, 4), A = c(0.5, 0.1), B = c(0.5, 0.9)),
    flow_rate = 0.8,
    post_flush_time = 2,
    equilibration_time = 3
  )

  # Complete 3-peak separation (Rs_crit = 2.0 >= 1.5) in 10 min
  p_complete <- tibble::tibble(
    analyte = c("A", "B", "C"),
    location = c(3.0, 5.0, 8.0),
    width = c(0.8, 1.2, 1.0)
  )
  # Tempting fast 4-min method that drops analyte C (count_deficit = 1 >= 0.5)
  p_fast_drop <- tibble::tibble(
    analyte = c("A", "B"),
    location = c(1.0, 3.0),
    width = c(0.4, 0.4)
  )
  # Complete 3-peak separation with poor critical resolution (Rs_crit = 1.0 < 1.5)
  p_poor_rs <- tibble::tibble(
    analyte = c("A", "B", "C"),
    location = c(3.0, 4.0, 7.0),
    width = c(1.0, 1.0, 1.0)
  )

  obj_good <- measure_separation_objectives(
    p_complete,
    expected_analytes = c("A", "B", "C"),
    method_program = grad_slow,
    min_resolution = 1.5,
    max_runtime = 15,
    runtime_reference = 20
  )
  obj_drop <- measure_separation_objectives(
    p_fast_drop,
    expected_analytes = c("A", "B", "C"),
    method_program = grad_fast,
    min_resolution = 1.5,
    max_runtime = 15,
    runtime_reference = 20
  )
  obj_poor <- measure_separation_objectives(
    p_poor_rs,
    expected_analytes = c("A", "B", "C"),
    method_program = grad_slow,
    min_resolution = 1.5,
    max_runtime = 15,
    runtime_reference = 20
  )

  s_good <- summary(obj_good)
  s_drop <- summary(obj_drop)
  s_poor <- summary(obj_poor)

  # Hierarchical order: complete+resolved (>2.0) > complete+unresolved (1..2) > dropped analyte (<1.0)
  expect_true(s_good$acceptance_pass)
  expect_gt(s_good$tier_score, 2.0)
  expect_equal(s_good$tier_1_detection, 1.0)
  expect_equal(s_good$tier_2_separation, 1.0)
  expect_equal(s_good$tier_3_runtime, 0.5, tolerance = 1e-12)

  expect_false(s_poor$acceptance_pass)
  expect_equal(s_poor$status, "fail_insufficient_resolution")
  expect_equal(s_poor$tier_1_detection, 1.0)
  expect_equal(s_poor$tier_2_separation, 1.0 / 1.5, tolerance = 1e-12)
  expect_equal(s_poor$tier_3_runtime, 0.0)

  expect_false(s_drop$acceptance_pass)
  expect_equal(s_drop$status, "fail_incomplete_detection")
  expect_lt(s_drop$tier_score, 1.0)
  expect_equal(s_drop$tier_2_separation, 0.0)
  expect_equal(s_drop$tier_3_runtime, 0.0)
  expect_gt(s_good$tier_score, s_poor$tier_score)
  expect_gt(s_poor$tier_score, s_drop$tier_score)

  # Resource costs stay distinct from gradient runtime and score
  res_good <- tidy(obj_good, "resources")
  expect_equal(res_good$gradient_runtime, 10)
  expect_equal(res_good$overhead_time, 5)
  expect_equal(res_good$total_instrument_time, 15)
  expect_equal(
    res_good$total_solvent_volume,
    grad_slow$resources$total_solvent_volume
  )
  expect_output(print(obj_good), "Resources:")
})

test_that("measure_separation_objectives never inflates resolution over unresolved, censored, or single peaks", {
  # Single peak -> critical_resolution is NA (NOT 0!)
  obj_one <- measure_separation_objectives(
    tibble::tibble(analyte = "A", location = 4.0, width = 0.5),
    n_expected = 1L
  )
  expect_true(is.na(summary(obj_one)$critical_resolution))
  expect_false(summary(obj_one)$acceptance_pass)
  expect_match(summary(obj_one)$warnings, "fewer_than_two_peaks")

  # Middle peak B is unresolved/coeluting between well-separated A (2.0) and C (8.0):
  # MUST NOT silently skip B to report huge Rs(A, C)!
  p_mid_unres <- tibble::tibble(
    analyte = c("A", "B", "C"),
    location = c(2.0, 5.0, 8.0),
    width = c(0.5, NA_real_, 0.5),
    status = c("ok", "unresolved", "ok")
  )
  obj_unres <- measure_separation_objectives(
    p_mid_unres,
    expected_analytes = c("A", "B", "C")
  )
  expect_true(is.na(summary(obj_unres)$critical_resolution))
  expect_false(summary(obj_unres)$acceptance_pass)
  expect_equal(summary(obj_unres)$status, "fail_unresolved_peaks")
  expect_equal(nrow(tidy(obj_unres, "pairs")), 2L)
  expect_true(all(tidy(obj_unres, "pairs")$pair_status == "unresolved_peak"))

  # Saturated peak invalidates its neighbor pair (both logical column and status = "saturated")
  p_sat <- tibble::tibble(
    analyte = c("A", "B"),
    location = c(3.0, 6.0),
    width = c(0.4, 0.4),
    saturated = c(FALSE, TRUE)
  )
  obj_sat <- measure_separation_objectives(p_sat, n_expected = 2L)
  expect_true(is.na(summary(obj_sat)$critical_resolution))
  expect_equal(summary(obj_sat)$n_saturated, 1L)
  expect_equal(summary(obj_sat)$status, "fail_saturated_peaks")

  p_sat_status <- tibble::tibble(
    analyte = c("A", "B"),
    location = c(3.0, 6.0),
    width = c(0.4, 0.4),
    status = c("ok", "saturated")
  )
  obj_sat_status <- measure_separation_objectives(p_sat_status, n_expected = 2L)
  expect_true(is.na(summary(obj_sat_status)$critical_resolution))
  expect_equal(summary(obj_sat_status)$n_saturated, 1L)
  expect_false(summary(obj_sat_status)$acceptance_pass)
  expect_equal(summary(obj_sat_status)$status, "fail_saturated_peaks")
  expect_equal(tidy(obj_sat_status, "pairs")$pair_status, "saturated_peak")
})

test_that("measure_separation_objectives computes target-specific separation for interior and edge targets", {
  peaks <- tibble::tibble(
    analyte = c("IMP1", "TARGET", "IMP2"),
    location = c(3.0, 5.0, 6.2),
    width = c(0.8, 0.8, 0.8)
  )
  # Left Rs(IMP1, TARGET) = 2*(5-3)/(1.6) = 2.5; Right Rs(TARGET, IMP2) = 2*(6.2-5)/(1.6) = 1.5
  obj_mid <- measure_separation_objectives(
    peaks,
    expected_analytes = c("IMP1", "TARGET", "IMP2"),
    target_analyte = "TARGET",
    min_resolution = 1.5
  )
  expect_equal(summary(obj_mid)$target_left_resolution, 2.5, tolerance = 1e-12)
  expect_equal(summary(obj_mid)$target_right_resolution, 1.5, tolerance = 1e-12)
  expect_equal(
    summary(obj_mid)$target_critical_resolution,
    1.5,
    tolerance = 1e-12
  )
  expect_true(summary(obj_mid)$acceptance_pass)

  # Target at left edge (first eluting) -> uses right neighbor cleanly
  obj_left_edge <- measure_separation_objectives(
    peaks,
    expected_analytes = c("IMP1", "TARGET", "IMP2"),
    target_analyte = "IMP1",
    min_resolution = 2.0
  )
  expect_true(is.na(summary(obj_left_edge)$target_left_resolution))
  expect_equal(
    summary(obj_left_edge)$target_right_resolution,
    2.5,
    tolerance = 1e-12
  )
  expect_equal(
    summary(obj_left_edge)$target_critical_resolution,
    2.5,
    tolerance = 1e-12
  )
  expect_true(summary(obj_left_edge)$acceptance_pass)

  # Target not detected -> fails explicitly
  obj_missing_target <- measure_separation_objectives(
    peaks,
    target_analyte = "ABSENT"
  )
  expect_false(summary(obj_missing_target)$acceptance_pass)
  expect_equal(summary(obj_missing_target)$status, "fail_target_not_detected")
})

test_that("measure_separation_objectives prioritizes convention-specific width columns over generic width", {
  sigmas <- c(0.10, 0.15)
  wb <- 4 * sigmas
  fwhm <- 2 * sqrt(2 * log(2)) * sigmas
  # Table contains baseline `width`, `fwhm`, AND `sigma` simultaneously
  multi_col_peaks <- tibble::tibble(
    analyte = c("A", "B"),
    location = c(3.0, 5.0),
    width = wb,
    fwhm = fwhm,
    sigma = sigmas
  )
  expected_rs <- 2 * (5.0 - 3.0) / (wb[1] + wb[2])

  obj_b <- measure_separation_objectives(
    multi_col_peaks,
    width_convention = "baseline"
  )
  obj_f <- measure_separation_objectives(
    multi_col_peaks,
    width_convention = "fwhm"
  )
  obj_s <- measure_separation_objectives(
    multi_col_peaks,
    width_convention = "sigma"
  )
  expect_equal(
    summary(obj_b)$critical_resolution,
    expected_rs,
    tolerance = 1e-12
  )
  expect_equal(
    summary(obj_f)$critical_resolution,
    expected_rs,
    tolerance = 1e-12
  )
  expect_equal(
    summary(obj_s)$critical_resolution,
    expected_rs,
    tolerance = 1e-12
  )

  # Baseline convention fills NA entries in `width` from left_base/right_base
  partial_peaks <- tibble::tibble(
    analyte = c("A", "B"),
    location = c(3.0, 5.0),
    width = c(wb[1], NA_real_),
    left_base = c(3.0 - wb[1] / 2, 5.0 - wb[2] / 2),
    right_base = c(3.0 + wb[1] / 2, 5.0 + wb[2] / 2)
  )
  obj_part <- measure_separation_objectives(
    partial_peaks,
    width_convention = "baseline"
  )
  expect_equal(
    summary(obj_part)$critical_resolution,
    expected_rs,
    tolerance = 1e-12
  )
})

test_that("require_complete validates the analyte universe before scoring separation", {
  # Input order does not define elution order when the declared analyte order
  # differs from the observed rows.
  complete <- measure_separation_objectives(
    tibble::tibble(
      analyte = c("B", "A", "C"),
      location = c(5, 3, 7),
      width = c(0.5, 0.5, 0.5)
    ),
    expected_analytes = c("A", "B", "C"),
    target_analyte = "B",
    require_complete = TRUE
  )
  expect_true(summary(complete)$acceptance_pass)
  expect_equal(tidy(complete, "pairs")$analyte_1, c("A", "B"))
  expect_equal(summary(complete)$target_left_resolution, 4)
  expect_equal(summary(complete)$target_right_resolution, 4)
  expect_true(complete$method$require_complete)

  missing_middle <- measure_separation_objectives(
    tibble::tibble(
      analyte = c("A", "C"),
      location = c(3, 7),
      width = c(0.5, 0.5)
    ),
    expected_analytes = c("A", "B", "C"),
    target_analyte = "B",
    require_complete = TRUE
  )
  expect_equal(nrow(tidy(missing_middle, "pairs")), 0L)
  expect_true(is.na(summary(missing_middle)$critical_resolution))
  expect_true(is.na(summary(missing_middle)$resolved_fraction))
  expect_true(is.na(summary(missing_middle)$target_critical_resolution))
  expect_equal(summary(missing_middle)$tier_2_separation, 0)
  expect_equal(summary(missing_middle)$tier_3_runtime, 0)
  expect_false(summary(missing_middle)$acceptance_pass)
  expect_match(
    summary(missing_middle)$warnings,
    "resolution_withheld_require_complete"
  )
  expect_equal(missing_middle$method$missing_analytes, "B")

  bad_width <- measure_separation_objectives(
    tibble::tibble(
      analyte = c("A", "B"),
      location = c(3, 5),
      width = c(0.5, NA_real_)
    ),
    expected_analytes = c("A", "B"),
    require_complete = TRUE
  )
  expect_equal(nrow(tidy(bad_width, "pairs")), 0L)
  expect_false(summary(bad_width)$acceptance_pass)
  expect_false(bad_width$peaks$valid_for_resolution[[2]])

  censored <- tibble::tibble(
    analyte = c("A", "B"),
    location = c(3, 5),
    width = c(0.5, 0.5),
    status = c("ok", "censored_peak")
  )
  strict_censored <- measure_separation_objectives(
    censored,
    expected_analytes = c("A", "B"),
    require_complete = TRUE
  )
  legacy_censored <- measure_separation_objectives(
    censored,
    expected_analytes = c("A", "B")
  )
  expect_equal(nrow(tidy(strict_censored, "pairs")), 0L)
  expect_equal(nrow(tidy(legacy_censored, "pairs")), 1L)

  expect_error(
    measure_separation_objectives(
      censored,
      require_complete = TRUE
    ),
    "expected_analytes"
  )
  expect_error(
    measure_separation_objectives(
      tibble::tibble(
        analyte = c("A", "A"),
        location = c(3, 5),
        width = c(0.5, 0.5)
      ),
      expected_analytes = c("A", "B"),
      require_complete = TRUE
    ),
    "duplicate"
  )
  expect_error(
    measure_separation_objectives(
      censored,
      expected_analytes = c("A", "B"),
      require_complete = 1
    ),
    "TRUE.*FALSE"
  )
})

test_that("missing neighbors cannot be waived with a count tolerance", {
  score <- function(peaks, strict = TRUE) {
    measure_separation_objectives(
      peaks,
      expected_analytes = c("A", "B", "C"),
      target_analyte = "A",
      max_count_deficit = 2,
      require_complete = strict
    )
  }
  peaks <- data.frame(analyte = c("A", "C"), location = c(1, 3), width = 0.5)
  expect_true(score(peaks, strict = FALSE)$summary$acceptance_pass)
  incomplete <- score(peaks)
  expect_equal(incomplete$summary$n_detected, 2)
  expect_false(incomplete$summary$acceptance_pass)
  expect_identical(incomplete$summary$target_right_resolution, NA_real_)
  expect_identical(incomplete$summary$critical_resolution, NA_real_)
  expect_error(score(transform(peaks, analyte = c("A", "extra"))), "undeclared")
  expect_error(score(transform(peaks, analyte = c("A", NA))), "name an analyte")
})

test_that("only the reported method controls resource acceptance", {
  peaks <- data.frame(location = c(1, 3), width = 0.5)
  gradient <- data.frame(time = c(0, 4), A = c(1, 0), B = c(0, 1))
  plan <- measure_gradient_program(gradient, method_id = "planned")
  reported <- measure_gradient_program(
    gradient,
    post_flush_time = 2,
    post_flush_flow = 0.5,
    method_id = "reported"
  )
  space <- measure_method_space(
    list(A = c(0, 1), B = c(0, 1)),
    c(3, 5),
    c(3, 5),
    max_instrument_time = 5,
    max_solvent_volume = 4.5
  )
  assess <- function(program, intended, limits = space) {
    measure_separation_objectives(
      peaks,
      method_program = program,
      intended_program = intended,
      method_space = limits,
      runtime_reference = 8
    )
  }
  review <- assess(reported, plan)
  expect_identical(review$method$program, reported)
  expect_identical(review$method$intended_program, plan)
  expect_identical(review$method$space, space)
  expect_identical(review$summary$status, "fail_method_infeasible")
  expect_false(review$summary$acceptance_pass)
  expect_false(review$summary$method_feasible)
  expect_equal(review$feasibility$n_violations, 2)
  expect_identical(review$resources$volume_unit, "mL")
  comparison <- tidy(review, "comparison")
  expect_equal(comparison$difference, c(0, 2, 2, 1))
  expect_identical(comparison$unit, c("min", "min", "min", "mL"))
  reversed <- assess(plan, reported)
  expect_equal(reversed$comparison$difference, -comparison$difference)
  expect_true(reversed$summary$acceptance_pass)
  expect_identical(review$summary$tier_score, reversed$summary$tier_score)
  unchecked <- assess(reported, NULL, NULL)
  expect_true(unchecked$summary$acceptance_pass)
  expect_identical(unchecked$summary$method_feasible, NA)
  expect_null(unchecked$comparison)
  expect_null(unchecked$feasibility)
})

test_that("comparing resources requires compatible reported evidence", {
  gradient <- data.frame(time = 0:1, A = 1)
  peaks <- data.frame(location = c(0, 1), width = 0.2)
  plan <- measure_gradient_program(gradient)
  different <- measure_gradient_program(gradient, flow_unit = "uL/min")
  expect_snapshot(
    error = TRUE,
    measure_separation_objectives(peaks, intended_program = plan)
  )
  expect_snapshot(
    error = TRUE,
    measure_separation_objectives(
      peaks,
      method_program = different,
      intended_program = plan
    )
  )
  peaks$location[2] <- 2
  expect_snapshot(
    error = TRUE,
    measure_separation_objectives(peaks, method_program = plan)
  )
})

# Two targets 2 minutes apart with a FWHM of 0.1 minutes each.
unassigned_panel <- function(..., .n = 2L) {
  measure_separation_objectives(
    tibble::tibble(
      peak_id = c("f2", "f4")[seq_len(.n)],
      analyte = c("A", "B")[seq_len(.n)],
      location = c(1, 3)[seq_len(.n)],
      fwhm = 0.1
    ),
    width_convention = "fwhm",
    expected_analytes = c("A", "B"),
    require_complete = TRUE,
    ...
  )
}
unnamed <- function(location, fwhm = 0.1) {
  tibble::tibble(
    peak_id = paste0("u", seq_along(location)),
    location = location,
    fwhm = fwhm
  )
}

test_that("a close unassigned peak is reported without changing the panel", {
  base <- unassigned_panel()
  result <- unassigned_panel(unassigned = unnamed(c(0.9, 5)))
  expect_equal(result$summary$n_unassigned, 2L)
  expect_equal(
    result$summary$unassigned_resolution,
    sqrt(2 * log(2)) * 0.1 / 0.2
  )
  expect_equal(result$summary$unassigned_pair, "u1|f2")
  expect_equal(
    result$summary$warnings,
    "unassigned_neighbor_below_min_resolution"
  )
  expect_true(result$summary$acceptance_pass)

  evidence <- c("n_unassigned", "unassigned_resolution", "unassigned_pair")
  shared <- setdiff(names(base$summary), c(evidence, "warnings"))
  expect_equal(result$summary[shared], base$summary[shared])
  expect_equal(result$pairs, base$pairs)
  expect_equal(result$peaks, base$peaks)

  pairs <- tidy(result, "unassigned_pairs")
  expect_equal(pairs$peak_1, c("u1", "f4"))
  expect_equal(pairs$peak_2, c("f2", "u2"))
  expect_equal(pairs$resolved, c(FALSE, TRUE))
  expect_output(print(result), "Unassigned peaks: 2 .*u1\\|f2, reported only")
})

test_that("unexamined and undetected unassigned peaks stay distinct", {
  unexamined <- unassigned_panel()
  none <- unassigned_panel(unassigned = data.frame(), require_unassigned = TRUE)
  expect_identical(unexamined$summary$n_unassigned, NA_integer_)
  expect_null(tidy(unexamined, "unassigned_pairs"))
  expect_no_match(capture.output(print(unexamined)), "Unassigned")

  expect_identical(none$summary$n_unassigned, 0L)
  expect_identical(none$summary$unassigned_resolution, NA_real_)
  expect_equal(nrow(tidy(none, "unassigned_pairs")), 0L)
  expect_true(none$summary$acceptance_pass)
})

test_that("requiring unassigned separation changes acceptance only", {
  close <- unassigned_panel(
    unassigned = unnamed(0.9),
    require_unassigned = TRUE
  )
  expect_false(close$summary$acceptance_pass)
  expect_equal(close$summary$status, "fail_unassigned_neighbor")
  expect_equal(
    close$summary$tier_score,
    unassigned_panel()$summary$tier_score
  )

  # The threshold is inclusive, as it is for the panel.
  limit <- 1.5 * 0.2 / sqrt(2 * log(2))
  distant <- unassigned_panel(
    unassigned = unnamed(1 - limit * (1 + 1e-9)),
    require_unassigned = TRUE
  )
  expect_true(distant$summary$acceptance_pass)
  expect_equal(distant$summary$unassigned_resolution, 1.5)
})

test_that("only pairs that include an expected analyte are compared", {
  # u1 and u2 overlap each other far from either target. u3 sits between
  # the targets and is compared with both.
  result <- unassigned_panel(
    unassigned = unnamed(c(0.30, 0.31, 2)),
    require_unassigned = TRUE
  )
  pairs <- tidy(result, "unassigned_pairs")
  expect_equal(pairs$peak_1, c("u2", "f2", "u3"))
  expect_equal(pairs$peak_2, c("f2", "u3", "f4"))
  expect_true(result$summary$acceptance_pass)
  expect_equal(
    result$summary$critical_resolution,
    unassigned_panel()$summary$critical_resolution
  )

  coeluting <- unassigned_panel(unassigned = unnamed(3))
  expect_equal(coeluting$summary$unassigned_resolution, 0)
})

test_that("an unmeasurable neighbor is unknown unless another is too close", {
  unknown <- unassigned_panel(
    unassigned = unnamed(c(0.5, 5), fwhm = c(NA, 0.1)),
    require_unassigned = TRUE
  )
  expect_identical(unknown$summary$unassigned_resolution, NA_real_)
  expect_equal(unknown$summary$unassigned_pair, "u1|f2")
  expect_equal(unknown$summary$status, "fail_undefined_resolution")
  expect_equal(
    unknown$summary$warnings,
    "unassigned_neighbor_resolution_unknown"
  )

  short <- unassigned_panel(
    unassigned = unnamed(c(0.5, 3.1), fwhm = c(NA, 0.1)),
    require_unassigned = TRUE
  )
  expect_equal(short$summary$unassigned_pair, "f4|u2")
  expect_equal(short$summary$status, "fail_unassigned_neighbor")
  expect_match(short$summary$warnings, "below_min_resolution")
  expect_match(short$summary$warnings, "resolution_unknown")
})

test_that("a neighbor with an unusable width is unknown, not separated", {
  for (status in c("censored", "censored_peak", "unresolved", "saturated")) {
    neighbor <- unnamed(2)
    neighbor$status <- status
    result <- unassigned_panel(
      unassigned = neighbor,
      require_unassigned = TRUE
    )
    # The neighbor keeps its place, so the targets on either side are not
    # compared across it.
    pairs <- tidy(result, "unassigned_pairs")
    expect_equal(pairs$peak_1, c("f2", "u1"))
    expect_equal(pairs$peak_2, c("u1", "f4"))
    expect_true(all(is.na(pairs$resolution)))
    expect_identical(result$summary$unassigned_resolution, NA_real_)
    expect_equal(result$summary$status, "fail_undefined_resolution")
    expect_false(result$summary$acceptance_pass)
  }
})

test_that("an incomplete panel withholds unassigned comparisons", {
  result <- unassigned_panel(.n = 1L, unassigned = unnamed(0.9))
  expect_equal(result$summary$n_unassigned, 1L)
  expect_identical(result$summary$unassigned_resolution, NA_real_)
  expect_equal(nrow(tidy(result, "unassigned_pairs")), 0L)
  expect_equal(
    result$summary$warnings,
    "resolution_withheld_require_complete"
  )
})

test_that("unassigned peaks are validated before scoring", {
  expect_snapshot(error = TRUE, {
    measure_separation_objectives(
      unnamed(1),
      width_convention = "fwhm",
      unassigned = unnamed(2)
    )
    unassigned_panel(require_unassigned = TRUE)
    unassigned_panel(unassigned = data.frame(location = 2))
    unassigned_panel(unassigned = data.frame(rt = 2, fwhm = 0.1))
    unassigned_panel(unassigned = unnamed(NA_real_))
    unassigned_panel(unassigned = dplyr::mutate(unnamed(2), analyte = "C"))
    unassigned_panel(unassigned = dplyr::mutate(unnamed(2), peak_id = "f2"))
    unassigned_panel(
      unassigned = unnamed(9),
      method_program = measure_gradient_program(
        data.frame(time = c(0, 5), A = c(1, 0), B = c(0, 1), flow_rate = 1)
      )
    )
  })
})
