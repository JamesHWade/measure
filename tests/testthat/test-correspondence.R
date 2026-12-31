# ==============================================================================
# Tests for measure_correspondence() and measure_correspondence_revise() (#98)
# ==============================================================================

test_that("measure_correspondence resolves elution-order swap, missing peak, and large area changes", {
  s_a <- c(0.05, 0.95, 0.30, 0.05, 0.02)
  s_b <- c(0.05, 0.15, 0.92, 0.45, 0.10)
  s_c <- c(0.88, 0.25, 0.05, 0.02, 0.01)

  # Run 2 swaps elution order of A and B, drops C, and scales A's area 10x
  obs <- tibble::tibble(
    run_id = c("R1", "R1", "R1", "R2", "R2"),
    feature_id = c("F1", "F2", "F3", "F1", "F2"),
    location = c(4.0, 5.2, 7.0, 4.1, 5.3),
    area = c(100, 200, 150, 210, 1000),
    uv_spectrum = list(s_a, s_b, s_c, s_b, s_a)
  )

  corr <- measure_correspondence(
    obs,
    rt_sigma = 1.5,
    rt_weight = 0.5,
    uv_weight = 3.0,
    min_uv_cosine = 0.95,
    min_similarity = 0.70,
    assignment_revision = "corr-swap-v1"
  )

  expect_s3_class(corr, "measure_correspondence")
  expect_true(is_measure_correspondence(corr))
  expect_false(is_measure_correspondence(list()))
  expect_false(corr$method$is_calibrated_probability)
  expect_output(print(corr), "corr-swap-v1")

  asg <- tidy(corr, type = "assignments")
  # R1::F1 (s_a) matches R2::F2 (s_a) despite elution-order swap and 10x area jump
  trk_r1_f1 <- asg$track_id[asg$run_id == "R1" & asg$feature_id == "F1"]
  trk_r2_f2 <- asg$track_id[asg$run_id == "R2" & asg$feature_id == "F2"]
  expect_identical(trk_r1_f1, trk_r2_f2)

  # R1::F2 (s_b) matches R2::F1 (s_b)
  trk_r1_f2 <- asg$track_id[asg$run_id == "R1" & asg$feature_id == "F2"]
  trk_r2_f1 <- asg$track_id[asg$run_id == "R2" & asg$feature_id == "F1"]
  expect_identical(trk_r1_f2, trk_r2_f1)
  expect_false(identical(trk_r1_f1, trk_r1_f2))

  # R1::F3 (s_c) is a singleton unknown track, missing in R2 (NOT 0 area!)
  trk_c <- asg$track_id[asg$run_id == "R1" & asg$feature_id == "F3"]
  expect_equal(
    asg$assignment_status[asg$run_id == "R1" & asg$feature_id == "F3"],
    "singleton"
  )

  mat <- tidy(corr, type = "matrix")
  expect_equal(nrow(mat), 6L)
  miss_c_r2 <- mat[mat$track_id == trk_c & mat$run_id == "R2", ]
  expect_equal(miss_c_r2$detection_status, "missing")
  expect_true(is.na(miss_c_r2$area))
  expect_true(is.na(miss_c_r2$feature_id))
})

test_that("aligned times correct drift between runs of one method", {
  # The second run drifts by one peak spacing, so its raw times line up with
  # the wrong ions.
  ions <- tibble::tibble(
    run_id = rep(c("R1", "R2"), each = 4),
    feature_id = rep(c("A", "B", "C", "D"), 2),
    location = c(1, 2, 3, 4, 2, 3, 4, 5),
    method_id = "gradient-1"
  )
  aligned <- ions
  aligned$predicted_location <- c(1, 2, 3, 4, 1.01, 2.02, 2.99, 4)

  raw <- tidy(measure_correspondence(ions, rt_max_diff = 0.5), "edges")
  expect_equal(raw$feature_a, c("B", "C", "D"))
  expect_equal(raw$feature_b, c("A", "B", "C"))
  expect_equal(raw$rt_source, rep("location", 3))

  corr <- measure_correspondence(aligned, rt_max_diff = 0.5)
  edges <- tidy(corr, "edges")
  expect_equal(edges$feature_a, c("A", "B", "C", "D"))
  expect_equal(edges$feature_b, edges$feature_a)
  expect_equal(edges$rt_diff, c(0.01, 0.02, 0.01, 0))
  expect_equal(edges$rt_source, rep("predicted_location", 4))
  expect_equal(corr$tracks$n_runs, rep(2L, 4))
  # Tracks still report the measured times.
  expect_equal(corr$tracks$mean_location, c(1.5, 2.5, 3.5, 4.5))

  # The method does not have to be declared.
  aligned$method_id <- NULL
  expect_equal(
    tidy(measure_correspondence(aligned, rt_max_diff = 0.5), "edges"),
    edges
  )
})

test_that("pairs without two aligned times are compared by location", {
  ions <- tibble::tibble(
    run_id = c("R1", "R2", "R3"),
    feature_id = "A",
    location = c(1, 1.1, 1.2),
    method_id = "gradient-1"
  )
  expected <- measure_correspondence(ions)
  expect_equal(expected$edges$rt_diff, c(0.1, 0.2, 0.1))

  ions$predicted_location <- NA_real_
  without <- measure_correspondence(ions)
  expect_identical(without$edges, expected$edges)
  expect_identical(without$tracks, expected$tracks)

  ions$predicted_location <- c(1, Inf, 1.05)
  partial <- measure_correspondence(ions)$edges
  expect_equal(partial$rt_diff, c(0.1, 0.05, 0.1))
  expect_equal(
    partial$rt_source,
    c("location", "predicted_location", "location")
  )
})

test_that("measure_correspondence flags ambiguous competitions instead of forcing a match", {
  # Two nearly identical isomers in R2 compete for one peak in R1 within ambiguity_margin
  s1 <- c(0.1, 0.9, 0.5, 0.1)
  s2 <- c(0.1, 0.89, 0.51, 0.1)

  obs <- tibble::tibble(
    run_id = c("R1", "R2", "R2"),
    feature_id = c("P1", "Q1", "Q2"),
    location = c(5.00, 4.98, 5.03),
    uv_spectrum = list(s1, s1, s2)
  )

  corr <- measure_correspondence(
    obs,
    rt_sigma = 0.5,
    min_similarity = 0.70,
    ambiguity_margin = 0.05
  )

  asg <- tidy(corr, type = "assignments")
  p1 <- asg[asg$run_id == "R1" & asg$feature_id == "P1", ]
  expect_true(is.na(p1$track_id))
  expect_equal(p1$assignment_status, "unresolved_ambiguous")
  expect_equal(p1$conflict_flag, "ambiguous_candidate_competition")
  expect_gte(p1$n_alternatives, 1L)

  edges <- tidy(corr, type = "edges")
  expect_true(all(edges$edge_status == "ambiguous_competition"))
})

test_that("measure_correspondence prevents same-run transitive bridge collisions", {
  # Clear-winner transitive bridge: A1-B (d=0.10) and C-A2 (d=0.10) strictly beat
  # the weaker B-C bridge (d=0.15) by > ambiguity_margin, so only B-C is rejected.
  obs <- tibble::tibble(
    run_id = c("R1", "R1", "R2", "R3"),
    feature_id = c("A1", "A2", "B", "C"),
    location = c(4.85, 5.20, 4.95, 5.10)
  )

  corr <- measure_correspondence(
    obs,
    rt_sigma = 0.4,
    rt_max_diff = 0.30,
    min_similarity = 0.65,
    ambiguity_margin = 0.02
  )

  asg <- tidy(corr, type = "assignments")
  # A1 and A2 in R1 must NEVER end up in the same track
  t_a1 <- asg$track_id[asg$feature_id == "A1"]
  t_a2 <- asg$track_id[asg$feature_id == "A2"]
  expect_false(is.na(t_a1))
  expect_false(is.na(t_a2))
  expect_false(identical(t_a1, t_a2))

  # At most one feature per run in every track
  resolved <- asg[!is.na(asg$track_id), ]
  expect_false(
    anyDuplicated(data.frame(
      track_id = resolved$track_id,
      run_id = resolved$run_id
    )) >
      0L
  )

  edges <- tidy(corr, type = "edges")
  expect_true("rejected_transitive_collision" %in% edges$edge_status)

  # Tied transitive bridge within ambiguity_margin: all 3 links score identically
  # (0.8825), so colliding nodes are withheld as unresolved_ambiguous!
  obs_tied <- tibble::tibble(
    run_id = c("R1", "R1", "R2", "R3"),
    feature_id = c("A1", "A2", "B", "C"),
    location = c(0.0, 0.75, 0.25, 0.50)
  )
  corr_tied <- measure_correspondence(
    obs_tied,
    rt_sigma = 0.5,
    rt_max_diff = 0.30,
    min_similarity = 0.65,
    ambiguity_margin = 0.05
  )
  expect_true(all(is.na(tidy(corr_tied, "assignments")$track_id)))
  expect_true(all(
    tidy(corr_tied, "assignments")$assignment_status == "unresolved_ambiguous"
  ))
  expect_true(
    "ambiguous_transitive_bridge" %in% tidy(corr_tied, "edges")$edge_status
  )
})

test_that("measure_correspondence enforces polarity isolation and MS cosine matching", {
  ms_caf <- tibble::tibble(mz = c(195.088, 138.066), intensity = c(100, 45))
  ms_caf_shift <- tibble::tibble(
    mz = c(195.092, 138.061),
    intensity = c(95, 42)
  )
  ms_other <- tibble::tibble(mz = c(207.100, 161.095), intensity = c(100, 80))

  obs <- tibble::tibble(
    run_id = c("R1", "R2", "R2", "R2"),
    feature_id = c("M1", "M_POS_MATCH", "M_NEG_SAME_MZ", "M_POS_DIFF"),
    location = c(5.0, 5.05, 5.00, 5.00),
    polarity = c("positive", "positive", "negative", "positive"),
    record_level = rep("ion_feature", 4L),
    ms_spectrum = list(ms_caf, ms_caf_shift, ms_caf, ms_other)
  )

  corr <- measure_correspondence(
    obs,
    rt_sigma = 0.3,
    min_ms_cosine = 0.85,
    mz_tol = 0.02,
    min_similarity = 0.70
  )

  asg <- tidy(corr, type = "assignments")
  expect_identical(
    asg$track_id[asg$feature_id == "M1"],
    asg$track_id[asg$feature_id == "M_POS_MATCH"]
  )
  # Opposite polarity must NEVER match M1
  expect_false(identical(
    asg$track_id[asg$feature_id == "M1"],
    asg$track_id[asg$feature_id == "M_NEG_SAME_MZ"]
  ))
  # Different MS spectrum at identical RT is rejected by min_ms_cosine
  expect_false(identical(
    asg$track_id[asg$feature_id == "M1"],
    asg$track_id[asg$feature_id == "M_POS_DIFF"]
  ))

  edges <- tidy(corr, type = "edges")
  pol_edge <- edges[
    edges$feature_a == "M1" & edges$feature_b == "M_NEG_SAME_MZ",
  ]
  expect_false(pol_edge$compatible)
  expect_equal(pol_edge$evidence_note, "polarity_mismatch")

  diff_edge <- edges[
    edges$feature_a == "M1" & edges$feature_b == "M_POS_DIFF",
  ]
  expect_false(diff_edge$compatible)
  expect_equal(diff_edge$evidence_note, "below_min_ms_cosine")
})

test_that("MS cosine matching is stable across centroid and run order", {
  # Each of the three possible pairs has the same product and mass error.
  # Matching 10 to 11 first would leave 12 without a partner.
  a <- tibble::tibble(mz = c(10, 12), intensity = 1)
  b <- tibble::tibble(mz = c(11, 9), intensity = 1)
  orders <- list(1:2, 2:1)
  for (i in orders) {
    for (j in orders) {
      obs <- tibble::tibble(
        run_id = c("R1", "R2"),
        feature_id = c("A", "B"),
        location = 5,
        ms_spectrum = list(a[i, ], b[j, ])
      )
      for (runs in orders) {
        result <- measure_correspondence(
          obs[runs, ],
          mz_tol = 1,
          min_ms_cosine = 1
        )
        expect_equal(result$edges$ms_cosine, 1)
        expect_identical(result$edges$edge_status, "selected_mutual")
        expect_equal(nrow(result$tracks), 1L)
      }
    }
  }
})

test_that("MS cosine hard gates reject mismatched mass and support reference matching", {
  ms_base <- tibble::tibble(mz = c(100, 200), intensity = c(2, 1))
  ms_large <- ms_base
  ms_large$intensity <- ms_large$intensity * 1e200
  ms_tiny <- ms_base[c(2, 1), , drop = FALSE]
  ms_tiny$intensity <- ms_tiny$intensity * 1e-200
  ms_unrelated <- tibble::tibble(
    mz = c(300, 400),
    intensity = c(2e200, 1e200)
  )

  obs <- tibble::tibble(
    run_id = c("R1", "R2", "R3"),
    feature_id = c("M1", "M2", "M3"),
    location = c(5, 5, 5),
    ms_spectrum = list(ms_large, ms_tiny, ms_unrelated)
  )
  corr <- measure_correspondence(
    obs,
    mz_tol = 0.05,
    min_ms_cosine = 0.99
  )

  edges <- tidy(corr, type = "edges")
  matched_edge <- edges[edges$feature_a == "M1" & edges$feature_b == "M2", ]
  expect_equal(matched_edge$ms_cosine, 1, tolerance = 1e-12)
  expect_true(matched_edge$compatible)
  mismatched_edges <- edges[
    edges$feature_a == "M3" | edges$feature_b == "M3",
  ]
  expect_equal(mismatched_edges$ms_cosine, c(0, 0))
  expect_false(any(mismatched_edges$compatible))
  expect_true(all(mismatched_edges$evidence_note == "below_min_ms_cosine"))

  asg <- tidy(corr, type = "assignments")
  m12_tracks <- unique(asg$track_id[asg$feature_id %in% c("M1", "M2")])
  expect_length(m12_tracks, 1L)
  expect_false(identical(m12_tracks, asg$track_id[asg$feature_id == "M3"]))

  refs <- tibble::tibble(
    analyte_id = "STD-MS",
    location = 5,
    ms_spectrum = list(ms_base[c(2, 1), , drop = FALSE])
  )
  corr_ref <- measure_correspondence(
    obs[1:2, ],
    reference_standards = refs,
    mz_tol = 0.05,
    min_ms_cosine = 0.99
  )
  ref_matches <- tidy(corr_ref, type = "reference_matches")
  expect_true(any(ref_matches$selected))
  expect_equal(
    ref_matches$ms_cosine[ref_matches$selected],
    1,
    tolerance = 1e-12
  )
  expect_true(any(
    tidy(corr_ref, type = "tracks")$reference_analyte_id == "STD-MS"
  ))
  expect_match(
    corr_ref$method$ms_matching_policy,
    "normalized.*per-spectrum maximum"
  )
})

test_that("measure_correspondence enforces cross-method policy and predicted_location bridges", {
  # Different gradient methods without spectral or retention-model evidence -> blocked
  obs_no_bridge <- tibble::tibble(
    run_id = c("R1", "R2"),
    feature_id = c("F1", "F1"),
    location = c(5.0, 5.02),
    method_id = c("grad_10min", "grad_20min")
  )
  corr_blocked <- measure_correspondence(
    obs_no_bridge,
    cross_method_policy = "require_evidence"
  )
  expect_equal(nrow(tidy(corr_blocked, type = "tracks")), 2L)
  expect_equal(
    tidy(corr_blocked, type = "edges")$evidence_note,
    "method_incompatible_no_bridge_evidence"
  )

  # Same methods WITH common-axis predicted_location -> matched cleanly!
  obs_pred <- tibble::tibble(
    run_id = c("R1", "R2"),
    feature_id = c("F1", "F1"),
    location = c(5.05, 9.88),
    predicted_location = c(5.05, 5.02),
    method_id = c("grad_10min", "grad_20min")
  )
  corr_pred <- measure_correspondence(
    obs_pred,
    rt_sigma = 0.25,
    cross_method_policy = "require_evidence"
  )
  expect_equal(nrow(tidy(corr_pred, type = "tracks")), 1L)
  expect_equal(tidy(corr_pred, type = "tracks")$n_runs, 2L)

  # Unrelated compounds with zero residual (loc == pred) at 2 vs 20 must NOT match!
  obs_unrel <- tibble::tibble(
    run_id = c("R1", "R2"),
    feature_id = c("F1", "F1"),
    location = c(2.0, 20.0),
    predicted_location = c(2.0, 20.0),
    method_id = c("grad_10min", "grad_20min")
  )
  corr_unrel <- measure_correspondence(
    obs_unrel,
    rt_sigma = 0.25,
    cross_method_policy = "require_evidence"
  )
  expect_equal(nrow(tidy(corr_unrel, type = "tracks")), 2L)
})

test_that("measure_correspondence keeps reference standards separate and supports versioned revisions", {
  wl <- c(220, 250, 280, 310)
  s_a <- new_measure_tbl(wl, c(0.1, 0.9, 0.3, 0.1))
  s_b <- new_measure_tbl(wl, c(0.2, 0.2, 0.9, 0.6))

  obs <- tibble::tibble(
    run_id = c("R1", "R1", "R2", "R2"),
    feature_id = c("F1", "F2", "F1", "F2"),
    location = c(4.0, 6.0, 4.02, 6.03),
    uv_spectrum = list(s_a, s_b, s_a, s_b)
  )
  refs <- tibble::tibble(
    analyte_id = c("STD-CAF"),
    analyte_name = c("caffeine"),
    location = c(4.01),
    uv_spectrum = list(s_a)
  )

  corr <- measure_correspondence(
    obs,
    reference_standards = refs,
    rt_sigma = 0.2,
    assignment_revision = "rev-1"
  )

  ref_m <- tidy(corr, type = "reference_matches")
  expect_equal(nrow(ref_m), 1L)
  expect_true(ref_m$selected)
  expect_equal(ref_m$analyte_id, "STD-CAF")

  trks <- summary(corr)
  t_caf <- trks[trks$reference_analyte_id %in% "STD-CAF", ]
  expect_equal(t_caf$record_level, "putative_analyte")
  expect_false(t_caf$is_unknown)

  t_unk <- trks[is.na(trks$reference_analyte_id), ]
  expect_equal(t_unk$record_level, "observed_peak")
  expect_true(t_unk$is_unknown)

  # Non-destructive revision 1: confirm caffeine track
  corr2 <- measure_correspondence_revise(
    corr,
    action = "confirm",
    revision = "rev-2",
    track_id = t_caf$track_id,
    analyte_label = "Caffeine (confirmed)",
    reason = "Verified by co-injection and MS/MS"
  )
  expect_identical(corr$method$assignment_revision, "rev-1")
  expect_identical(corr2$method$assignment_revision, "rev-2")
  expect_equal(
    corr2$tracks$record_level[corr2$tracks$track_id == t_caf$track_id],
    "confirmed_compound"
  )
  expect_equal(nrow(corr2$history), 2L)
  expect_true(all(corr2$history$parent_revision == "rev-1"))

  # Non-destructive revision 2: split unknown track into two tracks, then merge back
  corr3 <- measure_correspondence_revise(
    corr2,
    action = "split",
    revision = "rev-3",
    run_ids = "R2",
    feature_ids = "F2",
    track_id = t_unk$track_id,
    target_track_id = "TRK-SPLIT",
    reason = "Suspected coeluting isomer in R2"
  )
  expect_equal(nrow(corr3$tracks), 3L)
  expect_equal(nrow(corr3$history), 3L)

  # Merge TRK-SPLIT back into t_unk$track_id
  corr4 <- measure_correspondence_revise(
    corr3,
    action = "merge",
    revision = "rev-4",
    track_id = "TRK-SPLIT",
    target_track_id = t_unk$track_id,
    reason = "Confirmed identical by HRMS"
  )
  expect_equal(nrow(corr4$tracks), 2L)
  expect_equal(nrow(corr4$history), 4L)

  # Merging tracks that share a run must error
  expect_error(
    measure_correspondence_revise(
      corr4,
      action = "merge",
      revision = "rev-5",
      track_id = t_caf$track_id,
      target_track_id = t_unk$track_id
    ),
    "both contain feature"
  )

  # Unassign and re-assign
  corr5 <- measure_correspondence_revise(
    corr4,
    action = "unassign",
    revision = "rev-5",
    run_ids = "R2",
    feature_ids = "F2",
    reason = "Hold for manual review"
  )
  expect_true(is.na(
    corr5$assignments$track_id[
      corr5$assignments$run_id == "R2" & corr5$assignments$feature_id == "F2"
    ]
  ))
  corr6 <- measure_correspondence_revise(
    corr5,
    action = "assign",
    revision = "rev-6",
    run_ids = "R2",
    feature_ids = "F2",
    track_id = t_unk$track_id,
    reason = "Restored after review"
  )
  expect_equal(
    corr6$assignments$track_id[
      corr6$assignments$run_id == "R2" & corr6$assignments$feature_id == "F2"
    ],
    t_unk$track_id
  )
  expect_equal(nrow(corr6$history), 6L)
})

test_that("measure_correspondence blocks transitive polarity merge via NA-polarity bridge", {
  obs <- tibble::tibble(
    run_id = c("R1", "R2", "R3"),
    feature_id = c("P_POS", "P_NA", "P_NEG"),
    location = c(5.0, 5.0, 5.0),
    polarity = c("positive", NA_character_, "negative")
  )
  corr <- measure_correspondence(obs, rt_sigma = 0.25)
  asg <- tidy(corr, "assignments")

  expect_false(identical(
    asg$track_id[asg$feature_id == "P_POS"],
    asg$track_id[asg$feature_id == "P_NEG"]
  ))
  edges <- tidy(corr, "edges")
  expect_true("rejected_transitive_polarity_conflict" %in% edges$edge_status)
})

test_that("measure_correspondence matches reference standards on method-specific coordinates", {
  obs <- tibble::tibble(
    run_id = c("R1", "R2"),
    feature_id = c("F1", "F1"),
    location = c(5.0, 10.0),
    predicted_location = c(5.0, 5.01),
    method_id = c("grad_10min", "grad_20min")
  )
  # Two method-specific standards for the SAME analyte_id with equal scores must
  # agree rather than trigger false ambiguity!
  refs <- tibble::tibble(
    analyte_id = c("REF-1", "REF-1"),
    analyte_name = c("analyte_x", "analyte_x"),
    location = c(5.02, 10.02),
    method_id = c("grad_10min", "grad_20min"),
    rt_tolerance = c(0.2, 0.2)
  )
  corr <- measure_correspondence(
    obs,
    reference_standards = refs,
    rt_sigma = 0.25,
    cross_method_policy = "require_evidence"
  )

  expect_equal(nrow(tidy(corr, "tracks")), 1L)
  ref_m <- tidy(corr, "reference_matches")
  expect_equal(nrow(ref_m), 2L)
  expect_equal(sum(ref_m$selected), 1L)
  expect_true("agreeing_reference_standard" %in% ref_m$selection_reason)
  expect_lt(max(ref_m$rt_diff), 0.05)
  expect_identical(tidy(corr, "tracks")$reference_analyte_id, "REF-1")
})

test_that("reference matching enforces method policy across missing-method track members", {
  obs <- tibble::tibble(
    run_id = c("R1", "R2"),
    feature_id = c("F1", "F1"),
    location = c(5.0, 5.0),
    method_id = c("method-A", NA_character_)
  )
  ref_b <- tibble::tibble(
    analyte_id = "STD-B",
    analyte_name = "method-B standard",
    location = 5.0,
    method_id = "method-B"
  )

  # The unspecified-method prototype must not bypass a declared incompatible
  # method when the policy disallows cross-method reference matches.
  corr_disallow <- measure_correspondence(
    obs,
    reference_standards = ref_b,
    rt_sigma = 0.25,
    cross_method_policy = "disallow"
  )
  expect_equal(nrow(tidy(corr_disallow, "reference_matches")), 0L)
  expect_true(all(is.na(tidy(corr_disallow, "tracks")$reference_analyte_id)))

  # A literal "__NA__" is a valid declared method ID, not the missing-method
  # marker used internally by earlier implementations.
  obs_literal_na <- obs
  obs_literal_na$method_id <- c("__NA__", NA_character_)
  corr_literal_na <- measure_correspondence(
    obs_literal_na,
    reference_standards = ref_b,
    rt_sigma = 0.25,
    cross_method_policy = "require_evidence"
  )
  expect_equal(nrow(tidy(corr_literal_na, "reference_matches")), 0L)

  # The same track must also be blocked under require_evidence when the
  # declared method has no predicted-location or spectral bridge to the
  # standard.  The missing-method member is not evidence of compatibility.
  corr_require <- measure_correspondence(
    obs,
    reference_standards = ref_b,
    rt_sigma = 0.25,
    cross_method_policy = "require_evidence"
  )
  expect_equal(nrow(tidy(corr_require, "reference_matches")), 0L)
  expect_true(all(is.na(tidy(corr_require, "tracks")$reference_analyte_id)))

  # A standard on the declared method remains valid even when another member
  # lacks a method declaration.
  ref_a <- tibble::tibble(
    analyte_id = "STD-A",
    analyte_name = "method-A standard",
    location = 5.0,
    method_id = "method-A"
  )
  corr_same_method <- measure_correspondence(
    obs,
    reference_standards = ref_a,
    rt_sigma = 0.25,
    cross_method_policy = "disallow"
  )
  expect_identical(
    tidy(corr_same_method, "tracks")$reference_analyte_id,
    "STD-A"
  )

  # Under require_evidence, a valid UV bridge from the declared method to the
  # cross-method standard permits the match despite the missing-method member.
  uv <- c(0.1, 0.9, 0.2)
  obs_bridge <- obs
  obs_bridge$uv_spectrum <- list(uv, NULL)
  ref_b_bridge <- ref_b
  ref_b_bridge$uv_spectrum <- list(uv)
  corr_bridge <- measure_correspondence(
    obs_bridge,
    reference_standards = ref_b_bridge,
    rt_sigma = 0.25,
    cross_method_policy = "require_evidence"
  )
  ref_matches_bridge <- tidy(corr_bridge, "reference_matches")
  expect_true(any(ref_matches_bridge$selected))
  expect_gt(
    ref_matches_bridge$uv_cosine[ref_matches_bridge$selected],
    0.99
  )
  expect_identical(
    tidy(corr_bridge, "tracks")$reference_analyte_id,
    "STD-B"
  )
})

test_that("measure_correspondence_revise rejects split run collisions and reconciles reference IDs", {
  obs <- tibble::tibble(
    run_id = c("R1", "R2", "R1"),
    feature_id = c("A1", "A2", "B1"),
    location = c(4.0, 4.02, 7.0)
  )
  refs <- tibble::tibble(
    analyte_id = "STD-A",
    analyte_name = "compound_a",
    location = 4.01,
    rt_tolerance = 0.2
  )
  corr <- measure_correspondence(
    obs,
    reference_standards = refs,
    rt_sigma = 0.2
  )
  t_a <- corr$tracks$track_id[corr$tracks$reference_analyte_id %in% "STD-A"]
  t_b <- corr$tracks$track_id[is.na(corr$tracks$reference_analyte_id)]

  # Splitting R1::A1 into t_b (which already has R1::B1) must error!
  expect_error(
    measure_correspondence_revise(
      corr,
      action = "split",
      revision = "rev-2",
      run_ids = "R1",
      feature_ids = "A1",
      track_id = t_a,
      target_track_id = t_b
    ),
    "already has a feature"
  )

  # Reassigning R2::A2 (which carried STD-A) into unknown track t_b must clear STD-A!
  corr_moved <- measure_correspondence_revise(
    corr,
    action = "assign",
    revision = "rev-2",
    run_ids = "R2",
    feature_ids = "A2",
    track_id = t_b,
    reason = "Reassigned to unknown track"
  )
  trks <- tidy(corr_moved, "tracks")
  tb_row <- trks[trks$track_id == t_b, ]
  expect_true(is.na(tb_row$reference_analyte_id))
  expect_true(tb_row$is_unknown)
  expect_equal(tb_row$record_level, "observed_peak")

  # Splitting R1::A1 into a brand-new track also clears STD-A
  corr_split <- measure_correspondence_revise(
    corr,
    action = "split",
    revision = "rev-2",
    run_ids = "R1",
    feature_ids = "A1",
    track_id = t_a,
    target_track_id = "TRK-NEW"
  )
  new_row <- tidy(corr_split, "tracks")[
    tidy(corr_split, "tracks")$track_id == "TRK-NEW",
  ]
  expect_true(is.na(new_row$reference_analyte_id))
  expect_true(new_row$is_unknown)
})

test_that("measure_correspondence enforces component-level method policy, delimiter safety, and audit invariants", {
  # 1. Component-level cross_method_policy = "disallow" blocks M1 -- NA -- M2
  obs_m <- tibble::tibble(
    run_id = c("R1", "R2", "R3"),
    feature_id = c("F1", "F2", "F3"),
    location = c(5.0, 5.0, 5.0),
    method_id = c("M1", NA_character_, "M2")
  )
  corr_dis <- measure_correspondence(
    obs_m,
    rt_sigma = 0.25,
    cross_method_policy = "disallow"
  )
  asg_dis <- tidy(corr_dis, "assignments")
  expect_false(identical(
    asg_dis$track_id[asg_dis$feature_id == "F1"],
    asg_dis$track_id[asg_dis$feature_id == "F3"]
  ))
  expect_true(
    "rejected_transitive_method_conflict" %in%
      tidy(corr_dis, "edges")$edge_status
  )

  # Also blocked under cross_method_policy = "require_evidence" when no bridge evidence exists
  corr_req <- measure_correspondence(
    obs_m,
    rt_sigma = 0.25,
    cross_method_policy = "require_evidence"
  )
  asg_req <- tidy(corr_req, "assignments")
  expect_false(identical(
    asg_req$track_id[asg_req$feature_id == "F1"],
    asg_req$track_id[asg_req$feature_id == "F3"]
  ))

  # 2. Delimiter safety: ("A", "B::C") and ("A::B", "C") are distinct observations
  obs_delim <- tibble::tibble(
    run_id = c("A", "A::B"),
    feature_id = c("B::C", "C"),
    location = c(4.0, 8.0)
  )
  corr_delim <- measure_correspondence(obs_delim, rt_sigma = 0.2)
  expect_equal(nrow(tidy(corr_delim, "assignments")), 2L)
  expect_error(
    measure_correspondence_revise(
      corr_delim,
      action = "unassign",
      revision = "rev-2",
      run_ids = "A::B",
      feature_ids = "B::C"
    ),
    "not found"
  )

  # 3. Matrix distinguishes unresolved_ambiguous from genuine missing
  s1 <- c(0.1, 0.9, 0.5, 0.1)
  s2 <- c(0.1, 0.89, 0.51, 0.1)
  obs_amb <- tibble::tibble(
    run_id = c("R1", "R2", "R2"),
    feature_id = c("P1", "Q1", "Q2"),
    location = c(5.00, 4.98, 5.03),
    uv_spectrum = list(s1, s1, s2)
  )
  corr_amb <- measure_correspondence(
    obs_amb,
    rt_sigma = 0.5,
    min_similarity = 0.70,
    ambiguity_margin = 0.05
  )
  mat_amb <- tidy(corr_amb, "matrix")
  r1_cells <- mat_amb[mat_amb$run_id == "R1", ]
  expect_true(all(r1_cells$detection_status == "unresolved_ambiguous"))
  expect_true(all(r1_cells$n_alternatives >= 1L))

  # 4. Immutable observation_type, self-assign metadata preservation, revision reuse,
  #    retired track IDs, full history fields, and superseded reference_matches
  obs_inv <- tibble::tibble(
    run_id = c("R1", "R2", "R3"),
    feature_id = c("I1", "I2", "I3"),
    location = c(4.0, 7.0, 9.0),
    record_level = c("ion_feature", "deconvolved_component", "observed_peak")
  )
  refs_inv <- tibble::tibble(
    analyte_id = "STD-I1",
    analyte_name = "ion_target",
    location = 4.01,
    rt_tolerance = 0.2
  )
  c1 <- measure_correspondence(
    obs_inv,
    reference_standards = refs_inv,
    rt_sigma = 0.2,
    assignment_revision = "rev-1"
  )
  t1 <- c1$tracks$track_id[c1$tracks$reference_analyte_id %in% "STD-I1"]
  t2 <- c1$tracks$track_id[abs(c1$tracks$mean_location - 7.0) < 0.1]
  t3 <- c1$tracks$track_id[abs(c1$tracks$mean_location - 9.0) < 0.1]

  # observation_type stays "ion_feature" even while record_level is "putative_analyte"
  i1_row <- c1$assignments[c1$assignments$feature_id == "I1", ]
  expect_equal(i1_row$observation_type, "ion_feature")
  expect_equal(i1_row$record_level, "putative_analyte")

  # Self-assigning singleton I1 to its own track t1 preserves reference ID & label
  c2 <- measure_correspondence_revise(
    c1,
    action = "assign",
    revision = "rev-2",
    run_ids = "R1",
    feature_ids = "I1",
    track_id = t1
  )
  expect_identical(
    c2$assignments$reference_analyte_id[c2$assignments$feature_id == "I1"],
    "STD-I1"
  )
  expect_identical(
    c2$assignments$analyte_label[c2$assignments$feature_id == "I1"],
    "ion_target"
  )

  # Reusing earlier revision "rev-1" must error!
  expect_error(
    measure_correspondence_revise(
      c2,
      action = "confirm",
      revision = "rev-1",
      track_id = t1,
      analyte_label = "dup_rev"
    ),
    "already been used"
  )

  # Merging t1 (reference-matched) into unknown t2 supersedes t1's reference_matches
  # and restores I1's immutable observation_type ("ion_feature")!
  c3 <- measure_correspondence_revise(
    c2,
    action = "merge",
    revision = "rev-3",
    track_id = t1,
    target_track_id = t2,
    reason = "Merged into unknown track"
  )
  expect_true(!any(c3$reference_matches$selected))
  expect_true(all(c3$reference_matches$superseded))
  expect_equal(
    c3$assignments$record_level[c3$assignments$feature_id == "I1"],
    "ion_feature"
  )

  # History preserves previous_analyte_label and previous_reference_analyte_id
  h3 <- c3$history[c3$history$revision == "rev-3", ]
  expect_identical(h3$previous_analyte_label, "ion_target")
  expect_identical(h3$previous_reference_analyte_id, "STD-I1")

  # Auto-generated split after merging t3 into t2 must NOT reuse retired IDs t1 or t3
  c4 <- measure_correspondence_revise(
    c3,
    action = "merge",
    revision = "rev-4",
    track_id = t3,
    target_track_id = t2
  )
  c5 <- measure_correspondence_revise(
    c4,
    action = "split",
    revision = "rev-5",
    run_ids = "R3",
    feature_ids = "I3",
    track_id = t2
  )
  new_tid <- c5$assignments$track_id[c5$assignments$feature_id == "I3"]
  expect_false(new_tid %in% c(t1, t2, t3))

  # 5. Incompatible spectra (different vector lengths -> NA cosine) do NOT count
  #    as bridging evidence under cross_method_policy = "require_evidence"
  obs_bad_uv <- tibble::tibble(
    run_id = c("R1", "R2", "R3"),
    feature_id = c("F1", "F2", "F3"),
    location = c(5.0, 5.0, 5.0),
    method_id = c("A", NA_character_, "B"),
    uv_spectrum = list(c(1, 0), NULL, c(1, 0, 0))
  )
  corr_bad_uv <- measure_correspondence(
    obs_bad_uv,
    rt_sigma = 0.25,
    cross_method_policy = "require_evidence"
  )
  asg_buv <- tidy(corr_bad_uv, "assignments")
  expect_false(identical(
    asg_buv$track_id[asg_buv$feature_id == "F1"],
    asg_buv$track_id[asg_buv$feature_id == "F3"]
  ))

  # 6. Cross-method track carries track-wide polarity into NA-polarity method sub-prototype
  obs_tpol <- tibble::tibble(
    run_id = c("R1", "R2"),
    feature_id = c("F1", "F1"),
    location = c(5.0, 10.0),
    predicted_location = c(5.0, 5.0),
    method_id = c("A", "B"),
    polarity = c("positive", NA_character_)
  )
  refs_neg <- tibble::tibble(
    analyte_id = "REF-NEG",
    location = 10.0,
    method_id = "B",
    polarity = "negative",
    rt_tolerance = 0.2
  )
  corr_tpol <- measure_correspondence(
    obs_tpol,
    reference_standards = refs_neg,
    rt_sigma = 0.25,
    cross_method_policy = "require_evidence"
  )
  expect_equal(nrow(tidy(corr_tpol, "tracks")), 1L)
  expect_equal(nrow(tidy(corr_tpol, "reference_matches")), 0L)
  expect_true(is.na(tidy(corr_tpol, "tracks")$reference_analyte_id))

  # 7. Incompatible polarity bridge must not dissolve two valid tracks via collision ambiguity
  obs_pol_bridge <- tibble::tibble(
    run_id = c("R1", "R2", "R3", "R1"),
    feature_id = c("F1", "F2", "F3", "F4"),
    location = c(0.0, 0.2, 0.45, 0.65),
    polarity = c("positive", NA_character_, NA_character_, "negative")
  )
  corr_pb <- measure_correspondence(
    obs_pol_bridge,
    rt_sigma = 0.5,
    rt_max_diff = 0.3
  )
  asg_pb <- tidy(corr_pb, "assignments")
  expect_equal(nrow(tidy(corr_pb, "tracks")), 2L)
  expect_true(all(asg_pb$assignment_status == "matched"))
  expect_identical(
    asg_pb$track_id[asg_pb$feature_id == "F1"],
    asg_pb$track_id[asg_pb$feature_id == "F2"]
  )
  expect_identical(
    asg_pb$track_id[asg_pb$feature_id == "F3"],
    asg_pb$track_id[asg_pb$feature_id == "F4"]
  )
  expect_false(identical(
    asg_pb$track_id[asg_pb$feature_id == "F1"],
    asg_pb$track_id[asg_pb$feature_id == "F4"]
  ))

  # 8. Missing-spectrum bridge cannot bypass min_uv_cosine or min_ms_cosine hard gates
  obs_uv_gate <- tibble::tibble(
    run_id = c("R1", "R2", "R3"),
    feature_id = c("U1", "U2", "U3"),
    location = c(5.0, 5.0, 5.0),
    uv_spectrum = list(c(1, 0), NULL, c(0, 1))
  )
  corr_uv_gate <- measure_correspondence(
    obs_uv_gate,
    rt_sigma = 0.25,
    min_uv_cosine = 0.95
  )
  asg_uvg <- tidy(corr_uv_gate, "assignments")
  expect_false(identical(
    asg_uvg$track_id[asg_uvg$feature_id == "U1"],
    asg_uvg$track_id[asg_uvg$feature_id == "U3"]
  ))
  expect_true(any(
    tidy(corr_uv_gate, "edges")$edge_status ==
      "rejected_transitive_spectral_conflict"
  ))

  obs_ms_gate <- tibble::tibble(
    run_id = c("R1", "R2", "R3"),
    feature_id = c("M1", "M2", "M3"),
    location = c(5.0, 5.0, 5.0),
    ms_spectrum = list(
      tibble::tibble(mz = c(100, 200), intensity = c(100, 10)),
      NULL,
      tibble::tibble(mz = c(300, 400), intensity = c(100, 10))
    )
  )
  corr_ms_gate <- measure_correspondence(
    obs_ms_gate,
    rt_sigma = 0.25,
    min_ms_cosine = 0.9
  )
  asg_msg <- tidy(corr_ms_gate, "assignments")
  expect_false(identical(
    asg_msg$track_id[asg_msg$feature_id == "M1"],
    asg_msg$track_id[asg_msg$feature_id == "M3"]
  ))
})

test_that("measure_correspondence matches thousands of ion features", {
  n <- 2000
  withr::local_seed(1)
  mz <- sort(runif(n, 100, 1000))
  location <- runif(n, 0, 600)
  ions <- function(run) {
    tibble::tibble(
      run_id = run,
      feature_id = paste0("F", seq_len(n)),
      location = location + rnorm(n),
      ms_spectrum = lapply(mz, \(m) data.frame(mz = m, intensity = 1)),
      polarity = "positive",
      record_level = "ion_feature"
    )
  }
  corr <- measure_correspondence(
    rbind(ions("a"), ions("b")),
    rt_sigma = 5,
    rt_max_diff = 10,
    min_ms_cosine = 0.9,
    mz_tol = 0.01
  )

  # The simulated ions are identical in both runs, so every selected edge
  # should join a feature to itself.
  selected <- corr$edges[corr$edges$edge_status == "selected_mutual", ]
  expect_gt(nrow(selected), 0.95 * n)
  expect_gt(mean(selected$feature_a == selected$feature_b), 0.99)
  expect_lte(max(corr$edges$rt_diff), 10)
  expect_equal(
    sum(corr$assignments$n_alternatives == 0),
    2 * n,
    tolerance = 0.05
  )
})

test_that("scoring many pairs at once agrees with scoring each pair", {
  withr::local_seed(2)
  # Crowded masses give shared, contested and tied centroids.
  spectra <- lapply(1:40, function(i) {
    k <- sample(0:6, 1)
    data.frame(
      mz = sample(seq(100, 101, by = 0.02), k),
      intensity = sample(c(0, 1, 1, 2, 5), k, replace = TRUE)
    )
  })
  spectra[c(3, 17)] <- list(NULL)
  prepared <- lapply(spectra, .prepare_ms_spectrum)
  pairs <- utils::combn(40, 2)

  for (mz_tol in c(0.01, 0.05, 0.3)) {
    one_by_one <- apply(pairs, 2, function(p) {
      .ms_cosine_similarity(spectra[[p[[1]]]], spectra[[p[[2]]]], mz_tol)
    })
    expect_identical(
      .ms_cosine_pairs(pairs[1, ], pairs[2, ], prepared, mz_tol),
      one_by_one
    )
  }
  expect_true(anyNA(one_by_one))
})

test_that("m/z tolerance includes centroids exactly at the limit", {
  near <- .mz_neighbors(c(100, 200.5), c(99.5, 100.5, 100.75, 200), 0.5)
  expect_equal(near$query, c(1, 1, 2))
  expect_equal(near$sorted, c(1, 2, 4))
  expect_equal(near$diff, c(0.5, 0.5, 0.5))
})

test_that("the retention limit keeps rows that explain other rejections", {
  spectrum <- list(data.frame(mz = 200, intensity = 1))
  obs <- tibble::tibble(
    run_id = c("R1", "R2", "R2", "R2", "R2"),
    feature_id = c("F1", "near", "far", "polarity", "method"),
    location = c(1, 1.1, 9, 9, 9),
    ms_spectrum = rep(spectrum, 5),
    polarity = c("positive", "positive", "positive", "negative", "positive"),
    method_id = c("m1", "m1", "m1", "m1", "m2")
  )
  corr <- measure_correspondence(
    obs,
    rt_max_diff = 0.5,
    cross_method_policy = "disallow"
  )
  expect_equal(corr$edges$feature_b, c("near", "polarity", "method"))
  expect_equal(
    corr$edges$evidence_note,
    c("mutual_best_match", "polarity_mismatch", "method_incompatible")
  )
  # Polarity rules a pair out before its spectra are compared.
  expect_equal(corr$edges$ms_cosine, c(1, NA, 1))
})

test_that("a reference without a location is an error", {
  obs <- tibble::tibble(run_id = "R1", feature_id = "F1", location = 1)
  expect_error(
    measure_correspondence(
      obs,
      reference_standards = data.frame(analyte_id = "A", location = NA_real_)
    ),
    "must not be missing"
  )
})
