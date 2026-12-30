# ==============================================================================
# Tests for measure_gradient_program(), measure_method_space(),
# measure_method_feasibility(), and measure_method_sample() (#92)
# ==============================================================================

test_that("measure_gradient_program supports equivalent time and duration forms with exact solvent use", {
  # Non-monotonic 3-solvent gradient with hold, ramp-up, ramp-down, and variable flow
  prog_time <- tibble::tibble(
    time = c(0, 2, 6, 8, 10),
    flow_rate = c(0.5, 0.5, 1.0, 1.0, 0.5),
    A = c(0.80, 0.80, 0.20, 0.50, 0.80),
    B = c(0.15, 0.15, 0.60, 0.40, 0.15),
    C = c(0.05, 0.05, 0.20, 0.10, 0.05)
  )
  g_time <- measure_gradient_program(
    prog_time,
    temperature = 35,
    pre_flush_time = 1.0,
    post_flush_time = 2.0,
    equilibration_time = 3.0,
    detector_delay = 0.25,
    column_id = "C18-100",
    detector_id = "DAD",
    method_id = "M-NONMONO",
    method_revision = "grad-v1"
  )

  expect_s3_class(g_time, "measure_gradient_program")
  expect_true(is_measure_gradient_program(g_time))
  expect_false(is_measure_gradient_program(list()))
  expect_false(g_time$resources$is_isocratic)
  expect_output(print(g_time), "piecewise_linear")

  # Lossless round-trip to duration representation and back
  dur_tbl <- as_gradient_durations(g_time)
  expect_equal(dur_tbl$duration, c(0, 2, 4, 2, 2))
  g_dur <- measure_gradient_program(
    dur_tbl,
    temperature = 35,
    pre_flush_time = 1.0,
    post_flush_time = 2.0,
    equilibration_time = 3.0,
    detector_delay = 0.25,
    column_id = "C18-100",
    detector_id = "DAD",
    method_id = "M-NONMONO",
    method_revision = "grad-v1"
  )

  expect_equal(
    as_gradient_times(g_dur),
    as_gradient_times(g_time),
    tolerance = 1e-12
  )
  expect_equal(
    g_dur$resources$analytical_solvent,
    g_time$resources$analytical_solvent,
    tolerance = 1e-12
  )
  expect_equal(
    g_dur$resources$total_solvent_volume,
    g_time$resources$total_solvent_volume,
    tolerance = 1e-12
  )

  # Independent exact numerical check of variable-flow quadratic integral via stats::integrate
  for (nm in c("A", "B", "C")) {
    expected_ana <- 0
    for (k in seq_len(nrow(prog_time) - 1L)) {
      t0 <- prog_time$time[[k]]
      t1 <- prog_time$time[[k + 1L]]
      f0 <- prog_time$flow_rate[[k]]
      f1 <- prog_time$flow_rate[[k + 1L]]
      c0 <- prog_time[[nm]][[k]]
      c1 <- prog_time[[nm]][[k + 1L]]
      seg_int <- stats::integrate(
        function(u) {
          alpha <- (u - t0) / (t1 - t0)
          (f0 + alpha * (f1 - f0)) * (c0 + alpha * (c1 - c0))
        },
        lower = t0,
        upper = t1
      )$value
      expected_ana <- expected_ana + seg_int
    }
    expect_equal(
      g_time$resources$analytical_solvent[[nm]],
      expected_ana,
      tolerance = 1e-10
    )
  }

  # Timeline separates analytical runtime from overheads
  expect_equal(g_time$resources$analytical_runtime, 10)
  expect_equal(g_time$resources$overhead_time, 6)
  expect_equal(g_time$resources$total_instrument_time, 16)
  expect_equal(g_time$resources$detector_delay, 0.25)

  # Total solvent sum equals sum of flow integrals across analytical + overheads
  # Pre-flush (1 min @ 0.5) + post-flush (2 min @ 0.5) + eq (3 min @ 0.5) = 3.0 mL overhead
  expect_equal(sum(g_time$resources$overhead_solvent), 3.0, tolerance = 1e-12)
  expect_equal(
    sum(g_time$resources$total_solvent),
    g_time$resources$total_solvent_volume,
    tolerance = 1e-12
  )

  res_tbl <- tidy(g_time, type = "resources")
  expect_equal(res_tbl$total_instrument_time, 16)

  skip_if_not_installed("ggplot2")
  expect_s3_class(ggplot2::autoplot(g_time), "ggplot")
})

test_that("measure_method_space rejects impossible spaces and diagnoses every violation", {
  # Impossible solvent bounds (cannot sum to 1)
  expect_error(
    measure_method_space(
      solvent_bounds = list(A = c(0.6, 0.9), B = c(0.5, 0.9)),
      runtime_bounds = c(5, 15),
      segment_duration_bounds = c(1, 10)
    ),
    "Impossible solvent space"
  )

  # Impossible runtime vs segment durations
  expect_error(
    measure_method_space(
      solvent_bounds = list(A = c(0.1, 0.9), B = c(0.1, 0.9)),
      runtime_bounds = c(5, 8),
      segment_duration_bounds = c(5, 10),
      n_segments = c(2L, 3L)
    ),
    "Impossible runtime space"
  )

  space <- measure_method_space(
    solvent_bounds = list(A = c(0.10, 0.95), B = c(0.05, 0.90)),
    runtime_bounds = c(5, 15),
    segment_duration_bounds = c(1, 10),
    n_segments = c(1L, 3L),
    flow_bounds = c(0.3, 1.0),
    temperature_bounds = c(25, 45),
    max_gradient_slope = 0.20,
    columns = c("C18", "Phenyl")
  )
  expect_true(is_measure_method_space(space))
  expect_output(print(space), "measure_method_space")

  # Feasible program
  good <- measure_gradient_program(
    tibble::tibble(
      time = c(0, 4, 10),
      A = c(0.90, 0.50, 0.20),
      B = c(0.10, 0.50, 0.80)
    ),
    flow_rate = 0.6,
    temperature = 35,
    column_id = "C18"
  )
  f_good <- measure_method_feasibility(good, space)
  expect_true(f_good$feasible)
  expect_equal(f_good$n_violations, 0L)
  expect_output(print(f_good), "FEASIBLE")

  # Infeasible program violating runtime, flow, solvent bounds, slope, temperature, and column
  bad <- measure_gradient_program(
    tibble::tibble(
      time = c(0, 1, 20),
      A = c(0.99, 0.10, 0.05),
      B = c(0.01, 0.90, 0.95)
    ),
    flow_rate = 1.5,
    temperature = 60,
    column_id = "HILIC"
  )
  f_bad <- measure_method_feasibility(bad, space)
  expect_false(f_bad$feasible)
  viols <- tidy(f_bad)
  expect_true(all(
    c(
      "analytical_runtime",
      "segment_duration",
      "flow_rate",
      "solvent_A",
      "solvent_B",
      "max_gradient_slope",
      "temperature",
      "column_id"
    ) %in%
      viols$constraint
  ))
  expect_output(print(f_bad), "INFEASIBLE")
})

test_that("measure_method_sample reproducibly generates distinct feasible programs", {
  space <- measure_method_space(
    solvent_bounds = list(
      A = c(0.10, 0.90),
      B = c(0.05, 0.85),
      C = c(0.0, 0.30)
    ),
    runtime_bounds = c(6, 18),
    segment_duration_bounds = c(2, 10),
    n_segments = c(2L, 3L),
    flow_bounds = c(0.4, 1.0),
    temperature_bounds = c(30, 45),
    max_gradient_slope = 0.25,
    columns = c("C18", "C8"),
    overheads = list(
      pre_flush_time = 0.5,
      post_flush_time = 1.5,
      equilibration_time = 2.0
    )
  )

  d1 <- measure_method_sample(
    space,
    n = 6L,
    strategy = "random_gradient",
    seed = 42L
  )
  d2 <- measure_method_sample(
    space,
    n = 6L,
    strategy = "random_gradient",
    seed = 42L
  )
  expect_identical(tidy(d1), tidy(d2))
  expect_equal(nrow(tidy(d1)), 6L)
  expect_equal(d1$provenance$seed, 42L)
  expect_output(print(d1), "random_gradient")

  # Every sampled candidate must pass feasibility and carry declared overheads
  for (p in d1$programs) {
    expect_true(measure_method_feasibility(p, space)$feasible)
    expect_equal(p$resources$overhead_time, 4.0)
  }

  # Isocratic scouting generates isocratic feasible programs
  iso_space <- measure_method_space(
    solvent_bounds = list(A = c(0.20, 0.80), B = c(0.20, 0.80)),
    runtime_bounds = c(5, 10),
    segment_duration_bounds = c(5, 10),
    n_segments = 1L,
    flow_bounds = c(0.5, 1.0)
  )
  d_iso <- measure_method_sample(
    iso_space,
    n = 4L,
    strategy = "isocratic_scouting",
    seed = 7L
  )
  expect_true(all(tidy(d_iso)$is_isocratic))
  expect_true(all(vapply(
    d_iso$programs,
    function(p) measure_method_feasibility(p, iso_space)$feasible,
    logical(1)
  )))
})

test_that("measure_gradient_program reconciles time_unit and flow_unit and rejects incompatible units", {
  # 60 s analytical + 30 s post-flush at 1 mL/min = 1.0 mL analytical + 0.5 mL overhead = 1.5 mL
  g_sec <- measure_gradient_program(
    tibble::tibble(time = c(0, 60), A = c(0.8, 0.8), B = c(0.2, 0.2)),
    flow_rate = 1.0,
    time_unit = "s",
    flow_unit = "mL/min",
    post_flush_time = 30
  )
  expect_equal(
    g_sec$resources$analytical_solvent[["A"]],
    0.8,
    tolerance = 1e-12
  )
  expect_equal(
    g_sec$resources$analytical_solvent[["B"]],
    0.2,
    tolerance = 1e-12
  )
  expect_equal(sum(g_sec$resources$overhead_solvent), 0.5, tolerance = 1e-12)
  expect_equal(g_sec$resources$total_solvent_volume, 1.5, tolerance = 1e-12)

  expect_error(
    measure_gradient_program(
      tibble::tibble(time = c(0, 10), A = c(0.5, 0.5), B = c(0.5, 0.5)),
      flow_rate = 1.0,
      time_unit = "ticks",
      flow_unit = "mL/min"
    ),
    "Cannot reconcile"
  )
  expect_error(
    measure_gradient_program(
      tibble::tibble(time = c(0, 10), A = c(0.5, 0.5), B = c(0.5, 0.5)),
      flow_rate = 1.0,
      flow_unit = "mL"
    ),
    "Incompatible"
  )
})

test_that("measure_method_space rejects integer-infeasible segment counts", {
  # Only k=1 (runtime 2) and k=2 (runtime 4) are possible; runtime 3 is impossible!
  expect_error(
    measure_method_space(
      solvent_bounds = list(A = c(0.1, 0.9), B = c(0.1, 0.9)),
      runtime_bounds = c(3, 3),
      segment_duration_bounds = c(2, 2),
      n_segments = c(1L, 2L)
    ),
    "no allowed integer segment count"
  )
})

test_that("measure_gradient_program records Inf max_gradient_slope on instantaneous steps", {
  step_grad <- measure_gradient_program(
    tibble::tibble(
      time = c(0, 5, 5, 10),
      A = c(0.9, 0.9, 0.1, 0.1),
      B = c(0.1, 0.1, 0.9, 0.9)
    ),
    flow_rate = 1.0,
    allow_step = TRUE
  )
  expect_true(is.infinite(step_grad$resources$max_gradient_slope))
  expect_equal(
    step_grad$resources$analytical_solvent[["A"]],
    5.0,
    tolerance = 1e-12
  )
  expect_equal(
    step_grad$resources$analytical_solvent[["B"]],
    5.0,
    tolerance = 1e-12
  )

  space <- measure_method_space(
    solvent_bounds = list(A = c(0.05, 0.95), B = c(0.05, 0.95)),
    runtime_bounds = c(5, 15),
    segment_duration_bounds = c(1, 10),
    n_segments = c(1L, 4L),
    flow_bounds = c(0.5, 1.5),
    max_gradient_slope = 0.5
  )
  feas <- measure_method_feasibility(step_grad, space)
  expect_false(feas$feasible)
  expect_true("max_gradient_slope" %in% tidy(feas)$constraint)

  # Active overhead phase flow exceeding flow_bounds must fail feasibility
  ov_fast <- measure_gradient_program(
    tibble::tibble(time = c(0, 10), A = c(0.8, 0.2), B = c(0.2, 0.8)),
    flow_rate = 0.8,
    pre_flush_time = 1.0,
    pre_flush_flow = 5.0
  )
  feas_ov <- measure_method_feasibility(ov_fast, space)
  expect_false(feas_ov$feasible)
  expect_true("flow_rate" %in% tidy(feas_ov)$constraint)

  # Active overhead phase composition exceeding solvent_bounds must fail feasibility
  ov_comp <- measure_gradient_program(
    tibble::tibble(time = c(0, 10), A = c(0.5, 0.5), B = c(0.5, 0.5)),
    flow_rate = 0.8,
    pre_flush_time = 1.0,
    pre_flush_composition = c(A = 1.0, B = 0.0)
  )
  feas_ov_comp <- measure_method_feasibility(ov_comp, space)
  expect_false(feas_ov_comp$feasible)
  expect_true(all(
    c("solvent_A", "solvent_B") %in% tidy(feas_ov_comp)$constraint
  ))

  # Inactive (zero-duration) overhead composition does not violate solvent_bounds
  ov_inactive <- measure_gradient_program(
    tibble::tibble(time = c(0, 10), A = c(0.5, 0.5), B = c(0.5, 0.5)),
    flow_rate = 0.8,
    pre_flush_time = 0.0,
    pre_flush_composition = c(A = 1.0, B = 0.0)
  )
  expect_true(measure_method_feasibility(ov_inactive, space)$feasible)
})

test_that("solvent use is traceable to each phase in the declared volume unit", {
  program <- measure_gradient_program(
    data.frame(
      duration = c(0, 120),
      flow_rate = c(1000, 3000),
      B = c(0.8, 0.2),
      A = c(0.2, 0.8)
    ),
    time_unit = "s",
    flow_unit = "uL/min",
    pre_flush_time = 30,
    pre_flush_flow = 400,
    pre_flush_composition = c(A = 1, B = 0),
    post_flush_time = 60,
    equilibration_flow = 900,
    detector_delay = 10
  )
  usage <- tidy(program, "solvent")
  expect_identical(
    unique(usage$phase),
    c("pre_flush", "analysis", "post_flush", "equilibration")
  )
  expect_identical(usage$solvent, rep(c("B", "A"), 4))
  expect_equal(usage$duration, rep(c(30, 120, 60, 0), each = 2))
  expect_equal(usage$volume, c(0, 200, 1800, 2200, 600, 2400, 0, 0))
  expect_identical(unique(usage$volume_unit), "uL")
  expect_equal(sum(usage$volume), program$resources$total_solvent_volume)
  expect_equal(program$resources$total_instrument_time, 210)
  expect_identical(tidy(program, "resources")$volume_unit, "uL")

  # Older saved programs keep the volume unit in their flow declaration.
  program$metadata$volume_unit <- NULL
  expect_identical(tidy(program, "solvent"), usage)
  expect_identical(tidy(program, "resources")$volume_unit, "uL")
})

test_that("ambiguous solvent columns cannot overwrite phase or schedule fields", {
  input <- data.frame(time = 0:1, phase = 0.5, A = 0.5)
  expect_snapshot(error = TRUE, measure_gradient_program(input))
  expect_snapshot(
    error = TRUE,
    measure_gradient_program(input, solvent_cols = c("A", "A"))
  )
  names(input)[2] <- "B"
  expect_snapshot(
    error = TRUE,
    measure_gradient_program(
      input,
      pre_flush_composition = c(A = 0.5, A = 0, B = 0.5)
    )
  )
})

test_that("invalid resource arithmetic cannot produce a feasible program", {
  expect_snapshot(
    error = TRUE,
    measure_gradient_program(
      data.frame(duration = c(0, 1e18, 1), A = 1)
    )
  )
  expect_snapshot(
    error = TRUE,
    measure_gradient_program(
      data.frame(time = 0:2, A = 1),
      flow_rate = 1e308
    )
  )
  expect_snapshot(
    error = TRUE,
    measure_gradient_program(
      data.frame(time = 0:1, A = -1e-8, B = 1)
    )
  )
})

test_that("a tight budget can leave just one feasible flow and runtime", {
  space <- measure_method_space(
    solvent_bounds = list(A = c(0.2, 0.8), B = c(0.2, 0.8)),
    runtime_bounds = c(60, 180),
    segment_duration_bounds = c(40, 90),
    n_segments = 1:2,
    flow_bounds = c(0.5, 1),
    overheads = list(post_flush_time = 30, detector_delay = 60),
    time_unit = "s",
    flow_unit = "mL/min",
    max_solvent_volume = 0.75
  )
  initial <- measure_method_sample(space, 2, seed = 92, max_attempts = 2)
  design <- measure_method_extend(initial, 1, max_attempts = 3)
  expect_equal(design$summary$flow_rate, rep(0.5, 3))
  expect_equal(design$summary$total_instrument_time, rep(90, 3))
  expect_equal(design$summary$total_solvent_volume, rep(0.75, 3))
  expect_identical(design$provenance$n_attempts, 3L)
})

test_that("conditioning has independent timing, flow and solvent accounting", {
  program <- measure_gradient_program(
    data.frame(duration = c(0, 60), A = 0.5, B = 0.5),
    time_unit = "s",
    flow_unit = "mL/min",
    pre_flush_time = 15,
    conditioning_time = 30,
    conditioning_flow = 2,
    conditioning_composition = c(B = 0.25, A = 0.75),
    post_flush_time = 15,
    equilibration_time = 30,
    detector_delay = 10
  )
  usage <- tidy(program, "solvent")
  expect_identical(
    unique(usage$phase),
    c(
      "pre_flush",
      "conditioning",
      "analysis",
      "post_flush",
      "equilibration"
    )
  )
  expect_equal(usage$volume[usage$phase == "conditioning"], c(0.75, 0.25))
  expect_equal(program$resources$total_solvent, c(A = 1.75, B = 1.25))
  expect_equal(program$resources$total_instrument_time, 150)
  expect_equal(program$resources$detector_delay, 10)
  expect_equal(sum(usage$volume), 3)
})
