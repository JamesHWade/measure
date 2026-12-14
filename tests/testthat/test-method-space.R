test_that("method spaces retain resource ceilings and declared volume units", {
  space <- measure_method_space(
    solvent_bounds = list(A = c(0.5, 0.9), B = c(0.1, 0.5)),
    runtime_bounds = c(5, 10),
    segment_duration_bounds = c(5, 10),
    n_segments = 1L,
    flow_bounds = c(0.5, 1),
    max_instrument_time = 8,
    max_solvent_volume = 8
  )

  expect_equal(space$max_instrument_time, 8)
  expect_equal(space$max_solvent_volume, 8)
  expect_equal(space$volume_unit, "mL")
  expect_output(print(space), "Max instrument time: 8 min")
  expect_output(print(space), "Max solvent volume: 8 mL")
})

test_that("method space input validation rejects malformed declarations", {
  expect_snapshot(error = TRUE, {
    measure_method_space(
      solvent_bounds = list(time = c(0.1, 0.9), B = c(0.1, 0.9)),
      runtime_bounds = c(5, 10),
      segment_duration_bounds = c(5, 10)
    )
  })
  expect_snapshot(error = TRUE, {
    measure_method_space(
      solvent_bounds = list(A = c(0.1, 0.9), B = c(0.1, 0.9)),
      runtime_bounds = c(5, 10),
      segment_duration_bounds = c(5, 10),
      n_segments = 1.5
    )
  })
  expect_snapshot(error = TRUE, {
    measure_method_space(
      solvent_bounds = list(A = c(0.1, 0.9), B = c(0.1, 0.9)),
      runtime_bounds = c(5, 10),
      segment_duration_bounds = c(5, 10),
      overheads = list(pre_flush_time = c(1, 2))
    )
  })
  expect_snapshot(error = TRUE, {
    measure_method_space(
      solvent_bounds = list(A = c(0.1, 0.9), B = c(0.1, 0.9)),
      runtime_bounds = c(5, 10),
      segment_duration_bounds = c(5, 10),
      overheads = list(unknown_time = 1)
    )
  })
})

test_that("method space rejects budgets below unavoidable requirements", {
  expect_snapshot(error = TRUE, {
    measure_method_space(
      solvent_bounds = list(A = c(0.1, 0.9), B = c(0.1, 0.9)),
      runtime_bounds = c(5, 10),
      segment_duration_bounds = c(5, 10),
      max_instrument_time = 4
    )
  })
  expect_snapshot(error = TRUE, {
    measure_method_space(
      solvent_bounds = list(A = c(0.1, 0.9), B = c(0.1, 0.9)),
      runtime_bounds = c(5, 10),
      segment_duration_bounds = c(5, 10),
      flow_bounds = c(1, 2),
      max_solvent_volume = 4
    )
  })
})

test_that("feasibility reports active overhead flow and composition by phase", {
  space <- measure_method_space(
    solvent_bounds = list(A = c(0.2, 0.8), B = c(0.2, 0.8)),
    runtime_bounds = c(5, 10),
    segment_duration_bounds = c(5, 10),
    flow_bounds = c(0.5, 1),
    n_segments = 1L
  )
  program <- measure_gradient_program(
    tibble::tibble(
      time = c(0, 5),
      A = c(0.5, 0.5),
      B = c(0.5, 0.5)
    ),
    flow_rate = 0.8,
    pre_flush_time = 1,
    pre_flush_flow = 2,
    pre_flush_composition = c(A = 1, B = 0),
    post_flush_time = 1,
    post_flush_flow = 2,
    post_flush_composition = c(A = 1, B = 0),
    equilibration_time = 0,
    equilibration_flow = 2,
    equilibration_composition = c(A = 1, B = 0)
  )

  result <- measure_method_feasibility(program, space)
  violations <- tidy(result)
  expect_false(result$feasible)
  expect_equal(sum(violations$constraint == "flow_rate"), 2L)
  expect_equal(sum(violations$constraint == "solvent_A"), 2L)
  expect_equal(sum(violations$constraint == "solvent_B"), 2L)
  expect_true(all(grepl("pre_flush|post_flush", violations$message)))

  inactive <- measure_gradient_program(
    tibble::tibble(
      time = c(0, 5),
      A = c(0.5, 0.5),
      B = c(0.5, 0.5)
    ),
    flow_rate = 0.8,
    pre_flush_composition = c(A = 1, B = 0),
    pre_flush_flow = 2
  )
  expect_true(measure_method_feasibility(inactive, space)$feasible)
})

test_that("resource ceilings include overheads but exclude detector delay", {
  space <- measure_method_space(
    solvent_bounds = list(A = c(0.5, 0.5), B = c(0.5, 0.5)),
    runtime_bounds = c(5, 5),
    segment_duration_bounds = c(5, 5),
    n_segments = 1L,
    flow_bounds = c(1, 1),
    max_instrument_time = 6,
    max_solvent_volume = 6
  )
  program <- measure_gradient_program(
    tibble::tibble(
      time = c(0, 5),
      A = c(0.5, 0.5),
      B = c(0.5, 0.5)
    ),
    flow_rate = 1,
    post_flush_time = 1,
    detector_delay = 100
  )
  expect_true(measure_method_feasibility(program, space)$feasible)

  over_budget <- measure_gradient_program(
    tibble::tibble(
      time = c(0, 5),
      A = c(0.5, 0.5),
      B = c(0.5, 0.5)
    ),
    flow_rate = 1,
    post_flush_time = 2
  )
  result <- measure_method_feasibility(over_budget, space)
  expect_false(result$feasible)
  expect_setequal(
    tidy(result)$constraint,
    c("max_instrument_time", "max_solvent_volume")
  )
})

test_that("volume budget diagnostics identify both declared volume units", {
  space <- measure_method_space(
    solvent_bounds = list(A = c(0.5, 0.5), B = c(0.5, 0.5)),
    runtime_bounds = c(5, 5),
    segment_duration_bounds = c(5, 5),
    n_segments = 1L,
    flow_bounds = c(1, 1),
    max_solvent_volume = 5
  )
  program <- measure_gradient_program(
    tibble::tibble(
      time = c(0, 5),
      A = c(0.5, 0.5),
      B = c(0.5, 0.5)
    ),
    flow_rate = 1000,
    flow_unit = "uL/min"
  )

  violations <- tidy(measure_method_feasibility(program, space))
  volume_violation <- violations[violations$constraint == "volume_unit", ]
  expect_equal(volume_violation$observed, "uL")
  expect_equal(volume_violation$limit, "mL")
  expect_match(volume_violation$message, "uL.*mL")
})

test_that("sampler honors resource ceilings at inclusive boundaries", {
  space <- measure_method_space(
    solvent_bounds = list(A = c(0.5, 0.5), B = c(0.5, 0.5)),
    runtime_bounds = c(5, 5),
    segment_duration_bounds = c(5, 5),
    n_segments = 1L,
    flow_bounds = c(1, 1),
    overheads = list(detector_delay = 10),
    max_instrument_time = 5,
    max_solvent_volume = 5
  )
  design <- measure_method_sample(
    space,
    n = 1L,
    strategy = "isocratic_scouting",
    seed = 1L
  )

  expect_equal(design$programs[[1]]$resources$total_instrument_time, 5)
  expect_equal(design$programs[[1]]$resources$total_solvent_volume, 5)
  expect_true(design$programs[[1]]$resources$detector_delay == 10)
  expect_true(all(design$summary$feasible))
})

test_that("feasibility rejects non-finite tolerances", {
  space <- measure_method_space(
    solvent_bounds = list(A = c(0.5, 0.5), B = c(0.5, 0.5)),
    runtime_bounds = c(5, 5),
    segment_duration_bounds = c(5, 5),
    n_segments = 1L
  )
  program <- measure_gradient_program(
    tibble::tibble(
      time = c(0, 5),
      A = c(0.5, 0.5),
      B = c(0.5, 0.5)
    )
  )
  expect_snapshot(
    error = TRUE,
    measure_method_feasibility(program, space, tol = Inf)
  )
  expect_snapshot(
    error = TRUE,
    measure_method_feasibility(program, space, tol = -1)
  )
})

test_that("unit mismatches do not create spurious numerical violations", {
  space <- measure_method_space(
    list(A = c(0, 1), B = c(0, 1)),
    c(1, 2),
    c(1, 2),
    max_instrument_time = 2,
    max_solvent_volume = 2
  )
  program <- measure_gradient_program(
    data.frame(time = c(0, 60), A = 0.5, B = 0.5),
    flow_rate = 1000,
    time_unit = "s",
    flow_unit = "uL/min"
  )
  checks <- measure_method_feasibility(program, space)
  expect_setequal(
    tidy(checks)$constraint,
    c("time_unit", "flow_unit", "volume_unit")
  )
})
