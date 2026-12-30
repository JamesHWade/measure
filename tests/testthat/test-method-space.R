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

test_that("a setup constrains the whole cycle including conditioning", {
  equipment <- data.frame(
    instrument_id = c("LC1", "LC2"),
    column_id = c("C18", "C8"),
    detector_id = c("UV", "MS"),
    max_flow = c(0.8, 1),
    max_temperature = c(35, 45),
    max_pressure_bar = c(120, 250),
    bar_per_flow = c(200, 250)
  )
  space <- measure_method_space(
    list(A = 0:1, B = 0:1),
    c(2, 2),
    c(2, 2),
    n_segments = 1,
    flow_bounds = c(0.5, 1),
    temperature_bounds = c(30, 45),
    equipment = equipment,
    overheads = list(conditioning_time = 1)
  )
  domain <- measure_method_domain(space, isocratic = TRUE)
  point <- list(
    instrument_id = "LC1",
    column_id = "C18",
    detector_id = "UV",
    flow_rate = 0.6,
    temperature = 35,
    fraction_0_A = 0.2
  )
  plan <- measure_method_candidate(domain, point)
  expect_identical(measure_method_feasibility(plan, space)$feasible, TRUE)
  expect_equal(plan$resources$total_solvent_volume, 1.8)
  point$column_id <- "C8"
  mismatch <- expect_error(
    measure_method_candidate(domain, point),
    class = "measure_error_infeasible_method"
  )
  expect_identical(mismatch$violations$constraint, "equipment")
  expect_identical(mismatch$violations$observed, "LC1/C8/UV")

  reported <- measure_gradient_program(
    data.frame(time = c(0, 2), flow_rate = c(0.5, 0.7), A = 0.2, B = 0.8),
    instrument_id = "LC1",
    column_id = "C18",
    detector_id = "UV",
    temperature = 40,
    conditioning_time = 1,
    conditioning_flow = 1,
    post_flush_flow = 4
  )
  violations <- tidy(measure_method_feasibility(reported, space))
  expect_setequal(
    violations$constraint,
    c(
      "max_pressure_analysis",
      "max_pressure_conditioning",
      "max_flow_conditioning",
      "max_temperature"
    )
  )
  pressure <- violations[violations$unit == "bar", ]
  expect_identical(pressure$observed, c("140", "200"))
  expect_identical(pressure$limit, rep("<= 120", 2))
})

test_that("equipment declarations reject impossible and ambiguous choices", {
  setup <- data.frame(
    instrument_id = "LC1",
    column_id = "C8",
    detector_id = "UV"
  )
  make_space <- function(equipment, ...) {
    measure_method_space(
      list(A = 0:1, B = 0:1),
      c(1, 3),
      c(1, 3),
      flow_bounds = c(0.5, 1),
      equipment = equipment,
      ...
    )
  }
  expect_error(make_space(setup, columns = "C8"), "independent")
  expect_error(make_space(rbind(setup, setup)), "unique")
  expect_error(make_space(setup[0, ]), "at least one")
  expect_error(
    make_space(transform(setup, column_id = NA_character_)),
    "column_id"
  )
  expect_error(make_space(transform(setup, max_flow = Inf)), "finite")
  expect_error(make_space(transform(setup, max_flow = 0.4)), "0.5 mL/min")
  expect_error(
    make_space(transform(setup, max_temperature = 35)),
    "temperature_bounds"
  )
  expect_error(
    make_space(
      transform(setup, max_temperature = 35),
      temperature_bounds = c(40, 50)
    ),
    "40 C"
  )
  expect_error(
    make_space(transform(setup, max_pressure_bar = 90)),
    "bar_per_flow"
  )
  expect_error(
    make_space(transform(setup, max_pressure_bar = 90, bar_per_flow = 200)),
    "pressure limit"
  )
  expect_error(
    make_space(
      setup,
      overheads = list(conditioning_time = 2),
      max_instrument_time = 2
    ),
    "minimum required occupancy"
  )
})

test_that("feasibility checks the stored recipe for the whole program", {
  space <- measure_method_space(list(A = 0:1, B = 0:1), c(1, 5), c(1, 5))
  plan <- measure_gradient_program(data.frame(time = c(0, 3), A = 0.4, B = 0.6))
  edited <- plan
  edited$schedule$A <- c(0.3, 0.5)
  expect_error(measure_method_feasibility(edited, space), "sum to 1")
  edited <- plan
  edited$schedule$duration[[2]] <- 2
  expect_error(
    measure_method_feasibility(edited, space),
    class = "measure_error_inconsistent_program"
  )
  edited <- plan
  edited$resources$total_solvent_volume <- 0.1
  expect_error(
    measure_method_feasibility(edited, space),
    class = "measure_error_inconsistent_program"
  )
  loose <- measure_gradient_program(
    data.frame(time = c(0, 3), A = 0.4, B = 0.5),
    sum_tol = 0.2
  )
  expect_identical(
    tidy(measure_method_feasibility(loose, space))$constraint,
    "solvent_sum"
  )
})
