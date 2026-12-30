test_that("absolute and duration suggestions produce the same mixed method", {
  space <- measure_method_space(
    list(A = c(0.1, 0.9), B = c(0, 0.8), C = c(0.1, 0.2)),
    c(4, 6),
    c(1, 3),
    n_segments = 3,
    flow_bounds = c(0.5, 1),
    temperature_bounds = c(25, 40),
    max_gradient_slope = 0.3,
    columns = c("C8", "C18"),
    detectors = "UV",
    overheads = list(
      pre_flush_time = 0.5,
      conditioning_time = 1,
      post_flush_time = 1,
      equilibration_time = 0.5,
      detector_delay = 0.1
    ),
    max_instrument_time = 9,
    max_solvent_volume = 8
  )
  durations <- measure_method_domain(space)
  times <- measure_method_domain(space, representation = "time")
  expect_identical(times$bounds$time_3, c(4, 6))
  expect_identical(times$units[["time_2"]], "min")
  expect_identical(durations$units[["flow_rate"]], "mL/min")
  expect_identical(durations$fixed$detector_id, "UV")
  expect_identical(durations$choices$column_id, c("C8", "C18"))
  common <- list(
    fraction_0_A = 0.7,
    fraction_0_B = 0.2,
    fraction_1_A = 0.7,
    fraction_1_B = 0.2,
    fraction_2_A = 0.1,
    fraction_2_B = 0.8,
    fraction_3_A = 0.7,
    fraction_3_B = 0.2,
    flow_rate = 1,
    column_id = "C8",
    temperature = 40
  )
  point <- c(list(duration_1 = 1, duration_2 = 2, duration_3 = 2), common)
  plan <- measure_method_candidate(durations, point, method_id = "M1")
  absolute <- measure_method_candidate(
    times,
    c(list(time_1 = 1, time_2 = 3, time_3 = 5), common)
  )

  expect_s3_class(plan, "measure_gradient_program")
  expect_identical(tidy(plan), tidy(absolute))
  expect_identical(plan$resources, absolute$resources)
  expect_equal(plan$schedule$C, rep(0.1, 4), tolerance = 1e-14)
  expect_equal(plan$resources$total_instrument_time, 8)
  expect_equal(plan$resources$total_solvent_volume, 8)
  expect_equal(plan$resources$max_gradient_slope, 0.3)
  expect_identical(plan$metadata$optimizer$parameters, point)
  expect_identical(plan$metadata$optimizer$representation, "duration")
  expect_identical(absolute$metadata$optimizer$representation, "time")
  expect_identical(plan$metadata$detector_id, "UV")
  expect_identical(
    measure_method_candidate(
      durations,
      plan$metadata$optimizer$parameters,
      "M1"
    ),
    plan
  )

  reported <- measure_gradient_program(
    as_gradient_times(plan),
    temperature = 40,
    column_id = "C8",
    detector_id = "UV",
    pre_flush_time = 0.5,
    conditioning_time = 3,
    post_flush_time = 1,
    equilibration_time = 0.5,
    detector_delay = 0.1
  )
  review <- measure_separation_objectives(
    data.frame(location = c(1, 2), width = 0.4),
    method_space = space,
    intended_program = plan,
    method_program = reported
  )
  expect_identical(review$method$intended_program, plan)
  expect_identical(review$method$program, reported)
  expect_identical(review$summary$method_feasible, FALSE)
  expect_setequal(
    tidy(review$feasibility)$constraint,
    c("max_instrument_time", "max_solvent_volume")
  )
})

test_that("backend support is checked before requesting a suggestion", {
  space <- measure_method_space(
    list(A = 0:1, B = 0:1),
    c(2, 4),
    c(1, 2),
    n_segments = c(1, 3),
    detectors = c("UV", "MS"),
    max_instrument_time = 2
  )
  expect_error(
    measure_method_domain(space),
    class = "measure_error_method_backend"
  )
  expect_error(
    measure_method_domain(space, 2, backend = "continuous"),
    "detector_id",
    class = "measure_error_method_backend"
  )
  expect_error(measure_method_domain(space, 3), "No 3-segment program")
  domain <- measure_method_domain(space, 2, isocratic = TRUE)
  expect_named(domain$bounds, c("fraction_0_A", "flow_rate"))
  expect_named(domain$fixed, c("duration_1", "duration_2"))
  plan <- measure_method_candidate(
    domain,
    list(fraction_0_A = 0.25, flow_rate = 1, detector_id = "MS")
  )
  expect_equal(plan$schedule$B, rep(0.75, 3))
  expect_identical(plan$resources$is_isocratic, TRUE)
  expect_identical(plan$metadata$detector_id, "MS")

  fixed <- measure_method_space(
    list(A = c(0, 0), B = c(1, 1)),
    c(2, 2),
    c(2, 2),
    n_segments = 1,
    flow_bounds = c(0.5, 0.5),
    columns = "C8"
  )
  domain <- measure_method_domain(fixed, backend = "continuous")
  expect_length(domain$bounds, 0)
  expect_identical(
    measure_method_candidate(domain, list())$metadata$column_id,
    "C8"
  )
})

test_that("the candidate gate rejects malformed and jointly infeasible suggestions", {
  space <- measure_method_space(
    list(A = 0:1, B = 0:1, C = c(0.1, 0.3)),
    c(2, 4),
    c(1, 3),
    n_segments = 2,
    max_gradient_slope = 0.1,
    max_solvent_volume = 3
  )
  domain <- measure_method_domain(space, representation = "time")
  point <- list(
    time_1 = 1,
    time_2 = 4,
    flow_rate = 1,
    fraction_0_A = 0.8,
    fraction_0_B = 0.1,
    fraction_1_A = 0.2,
    fraction_1_B = 0.3,
    fraction_2_A = 0.5,
    fraction_2_B = 0.4
  )
  error <- expect_error(
    measure_method_candidate(domain, point),
    class = "measure_error_infeasible_method"
  )
  expect_setequal(
    error$violations$constraint,
    c("solvent_C", "max_gradient_slope", "max_solvent_volume")
  )
  expect_setequal(error$violations$unit, c("fraction", "fraction/min", "mL"))

  for (bad in list(
    point[-1],
    c(point, list(time_1 = 1)),
    c(point, list(reaction_time = 3)),
    utils::modifyList(point, list(flow_rate = Inf)),
    utils::modifyList(point, list(time_1 = 4)),
    utils::modifyList(point, list(fraction_0_B = 0.8))
  )) {
    expect_error(
      measure_method_candidate(domain, bad),
      class = "measure_error_method_parameters"
    )
  }
  domain$fixed$time_1 <- 3
  expect_error(measure_method_candidate(domain, point), "Rebuild the domain")
})

test_that("a fixed final solvent leaves another channel to balance the mixture", {
  space <- measure_method_space(
    list(A = 0:1, B = 0:1, C = c(0.1, 0.1)),
    c(2, 3),
    c(2, 3),
    n_segments = 1,
    flow_bounds = c(0.5, 1),
    temperature_bounds = c(30, 50),
    equipment = data.frame(
      instrument_id = "LC",
      column_id = "C8",
      detector_id = "UV",
      max_pressure_bar = 100,
      bar_per_flow = 200,
      max_temperature = 30
    )
  )
  domain <- measure_method_domain(
    space,
    isocratic = TRUE,
    backend = "continuous"
  )
  expect_named(domain$bounds, c("duration_1", "fraction_0_A"))
  expect_identical(domain$balance_solvent, "B")
  expect_identical(domain$fixed$temperature, 30)
  expect_identical(domain$fixed$flow_rate, 0.5)
  plan <- measure_method_candidate(
    domain,
    list(duration_1 = 2, fraction_0_A = 0.3)
  )
  expect_equal(plan$schedule$B, c(0.6, 0.6))
  expect_equal(plan$schedule$C, c(0.1, 0.1))
})

test_that("exact runtimes and mixtures do not require an exact optimizer hit", {
  space <- measure_method_space(
    list(A = c(0.6, 0.9), B = c(0.4, 0.9)),
    c(6, 6),
    c(1, 4),
    n_segments = 3,
    flow_bounds = c(0.5, 0.5)
  )
  domain <- measure_method_domain(space)
  expect_named(domain$bounds, c("duration_1", "duration_2"))
  plan <- measure_method_candidate(domain, list(duration_1 = 2, duration_2 = 1))
  expect_equal(plan$schedule$duration, c(0, 2, 1, 3))
  expect_equal(plan$schedule$A, rep(0.6, 4))
  expect_equal(plan$schedule$B, rep(0.4, 4))
  expect_identical(plan$metadata$optimizer$fixed_runtime, 6)
  expect_error(
    measure_method_candidate(domain, list(duration_1 = 4, duration_2 = 3)),
    class = "measure_error_method_parameters"
  )
})

test_that("nonpositive flow is diagnosed before building the executable method", {
  space <- measure_method_space(
    list(A = c(0.5, 0.5), B = c(0.5, 0.5)),
    c(1, 1),
    c(1, 1),
    n_segments = 1,
    flow_unit = "uL/min"
  )
  expect_error(
    measure_method_candidate(measure_method_domain(space), list(flow_rate = 0)),
    "uL/min",
    class = "measure_error_method_parameters"
  )
})
