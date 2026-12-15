retention_program <- function(...) {
  args <- list(
    program = data.frame(time = c(0, 5), A = 0.75, B = 0.25),
    flow_rate = 0.5,
    temperature = 25,
    detector_delay = 0.125,
    column_id = "C18",
    instrument_id = "LC-1",
    method_id = "isocratic",
    method_revision = "v3"
  )
  changes <- list(...)
  args[names(changes)] <- changes
  do.call(measure_gradient_program, args)
}

test_that("retention time is reported on the acquisition clock in minutes", {
  program <- retention_program(post_flush_time = 8, equilibration_time = 4)
  method <- measure_retention_method(program, "B", "water-ACN", 0.5, 2)
  # ln k = 2 - 8 * 0.25 = 0 throughout this run.
  peak <- measure_retention_time(method, 2, 8)
  expect_equal(peak$retention_time, 1.125)
  expect_identical(peak$method_id, "isocratic")
  expect_identical(peak$method_revision, "v3")
  expect_identical(peak$model, "lss/1")
  expect_identical(peak$time_unit, "min")
  expect_identical(peak$status, "eluted")
  expect_identical(method$program, program)

  late <- measure_retention_time(method, log(10), 0)
  expect_identical(late$window_end, 5)
  expect_identical(late$status, "not_eluted")
  expect_identical(late$retention_time, NA_real_)
})

test_that("the analytical schedule determines retention regardless of representation", {
  program <- retention_program(
    program = data.frame(time = c(0, 2, 5), A = c(1, 0.5, 0), B = c(0, 0.5, 1))
  )
  alternate <- retention_program(
    program = as_gradient_durations(program)[c(
      "duration",
      "B",
      "flow_rate",
      "A"
    )]
  )
  run <- function(program) {
    method <- measure_retention_method(program, "B", "water-ACN", 0.5, 0.2)
    measure_retention_time(method, 3, 8)
  }
  expect_identical(run(program), run(alternate))
  expect_identical(run(program)$status, "eluted")
})

test_that("methods reject physically incompatible programs and undeclared context", {
  build <- function(...) {
    measure_retention_method(retention_program(...), "B", "water-ACN", 0.5, 0)
  }
  expect_snapshot(error = TRUE, build(temperature = NULL))
  expect_snapshot(error = TRUE, build(column_id = NULL))
  expect_snapshot(error = TRUE, build(instrument_id = " "))
  expect_snapshot(error = TRUE, build(method_id = NULL))
  expect_snapshot(error = TRUE, build(time_unit = "s"))
  expect_snapshot(error = TRUE, build(flow_unit = "uL/min"))
  expect_snapshot(error = TRUE, build(temp_unit = "K"))
  expect_snapshot(
    error = TRUE,
    build(
      program = data.frame(time = 0:1, A = 0.6, B = 0.2, C = 0.2)
    )
  )
  expect_snapshot(
    error = TRUE,
    build(
      program = data.frame(time = 0:1, A = 0.8, B = 0.2, flow_rate = c(1, 2))
    )
  )
  expect_snapshot(
    error = TRUE,
    build(
      program = data.frame(time = c(0, 0, 1), A = c(0, 1, 1), B = c(1, 0, 0)),
      allow_step = TRUE
    )
  )
})

test_that("coefficient and timing domains are explicit", {
  p <- retention_program()
  expect_snapshot(
    error = TRUE,
    measure_retention_method(p, "C", "phases", 1, 0)
  )
  expect_snapshot(error = TRUE, measure_retention_method(p, "B", "", 1, 0))
  expect_snapshot(
    error = TRUE,
    measure_retention_method(p, "B", "phases", 0, 0)
  )
  expect_snapshot(
    error = TRUE,
    measure_retention_method(p, "B", "phases", 1, -1)
  )
  method <- measure_retention_method(p, "B", "phases", 1, 0)
  expect_snapshot(error = TRUE, measure_retention_time(method, 1, -1))
  expect_snapshot(error = TRUE, measure_retention_time(method, Inf, 0))
  expect_snapshot(error = TRUE, measure_retention_time(method, 1, 101))
  method$program$schedule$B[1] <- 0.8
  expect_snapshot(error = TRUE, measure_retention_time(method, 1, 2))
})

test_that("an unknown temperature requires an explicit assumption", {
  method <- measure_retention_method(
    retention_program(temperature = NULL),
    "B",
    "phases",
    1,
    0,
    assume_constant_temperature = TRUE
  )
  expect_identical(
    measure_retention_time(method, 1, 4)$temperature_assumed,
    TRUE
  )
})

test_that("quadratic predictions flag increasing k only up to the crossing", {
  program <- retention_program(
    program = data.frame(time = c(0, 5), A = c(0.9, 0.1), B = c(0.1, 0.9))
  )
  method <- measure_retention_method(program, "B", "water-ACN", 0.5, 0.2)
  early <- measure_retention_time(method, 0, 2, curvature = 2)
  expect_identical(early$model, "quadratic/1")
  expect_false(early$increasing_k)
  expect_true(
    measure_retention_time(method, 2.2, 2, curvature = 2)$increasing_k
  )
  straight <- measure_retention_time(method, 2, 2, curvature = 0)
  expect_identical(straight$model, "quadratic/1")
  expect_equal(
    straight$retention_time,
    measure_retention_time(method, 2, 2)$retention_time
  )
  for (invalid in list(NA_real_, Inf, -51, 51, "1", c(1, 2))) {
    expect_error(measure_retention_time(method, 1, 2, invalid), "curvature")
  }
})
