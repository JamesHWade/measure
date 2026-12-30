test_that("method extension exactly replays a saved seeded design", {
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
    columns = c("C18", "C8")
  )

  one_shot <- measure_method_sample(
    space,
    n = 6L,
    seed = 42L,
    method_id_prefix = "X"
  )
  initial <- measure_method_sample(
    space,
    n = 3L,
    seed = 42L,
    method_id_prefix = "X"
  )

  design_file <- withr::local_tempfile(fileext = ".rds")
  saveRDS(initial, design_file)
  resumed <- readRDS(design_file)

  # Draws outside the extension must not affect its replay sequence.
  runif(20)
  extended <- measure_method_extend(resumed, n = 3L)

  expect_identical(extended, one_shot)
  expect_identical(
    extended$programs[seq_len(nrow(tidy(initial)))],
    initial$programs
  )
  expect_equal(
    extended$provenance$n_attempts,
    one_shot$provenance$n_attempts
  )
})

test_that("method extension handles fixed search-space dimensions", {
  space <- measure_method_space(
    solvent_bounds = list(A = c(0.5, 0.5), B = c(0.5, 0.5)),
    runtime_bounds = c(5, 10),
    segment_duration_bounds = c(5, 10),
    n_segments = 1L,
    flow_bounds = c(1, 1),
    columns = c("C18", "C8")
  )

  one_shot <- measure_method_sample(
    space,
    n = 4L,
    strategy = "isocratic_scouting",
    seed = 7L,
    method_id_prefix = "fixed"
  )
  initial <- measure_method_sample(
    space,
    n = 2L,
    strategy = "isocratic_scouting",
    seed = 7L,
    method_id_prefix = "fixed"
  )
  extended <- measure_method_extend(initial, n = 2L)

  expect_identical(extended, one_shot)
  expect_true(all(tidy(extended)$is_isocratic))
  expect_identical(
    extended$summary$method_id,
    sprintf("fixed-%03d", seq_len(4L))
  )
})

test_that("method extension preserves caller RNG state on success and failure", {
  space <- measure_method_space(
    solvent_bounds = list(A = c(0.2, 0.8), B = c(0.2, 0.8)),
    runtime_bounds = c(5, 10),
    segment_duration_bounds = c(2, 6),
    n_segments = c(1L, 2L),
    flow_bounds = c(0.5, 1)
  )
  design <- measure_method_sample(space, n = 2L, seed = 1L)

  set.seed(1234)
  runif(3)
  before_success <- .Random.seed
  measure_method_extend(design, n = 1L)
  expect_identical(.Random.seed, before_success)

  fixed_space <- measure_method_space(
    solvent_bounds = list(A = c(0.5, 0.5), B = c(0.5, 0.5)),
    runtime_bounds = c(5, 5),
    segment_duration_bounds = c(5, 5),
    n_segments = 1L,
    flow_bounds = c(1, 1)
  )
  fixed_design <- measure_method_sample(fixed_space, n = 1L, seed = 9L)

  set.seed(5678)
  runif(3)
  before_failure <- .Random.seed
  expect_error(
    measure_method_extend(fixed_design, n = 1L, max_attempts = 2L),
    "Could only sample"
  )
  expect_identical(.Random.seed, before_failure)
})

test_that("method extension requires replayable seeded designs", {
  space <- measure_method_space(
    solvent_bounds = list(A = c(0.2, 0.8), B = c(0.2, 0.8)),
    runtime_bounds = c(5, 10),
    segment_duration_bounds = c(2, 6),
    n_segments = c(1L, 2L),
    flow_bounds = c(0.5, 1)
  )

  expect_error(
    measure_method_sample(space, n = 1L, seed = 1.5),
    "whole"
  )

  unseeded <- withr::with_seed(
    1L,
    measure_method_sample(space, n = 1L, seed = NULL)
  )
  expect_error(measure_method_extend(unseeded, n = 1L), "unseeded")

  legacy <- measure_method_sample(space, n = 1L, seed = 1L)
  legacy$space <- NULL
  expect_error(measure_method_extend(legacy, n = 1L), "search space")
})

test_that("replay uses the recorded generator and retains rejected attempts", {
  space <- measure_method_space(
    list(A = c(0, 1), B = c(0, 1)),
    c(1, 5),
    c(1, 5),
    n_segments = 1,
    max_gradient_slope = 0.05
  )
  draw <- function(n) {
    withr::with_seed(
      100,
      measure_method_sample(space, n, seed = 42),
      .rng_kind = "L'Ecuyer-CMRG"
    )
  }
  withr::local_seed(7, .rng_kind = "Mersenne-Twister")
  initial <- draw(2)
  expected <- draw(4)
  kinds <- RNGkind()
  expect_length(initial$provenance$rng_kind_components, length(kinds))
  expect_gt(initial$provenance$n_attempts, 2)
  expect_identical(measure_method_extend(initial, 2), expected)
  expect_identical(RNGkind(), kinds)

  # Saved designs from R 4.5 and 4.6 contain only the first three settings.
  older <- initial
  older$provenance$rng_kind_components <- initial$provenance$rng_kind_components[
    1:3
  ]
  older$provenance$rng_kind <- paste(
    older$provenance$rng_kind_components,
    collapse = "/"
  )
  expect_identical(measure_method_extend(older, 2)$programs, expected$programs)
  expect_identical(RNGkind(), kinds)

  initial$programs[[1]]$metadata$method_id <- "edited"
  expect_snapshot(error = TRUE, measure_method_extend(initial, 2))
})

test_that("scouting replays compatible setups even at binding equipment limits", {
  setups <- data.frame(
    instrument_id = c("LC1", "LC2"),
    column_id = c("C8", "C18"),
    detector_id = c("MS", "UV"),
    max_temperature = c(25, 30),
    bar_per_flow = c(200, 300),
    max_pressure_bar = c(100, 150)
  )
  space <- measure_method_space(
    list(A = 0:1, B = 0:1),
    c(2, 5),
    c(1, 5),
    flow_bounds = c(0.5, 1),
    temperature_bounds = c(25, 40),
    equipment = setups,
    overheads = list(conditioning_time = 1, detector_delay = 0.2),
    max_solvent_volume = 1.5
  )
  for (strategy in c("random_gradient", "isocratic_scouting")) {
    initial <- measure_method_sample(
      space,
      3,
      strategy,
      seed = 92,
      max_attempts = 3
    )
    extended <- measure_method_extend(initial, 7, max_attempts = 10)
    expect_identical(
      extended,
      measure_method_sample(space, 10, strategy, seed = 92)
    )
    results <- tidy(extended)
    expect_setequal(results$instrument_id, setups$instrument_id)
    i <- match(results$instrument_id, setups$instrument_id)
    expect_identical(results$column_id, setups$column_id[i])
    expect_identical(results$detector_id, setups$detector_id[i])
    expect_equal(results$flow_rate, rep(0.5, 10))
    expect_equal(results$total_instrument_time, rep(3, 10))
    expect_equal(results$total_solvent_volume, rep(1.5, 10))
    expect_lte(max(results$temperature - setups$max_temperature[i]), 0)
    for (program in extended$programs) {
      expect_identical(
        measure_method_feasibility(program, space)$feasible,
        TRUE
      )
    }
  }
})
