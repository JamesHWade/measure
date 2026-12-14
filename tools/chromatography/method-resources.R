# Run from the repository root. See README.md for the Python comparison.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)
devtools::load_all(quiet = TRUE)

# Express the same ternary program in minutes or seconds. Change the
# numerator of the flow unit independently of the time axis.
capture <- function(seconds, microlitres) {
  time_scale <- if (seconds) 60 else 1
  flow_scale <- if (microlitres) 1000 else 1
  knots <- data.frame(
    time = c(0, 1.5, 4, 6.5, 9),
    flow_rate = flow_scale * c(0.42, 0.95, 0.55, 1.10, 0.38),
    A = c(0.72, 0.25, 0.65, 0.15, 0.55),
    B = c(0.18, 0.60, 0.20, 0.70, 0.30),
    C = c(0.10, 0.15, 0.15, 0.15, 0.15)
  )
  if (seconds) {
    knots$duration <- c(0, diff(knots$time)) * time_scale
    knots$time <- NULL
  }

  program <- measure_gradient_program(
    knots,
    time_unit = if (seconds) "s" else "min",
    flow_unit = if (microlitres) "uL/min" else "mL/min",
    detector_delay = 0.2 * time_scale,
    pre_flush_time = 0.75 * time_scale,
    pre_flush_composition = c(A = 0.50, B = 0.25, C = 0.25),
    pre_flush_flow = 0.80 * flow_scale,
    post_flush_time = 1.25 * time_scale,
    post_flush_composition = c(A = 0.20, B = 0.30, C = 0.50),
    post_flush_flow = 0.30 * flow_scale,
    equilibration_time = 0.50 * time_scale,
    equilibration_composition = c(A = 0.60, B = 0.10, C = 0.30),
    equilibration_flow = 0.65 * flow_scale
  )

  list(
    phases = generics::tidy(program, type = "solvent"),
    totals = as.list(program$resources$total_solvent),
    resources = generics::tidy(program, type = "resources")
  )
}

jsonlite::write_json(
  list(
    min_ml = capture(FALSE, FALSE),
    min_ul = capture(FALSE, TRUE),
    sec_ml = capture(TRUE, FALSE),
    sec_ul = capture(TRUE, TRUE)
  ),
  args[[1L]],
  digits = 17,
  pretty = TRUE,
  auto_unbox = TRUE
)
