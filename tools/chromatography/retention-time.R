# Capture the installed package's predictions for the Python reference.
library(measure)
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 1L)

capture <- function(name, time, b, t0, dwell, delay, ln_k0, slope) {
  program <- measure_gradient_program(
    data.frame(time = time, A = 1 - b, B = b),
    flow_rate = 0.5,
    instrument_id = "lc",
    column_id = "c",
    method_id = name,
    temperature = 25,
    detector_delay = delay
  )
  method <- measure_retention_method(program, "B", "phases", t0, dwell)
  result <- measure_retention_time(method, ln_k0, slope)
  stopifnot(
    nrow(result) == 1L,
    result$method_id == name,
    result$time_unit == "min",
    result$window_end == max(time),
    result$ln_k0 == ln_k0,
    result$slope == slope
  )
  list(
    name = name,
    time = time,
    b = b,
    t0 = t0,
    dwell = dwell,
    delay = delay,
    ln_k0 = ln_k0,
    slope = slope,
    status = result$status,
    predicted = result$retention_time
  )
}

cases <- list(
  capture("isocratic", c(0, 4, 8), c(0.35, 0.35, 0.35), 0.5, 0.2, 0.1, 1, 4),
  capture(
    "near_isocratic",
    c(0, 2, 5, 9),
    c(0.3, 0.300001, 0.299999, 0.3),
    0.75,
    0.4,
    0.25,
    3.2,
    7.5
  ),
  capture(
    "ramp_reversal",
    c(0, 1, 3, 7, 10),
    c(0.05, 0.2, 0.6, 0.35, 0.9),
    0.6,
    0.25,
    0.15,
    2,
    8
  ),
  capture(
    "reversal_dominant",
    c(0, 1, 2, 4, 8),
    c(0.1, 0.8, 0.2, 0.7, 0.15),
    1.1,
    0.3,
    0.2,
    2.5,
    5.5
  ),
  capture(
    "flat_after_steep_ramp",
    c(0, 0.25, 0.251, 1, 6),
    c(0.05, 0.05, 0.95, 0.95, 0.1),
    0.35,
    0.1,
    0.05,
    4.5,
    12
  ),
  capture(
    "dwell_longer_than_window",
    c(0, 1, 3, 4),
    c(0.1, 0.4, 0.8, 0.8),
    0.5,
    6,
    0.2,
    5,
    10
  ),
  capture(
    "early_not_eluted",
    c(0, 0.5, 2),
    c(0.05, 0.05, 0.05),
    0.9,
    0,
    0.3,
    4.5,
    2
  ),
  capture(
    "exact_endpoint",
    c(0, 0.5, 1.25),
    c(0.1, 0.9, 0.2),
    0.5,
    0.2,
    0.25,
    0,
    0
  ),
  capture(
    "coefficient_upper_bounds",
    c(0, 1.5, 3),
    c(1, 1, 1),
    0.5,
    0,
    0.25,
    100,
    100
  ),
  capture(
    "detector_delay_base",
    c(0, 1, 4, 8),
    c(0.1, 0.5, 0.8, 0.4),
    0.6,
    0.2,
    0.1,
    2.2,
    6.5
  ),
  capture(
    "detector_delay_plus",
    c(0, 1, 4, 8),
    c(0.1, 0.5, 0.8, 0.4),
    0.6,
    0.2,
    0.6,
    2.2,
    6.5
  ),
  capture(
    "hold_up_short",
    c(0, 1, 4, 8),
    c(0.1, 0.5, 0.8, 0.4),
    0.4,
    0.2,
    0.1,
    2.2,
    6.5
  ),
  capture(
    "hold_up_long",
    c(0, 1, 4, 8),
    c(0.1, 0.5, 0.8, 0.4),
    1,
    0.2,
    0.1,
    2.2,
    6.5
  ),
  capture(
    "late_reversal",
    c(0, 1, 3, 4, 8),
    c(0, 0.4, 0.2, 0.2, 1),
    0.5,
    0.25,
    0.125,
    5.1,
    7
  ),
  capture(
    "reverse_crossing",
    c(0, 1, 4, 8),
    c(0.1, 0.8, 0.1, 0.5),
    0.5,
    0,
    0,
    4.4,
    6
  )
)
jsonlite::write_json(
  cases,
  args[[1]],
  digits = 17,
  auto_unbox = TRUE,
  na = "null"
)
