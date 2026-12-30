# method space input validation rejects malformed declarations

    Code
      measure_method_space(solvent_bounds = list(time = c(0.1, 0.9), B = c(0.1, 0.9)),
      runtime_bounds = c(5, 10), segment_duration_bounds = c(5, 10))
    Condition
      Error in `measure_method_space()`:
      ! Solvent names must be unique and cannot use reserved schedule or phase fields.

---

    Code
      measure_method_space(solvent_bounds = list(A = c(0.1, 0.9), B = c(0.1, 0.9)),
      runtime_bounds = c(5, 10), segment_duration_bounds = c(5, 10), n_segments = 1.5)
    Condition
      Error in `measure_method_space()`:
      ! `n_segments` must be finite positive integer(s).

---

    Code
      measure_method_space(solvent_bounds = list(A = c(0.1, 0.9), B = c(0.1, 0.9)),
      runtime_bounds = c(5, 10), segment_duration_bounds = c(5, 10), overheads = list(
        pre_flush_time = c(1, 2)))
    Condition
      Error in `measure_method_space()`:
      ! `overheads`$pre_flush_time must be a finite non-negative scalar.

---

    Code
      measure_method_space(solvent_bounds = list(A = c(0.1, 0.9), B = c(0.1, 0.9)),
      runtime_bounds = c(5, 10), segment_duration_bounds = c(5, 10), overheads = list(
        unknown_time = 1))
    Condition
      Error in `measure_method_space()`:
      ! `overheads` must be a list with unique names drawn from "pre_flush_time", "conditioning_time", "post_flush_time", "equilibration_time", and "detector_delay".

# method space rejects budgets below unavoidable requirements

    Code
      measure_method_space(solvent_bounds = list(A = c(0.1, 0.9), B = c(0.1, 0.9)),
      runtime_bounds = c(5, 10), segment_duration_bounds = c(5, 10),
      max_instrument_time = 4)
    Condition
      Error in `measure_method_space()`:
      ! Impossible instrument-time budget: `max_instrument_time` (4 min) is below the minimum required occupancy (5 min); detector delay is excluded.

---

    Code
      measure_method_space(solvent_bounds = list(A = c(0.1, 0.9), B = c(0.1, 0.9)),
      runtime_bounds = c(5, 10), segment_duration_bounds = c(5, 10), flow_bounds = c(
        1, 2), max_solvent_volume = 4)
    Condition
      Error in `measure_method_space()`:
      ! Impossible solvent-volume budget: `max_solvent_volume` (4 mL) is below the minimum required volume (5 mL).

# feasibility rejects non-finite tolerances

    Code
      measure_method_feasibility(program, space, tol = Inf)
    Condition
      Error in `measure_method_feasibility()`:
      ! `tol` must be a number, not `Inf`.

---

    Code
      measure_method_feasibility(program, space, tol = -1)
    Condition
      Error in `measure_method_feasibility()`:
      ! `tol` must be a number larger than or equal to 0, not the number -1.

