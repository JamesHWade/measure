# ambiguous solvent columns cannot overwrite phase or schedule fields

    Code
      measure_gradient_program(input)
    Condition
      Error in `measure_gradient_program()`:
      ! Solvent names must be unique and cannot use reserved schedule or phase fields.

---

    Code
      measure_gradient_program(input, solvent_cols = c("A", "A"))
    Condition
      Error in `measure_gradient_program()`:
      ! Solvent names must be unique and cannot use reserved schedule or phase fields.

---

    Code
      measure_gradient_program(input, pre_flush_composition = c(A = 0.5, A = 0, B = 0.5))
    Condition
      Error in `measure_gradient_program()`:
      ! `pre_flush_composition` must be a finite numeric vector named with "B" and "A".

# invalid resource arithmetic cannot produce a feasible program

    Code
      measure_gradient_program(data.frame(duration = c(0, 1e+18, 1), A = 1))
    Condition
      Error in `measure_gradient_program()`:
      ! Cumulative times must be finite and preserve positive durations.

---

    Code
      measure_gradient_program(data.frame(time = 0:2, A = 1), flow_rate = 1e+308)
    Condition
      Error in `measure_gradient_program()`:
      ! Total instrument time and solvent volume must be positive and finite.

---

    Code
      measure_gradient_program(data.frame(time = 0:1, A = -1e-08, B = 1))
    Condition
      Error in `measure_gradient_program()`:
      ! Solvent fractions in A must lie in [0, 1].

