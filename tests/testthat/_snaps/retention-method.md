# methods reject physically incompatible programs and undeclared context

    Code
      build(temperature = NULL)
    Condition
      Error in `measure_retention_method()`:
      ! Supply one finite number for temperature.

---

    Code
      build(column_id = NULL)
    Condition
      Error in `measure_retention_method()`:
      ! Declare a non-empty column_id for retention modeling.

---

    Code
      build(instrument_id = " ")
    Condition
      Error in `measure_retention_method()`:
      ! Declare a non-empty instrument_id for retention modeling.

---

    Code
      build(method_id = NULL)
    Condition
      Error in `measure_retention_method()`:
      ! Declare a non-empty method_id for retention modeling.

---

    Code
      build(time_unit = "s")
    Condition
      Error in `measure_retention_method()`:
      ! Retention methods require minutes, mL/min and degrees C.

---

    Code
      build(flow_unit = "uL/min")
    Condition
      Error in `measure_retention_method()`:
      ! Retention methods require minutes, mL/min and degrees C.

---

    Code
      build(temp_unit = "K")
    Condition
      Error in `measure_retention_method()`:
      ! Retention methods require minutes, mL/min and degrees C.

---

    Code
      build(program = data.frame(time = 0:1, A = 0.6, B = 0.2, C = 0.2))
    Condition
      Error in `measure_retention_method()`:
      ! Declare two solvents including `strong_solvent`.

---

    Code
      build(program = data.frame(time = 0:1, A = 0.8, B = 0.2, flow_rate = c(1, 2)))
    Condition
      Error in `measure_retention_method()`:
      ! Retention methods require constant positive flow.

---

    Code
      build(program = data.frame(time = c(0, 0, 1), A = c(0, 1, 1), B = c(1, 0, 0)),
      allow_step = TRUE)
    Condition
      Error in `measure_retention_method()`:
      ! Retention times require strictly increasing knots from zero.

# coefficient and timing domains are explicit

    Code
      measure_retention_method(p, "C", "phases", 1, 0)
    Condition
      Error in `measure_retention_method()`:
      ! Declare two solvents including `strong_solvent`.

---

    Code
      measure_retention_method(p, "B", "", 1, 0)
    Condition
      Error in `measure_retention_method()`:
      ! Declare a non-empty mobile_phase_id for retention modeling.

---

    Code
      measure_retention_method(p, "B", "phases", 0, 0)
    Condition
      Error in `measure_retention_method()`:
      ! Supply a positive hold-up time and finite total transit time.

---

    Code
      measure_retention_method(p, "B", "phases", 1, -1)
    Condition
      Error in `measure_retention_method()`:
      ! `dwell_time` must be a number larger than or equal to 0, not the number -1.

---

    Code
      measure_retention_time(method, 1, -1)
    Condition
      Error in `measure_retention_time()`:
      ! `slope` must be a number between 0 and 100, not the number -1.

---

    Code
      measure_retention_time(method, Inf, 0)
    Condition
      Error in `measure_retention_time()`:
      ! Supply one finite number for ln_k0.

---

    Code
      measure_retention_time(method, 1, 101)
    Condition
      Error in `measure_retention_time()`:
      ! `slope` must be a number between 0 and 100, not the number 101.

---

    Code
      measure_retention_time(method, 1, 2)
    Condition
      Error in `measure_retention_time()`:
      ! Supply binary solvent fractions that sum to one.

