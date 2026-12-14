# comparing resources requires compatible reported evidence

    Code
      measure_separation_objectives(peaks, intended_program = plan)
    Condition
      Error in `measure_separation_objectives()`:
      ! Supply `method_program` to check method limits or compare with a plan.

---

    Code
      measure_separation_objectives(peaks, method_program = different,
        intended_program = plan)
    Condition
      Error in `measure_separation_objectives()`:
      ! Use the same time and volume units for `intended_program` and `method_program`.

---

    Code
      measure_separation_objectives(peaks, method_program = plan)
    Condition
      Error in `measure_separation_objectives()`:
      ! Measured apex times must fall within the analytical runtime of `method_program`.

