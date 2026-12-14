# method IDs, revisions and the physical system constrain transfer

    Code
      predict(fit, scout_lss("A", 0.3))
    Condition
      Error in `predict()`:
      ! A changed program requires a new method ID or revision.

---

    Code
      predict(fit, list(changed, changed))
    Condition
      Error in `predict()`:
      ! Each method ID and revision must specify just one program.

---

    Code
      predict(fit, changed)
    Condition
      Error in `predict()`:
      ! Keep the LC system, phases, temperature, flow and timing constants fixed.

---

    Code
      measure_retention_fit(input$observations, input$methods)
    Condition
      Error in `measure_retention_fit()`:
      ! Keep the LC system, phases, temperature, flow and timing constants fixed.

# observations cannot masquerade as a different run or peak

    Code
      fit_with(run_id = "repeated")
    Condition
      Error in `measure_retention_fit()`:
      ! Supply one analyte and one row per distinct run.

---

    Code
      fit_with(analyte_id = run_id)
    Condition
      Error in `measure_retention_fit()`:
      ! Supply one analyte and one row per distinct run.

---

    Code
      fit_with(method_revision = "v2")
    Condition
      Error in `measure_retention_fit()`:
      ! Match every method ID and revision to the supplied runs.

---

    Code
      fit_with(source_id = " ")
    Condition
      Error in `measure_retention_fit()`:
      ! Check the character identifiers in source_id.

---

    Code
      fit_with(assignment_revision = NA_character_)
    Condition
      Error in `measure_retention_fit()`:
      ! Check the character identifiers in assignment_revision.

---

    Code
      fit_with(time_unit = "s")
    Condition
      Error in `measure_retention_fit()`:
      ! Supply times in minutes and a supported observation status.

---

    Code
      fit_with(location = 0.625)
    Condition
      Error:
      ! Observed times must follow transit and fall within the analytical window.

---

    Code
      fit_with(location = 15.1)
    Condition
      Error:
      ! Observed times must follow transit and fall within the analytical window.

---

    Code
      fit_with(status = "unresolved")
    Condition
      Error in `measure_retention_fit()`:
      ! Supply a finite time and feature ID only for observed peaks.

---

    Code
      fit_with(status = "missing", location = NA_real_, feature_id = NA_character_)
    Condition
      Error in `measure_retention_fit()`:
      ! At least three observed retention times are required.

