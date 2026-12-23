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

# unassigned peaks are validated before scoring

    Code
      measure_separation_objectives(unnamed(1), width_convention = "fwhm",
      unassigned = unnamed(2))
    Condition
      Error in `measure_separation_objectives()`:
      ! `unassigned` can only be supplied when `require_complete` is TRUE.
    Code
      unassigned_panel(require_unassigned = TRUE)
    Condition
      Error in `measure_separation_objectives()`:
      ! `unassigned` must be supplied when `require_unassigned` is TRUE.
      i Use a data frame with no rows if no unassigned peaks were detected.
    Code
      unassigned_panel(unassigned = data.frame(location = 2))
    Condition
      Error in `measure_separation_objectives()`:
      ! `unassigned` must provide a fwhm (or width) column for `width_convention = "fwhm"`.
    Code
      unassigned_panel(unassigned = data.frame(rt = 2, fwhm = 0.1))
    Condition
      Error in `measure_separation_objectives()`:
      ! `unassigned` must contain a numeric location column.
    Code
      unassigned_panel(unassigned = unnamed(NA_real_))
    Condition
      Error in `measure_separation_objectives()`:
      ! Every peak in `unassigned` must have a finite location.
    Code
      unassigned_panel(unassigned = dplyr::mutate(unnamed(2), analyte = "C"))
    Condition
      Error in `measure_separation_objectives()`:
      ! `unassigned` must not name an analyte. Move assigned peaks to `peaks`.
    Code
      unassigned_panel(unassigned = dplyr::mutate(unnamed(2), peak_id = "f2"))
    Condition
      Error in `measure_separation_objectives()`:
      ! Each peak_id must be unique across `peaks` and `unassigned`.
    Code
      unassigned_panel(unassigned = unnamed(9), method_program = measure_gradient_program(
        data.frame(time = c(0, 5), A = c(1, 0), B = c(0, 1), flow_rate = 1)))
    Condition
      Error in `measure_separation_objectives()`:
      ! Measured apex times must fall within the analytical runtime of `method_program`.

