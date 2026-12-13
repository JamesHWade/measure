# ppm windows are explicit and collapsed windows are rejected

    Code
      measure_ms_targets(acquisition, "ms-1", "positive", target, c(1, 3), tolerance = 1e-20,
      tolerance_unit = "mz")
    Condition
      Error:
      ! The target tolerance must produce a finite positive m/z interval.

# target and selector contracts reject unsafe or ambiguous inputs

    Code
      measure_ms_targets(acquisition, "ms-1", "positive", target, c(3, 1), tolerance = 0.1,
      tolerance_unit = "mz")
    Condition
      Error:
      ! `time_range` must have lower <= upper.

---

    Code
      measure_ms_targets(acquisition, "ms-1", "positive", target, c(1, 3), 0.1,
      tolerance_unit = "mz")
    Condition
      Error in `measure_ms_targets()`:
      ! `...` must be empty.
      x Problematic argument:
      * ..1 = 0.1
      i Did you forget to name an argument?

---

    Code
      measure_ms_targets(acquisition, "ms-1", "positive", tibble::tibble(
        candidate_id = c("a", "a"), ion_id = c("i", "i"), mz = c(100, 100)), c(1, 3),
      tolerance = 0.1, tolerance_unit = "mz")
    Condition
      Error:
      ! Each candidate_id/ion_id pair in `targets` must be unique.

---

    Code
      measure_ms_targets(acquisition, "ms-1", "positive", tibble::tibble(
        candidate_id = "a", ion_id = "i", mz = 0), c(1, 3), tolerance = 0.1,
      tolerance_unit = "mz")
    Condition
      Error:
      ! `targets$mz` must be a plain finite positive numeric length 1.

---

    Code
      measure_ms_targets(acquisition, "ms-1", "positive", target, c(1, 3), tolerance = 0.1,
      tolerance_unit = "Da")
    Condition
      Error:
      ! `tolerance_unit` must be exactly `mz` or `ppm`.

---

    Code
      measure_ms_targets(acquisition, "ms-1", "positive", target, c(1, 3), tolerance = 0.1,
      tolerance_unit = "mz", min_height = -1)
    Condition
      Error:
      ! `min_height` must be a plain finite nonnegative numeric length 1.

---

    Code
      measure_ms_targets(acquisition, "ms-1", "positive", target, c(1, 3), tolerance = 0.1,
      tolerance_unit = "mz", stream_id = "another-stream")
    Condition
      Error in `measure_ms_targets()`:
      ! `...` must be empty.
      x Problematic argument:
      * ..1 = c(1, 3)
      i Did you forget to name an argument?

# canonical m/z coordinates are required before extraction

    Code
      measure_ms_targets(acquisition, "ms-1", "positive", tibble::tibble(
        candidate_id = "a", ion_id = "i", mz = 100), c(1, 3), tolerance = 0.1,
      tolerance_unit = "mz")
    Condition
      Error:
      ! The selected MS stream must declare canonical `m/z` coordinates.

# peak-shape flag is strict and default labels remain compatible

    Code
      .target_shape(acquisition, c(1, 3), target)
    Condition
      Error:
      ! Optional target labels conflict with summary columns: baseline, shape_status.

---

    Code
      .target_shape(acquisition, c(1, 3), peak_shape = NA)
    Condition
      Error:
      ! `peak_shape` must be a single non-missing logical value.

---

    Code
      .target_shape(acquisition, c(1, 3), peak_shape = c(TRUE, FALSE))
    Condition
      Error:
      ! `peak_shape` must be a single non-missing logical value.

