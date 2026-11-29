# interchange I/O errors use cli formatting with caller attribution

    Code
      write_measure_record(measure_record(), "")
    Condition
      Error in `write_measure_record()`:
      ! path must be one non-empty local directory path.

---

    Code
      read_measure_record(path = "", max_bytes = 0)
    Condition
      Error in `read_measure_record()`:
      ! max_bytes must be a positive whole number safely representable for bounded reads.

---

    Code
      write_measure_nd(tibble::tibble(x = 1), "bundle")
    Condition
      Error in `write_measure_nd()`:
      ! x must be a standard measure_nd_tbl or measure_nd_list.

---

    Code
      read_measure_nd(path = "", max_bytes = -5)
    Condition
      Error in `read_measure_nd()`:
      ! max_bytes must be a positive whole number safely representable for bounded reads.

---

    Code
      write_measure_acquisition(measure_acquisition(record = measure_record()), "")
    Condition
      Error in `write_measure_acquisition()`:
      ! path must be one non-empty local directory path.

---

    Code
      read_measure_acquisition(path = "", max_bytes = 1.5)
    Condition
      Error in `read_measure_acquisition()`:
      ! max_bytes must be a positive whole number safely representable for bounded reads.

# record import and codec errors report user-facing callers

    Code
      measure_record_from_long(data.frame(a = "s1"), c(sample_id = "a"), "src-1")
    Condition
      Error in `measure_record_from_long()`:
      ! Missing required mapping: `injection_id`.

---

    Code
      read_measure_record_delim("https://example.com/data.csv", c(sample_id = "s"),
      "src-1")
    Condition
      Error in `read_measure_record_delim()`:
      ! `file` must be a local regular file path.

---

    Code
      .record_parse_delim(raw(), ",")
    Condition
      Error:
      ! Delimited input is empty and has no header.

# whittaker smoother errors use cli formatting

    Code
      .whittaker_smooth(1:5, w = 1:3, lambda = 10)
    Condition
      Error:
      ! `w` must have the same length as `y`.

---

    Code
      .whittaker_smooth(1:5, w = rep(1, 5), lambda = -1)
    Condition
      Error:
      ! `lambda` must be a finite positive number.

# measure_list and measure_nd_list print methods have stable snapshots

    Code
      print(ml)
    Output
      A measure_list with 2 measurements
      Sizes: 4, 6 (4-6 points)

---

    Code
      print(nl)
    Output
      A measure_nd_list with 1 measurement (2D)
      Sizes: 4 (4-4 points)

