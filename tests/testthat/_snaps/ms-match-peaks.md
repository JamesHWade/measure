# unusable inputs are explained

    Code
      call_match(no_offset, match_ions(no_offset))
    Condition
      Error:
      ! No detector offset is recorded for stream(s): ms, uv. Record it with `measure_ms_metadata()`, using 0 for no offset.
    Code
      call_match(half, match_ions(half))
    Condition
      Error:
      ! No detector offset is recorded for stream(s): uv. Record it with `measure_ms_metadata()`, using 0 for no offset.
    Code
      call_match(seconds, match_ions(seconds))
    Condition
      Error:
      ! Detector offsets must use the MS stream's time unit, min.
    Code
      call_match(other, match_ions(other))
    Condition
      Error:
      ! Both streams must belong to the same injection.
    Code
      call_match(renamed, ions)
    Condition
      Error:
      ! `ions` must come from the acquisition in `x`.
    Code
      call_match(x, ions$summary)
    Condition
      Error:
      ! `ions` must be a result from `measure_ms_targets()`.
    Code
      call_match(x, ions, detector = "dad")
    Condition
      Error:
      ! `detector_stream_id` must select one stream in `x`.
    Code
      call_match(x, ions, detector = "ms")
    Condition
      Error:
      ! `detector_stream_id` must differ from the MS stream.
    Code
      call_match(x, ions, peaks = data.frame(location = 2))
    Condition
      Error:
      ! `peaks` must be a data frame with the column(s): peak_id, location.
    Code
      call_match(x, ions, peaks = data.frame(peak_id = c(1, 1), location = 2:3))
    Condition
      Error:
      ! `peaks$peak_id` must be unique and not missing.
    Code
      call_match(x, ions, max_width_ratio = 1.5)
    Condition
      Error:
      ! `max_width_ratio` needs `measure_ms_targets(peak_shape = TRUE)`.
    Code
      call_match(x, match_ions(x, peak_shape = TRUE), max_width_ratio = 0.5)
    Condition
      Error:
      ! `max_width_ratio` must be at least 1.

