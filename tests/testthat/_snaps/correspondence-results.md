# unusable inputs are explained

    Code
      measure_correspondence_quantify(input$corr$assignments, track, ratio)
    Condition
      Error in `measure_correspondence_quantify()`:
      ! Supply a <measure_correspondence> object.
    Code
      measure_correspondence_quantify(input$corr, "nobody", linear_curve())
    Condition
      Error in `measure_correspondence_quantify()`:
      ! Track "nobody" was not found in correspondence.
    Code
      quantify(ratio$model)
    Condition
      Error in `measure_correspondence_quantify()`:
      ! `calibration` must be a <measure_calibration> object.
    Code
      quantify(ratio)
    Condition
      Error in `measure_correspondence_quantify()`:
      ! The calibration response must be area or height.
      x It is response_ratio.
    Code
      quantify(linear_curve(), dilution_factor = 0)
    Condition
      Error in `measure_correspondence_quantify()`:
      ! `dilution_factor` must be positive and finite.
    Code
      quantify(linear_curve(), dilution_factor = c(r1 = 1, r2 = 2))
    Condition
      Error in `measure_correspondence_quantify()`:
      ! Name `dilution_factor` with every run ID exactly once.
    Code
      quantify(linear_curve(), lloq = 5, uloq = 5)
    Condition
      Error in `measure_correspondence_quantify()`:
      ! `lloq` must be less than `uloq`.
    Code
      measure_correspondence_peaks(input$corr, "r9", input$tracks)
    Condition
      Error in `measure_correspondence_peaks()`:
      ! Run "r9" was not found in correspondence.
    Code
      measure_correspondence_peaks(input$corr, "r1", unname(input$tracks))
    Condition
      Error in `measure_correspondence_peaks()`:
      ! `analytes` must be unique track IDs with unique compound names.
    Code
      measure_correspondence_peaks(input$corr, "r1", c(A = track, B = track))
    Condition
      Error in `measure_correspondence_peaks()`:
      ! `analytes` must be unique track IDs with unique compound names.

