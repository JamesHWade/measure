# a revised manual unassignment remains withheld and auditable

    Code
      measure_retention_track(stale, track_id, input$manifest)
    Condition
      Error in `measure_retention_track()`:
      ! The correspondence matrix is stale for its active revision.

# manifest mismatches are rejected

    Code
      measure_retention_track(input$correspondence, track_id, bad_method)
    Condition
      Error in `measure_retention_track()`:
      ! Correspondence method_id does not match the run manifest for "R4".

---

    Code
      measure_retention_track(input$correspondence, track_id, bad_unit)
    Condition
      Error in `measure_retention_track()`:
      ! Supply one row per run and set time_unit to "min".

