# Match ion peaks to the peaks of another detector

Compare the ion apex times from
[`measure_ms_targets()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_targets.md)
with the peaks of a UV, diode-array or other detector on the same
injection. The time offsets recorded for the two streams are removed
first. Every comparison is returned, including the ones that fail.

## Usage

``` r
measure_ms_match_peaks(
  x,
  ions,
  peaks,
  detector_stream_id,
  ...,
  max_delta,
  max_width_ratio = NULL
)
```

## Arguments

- x:

  The
  [`measure_acquisition()`](https://jameshwade.github.io/measure/dev/reference/measure_acquisition.md)
  that supplied `ions`. Its
  [`measure_ms_metadata()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_metadata.md)
  must record a `detector_offset` for both streams.

- ions:

  The result of
  [`measure_ms_targets()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_targets.md).

- peaks:

  A data frame of detector peaks with a unique `peak_id` and a
  `location` for each. `location` is the apex time as recorded by the
  detector, in the time unit of the MS stream. The `.peaks` tables from
  [`step_measure_peaks_detect()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_detect.md)
  have these columns.

- detector_stream_id:

  The stream that recorded `peaks`. It must belong to the same injection
  as the MS stream.

- ...:

  Reserved; must be empty.

- max_delta:

  Largest accepted distance between two apex times after the offsets are
  removed, in the time unit of the MS stream.

- max_width_ratio:

  Optional. Largest accepted ratio of the wider peak to the narrower
  one, at least 1. It needs `peak_shape = TRUE` in
  [`measure_ms_targets()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_targets.md)
  and a `fwhm` column in `peaks`.

## Value

A list with four components:

- `links`: one row for each ion and peak, with the signed `delta` (ion
  minus peak, offsets removed), `width_ratio`, and a `decision` of
  `"matched"`, `"time_mismatch"`, `"width_mismatch"`,
  `"width_unavailable"` or `"no_ion_apex"`.

- `ions`: one row for each ion. `ion_status` comes from
  [`measure_ms_targets()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_targets.md).
  `match_status` is `"one_peak"`, `"several_peaks"`, `"no_peak"`, or
  `"not_compared"` for an ion without an apex time. `peak_ids` lists the
  matches.

- `peaks`: one row for each detector peak. `match_status` is
  `"one_candidate"`, `"several_candidates"` or `"no_ion"`.
  `candidate_ids` and `ion_ids` list the matches.

- `processing`: the streams, offsets, unit and limits used.

## Details

A stream's `detector_offset` is its recorded time minus the reference
time. If the mass spectrometer sees each peak 0.1 minutes after the UV
detector, record 0 for the UV stream and 0.1 for the MS stream. An
offset you have not recorded is an error, because assuming zero can pair
an ion with a neighboring peak. Record 0 when two streams share a clock
and a flow cell.

One ion can match several peaks, and several ions can match one peak.
All of them are kept. A match shows that two signals occurred together
within the limits you chose. It does not show that they came from the
same compound.

## See also

[`measure_ms_coherence()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_coherence.md)
compares the shapes of ion traces.
[`measure_correspondence()`](https://jameshwade.github.io/measure/dev/reference/measure_correspondence.md)
links features between runs.

## Examples

``` r
time <- seq(1.8, 2.4, by = 0.02)
signal <- 100 * exp(-0.5 * ((time - 2.1) / 0.04)^2)
run <- measure_acquisition(
  measure_record(
    samples = tibble::tibble(sample_id = "mix"),
    injections = tibble::tibble(injection_id = "inj-1", sample_id = "mix"),
    channels = tibble::tibble(channel_id = c("uv", "ms"))
  ),
  streams = tibble::tibble(
    stream_id = c("uv", "ms"), injection_id = "inj-1",
    channel_id = c("uv", "ms"), kind = c("nd", "ms"),
    time_unit = c(NA, "min"), mz_unit = c(NA, "m/z")
  ),
  scans = tibble::tibble(
    scan_id = paste0("scan=", seq_along(time)), stream_id = "ms",
    scan_index = seq_along(time), scan_status = "acquired",
    retention_time = time, polarity = "positive", ms_level = 1L,
    spectrum_type = "centroid",
    .measures = lapply(signal, function(s) new_measure_tbl(200, s))
  )
)
run <- measure_set_ms_metadata(run, measure_ms_metadata(tibble::tibble(
  stream_id = c("uv", "ms"),
  detector_offset = c(0, 0.1), detector_offset_unit = "min"
)))
ions <- measure_ms_targets(
  run, "ms", "positive",
  data.frame(candidate_id = "A", ion_id = "[M+H]+", mz = 200),
  time_range = c(1.8, 2.4), tolerance = 0.01, tolerance_unit = "mz"
)
uv_peaks <- data.frame(peak_id = 1:2, location = c(2.0, 2.1))
measure_ms_match_peaks(run, ions, uv_peaks, "uv", max_delta = 0.03)$links
#> # A tibble: 2 × 8
#>   candidate_id ion_id peak_id ion_time peak_time  delta width_ratio decision    
#>   <chr>        <chr>    <int>    <dbl>     <dbl>  <dbl>       <dbl> <chr>       
#> 1 A            [M+H]+       1        2       2    0              NA matched     
#> 2 A            [M+H]+       2        2       2.1 -0.100          NA time_mismat…
```
