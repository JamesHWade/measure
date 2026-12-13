# Review candidate ion signals in a retention window

Extract one ion chromatogram per target. Report a unique interior apex
when the sampled trace is complete and reaches the height threshold.
Candidates that share measured points remain visible for review.

## Usage

``` r
measure_ms_targets(
  x,
  stream_id,
  polarity,
  targets,
  time_range,
  ...,
  tolerance,
  tolerance_unit,
  min_height = 0,
  peak_shape = FALSE
)
```

## Arguments

- x:

  A validated
  [`measure_acquisition()`](https://jameshwade.github.io/measure/dev/reference/measure_acquisition.md).

- stream_id:

  One exact MS stream identifier.

- polarity:

  One of `"positive"` or `"negative"`.

- targets:

  A data frame containing unique `candidate_id`/`ion_id` pairs and
  positive finite `mz` values. Additional columns such as `formula` or
  `adduct` are retained as labels and are not interpreted.

- time_range:

  A finite closed two-value retention-time interval in the stream's
  declared time unit. No conversion or interpolation is performed.

- ...:

  Reserved; additional positional arguments are rejected.

- tolerance:

  A positive finite half-width. It is an absolute m/z half- width when
  `tolerance_unit = "mz"`, or a ppm half-width when
  `tolerance_unit = "ppm"`.

- tolerance_unit:

  Either `"mz"` or `"ppm"`.

- min_height:

  A finite nonnegative raw-trace height threshold.

- peak_shape:

  A single logical flag. When `TRUE`, add bounded raw XIC peak-shape
  diagnostics to `summary`.

## Value

A named list with `summary`, `traces`, and `processing` components.
`summary` is one row per target and retains optional target labels. It
reports the target window (`mz_lower`, `mz_upper`), actual sampled
bounds (`sampled_time_start`, `sampled_time_end`), `apex_time`, raw
`height`, raw trapezoid `area`, `status`, `evidence`, competing
candidate IDs, `saturation_unknown`, and `point_links`. `traces` is a
named list of target-contextualized XIC tibbles; each has the original
[`measure_ms_trace()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_trace.md)
columns and processing attribute. When `peak_shape` is `TRUE`, `summary`
also reports `apex_scan_id`, the endpoint baseline, prominence, the
number of interior local maxima, interpolated half-height crossings,
`fwhm`, and `shape_status`. `processing` records the global selectors
and one XIC processing record per target.

## Details

The operation is deliberately bounded. It requires the selected MS
stream to declare canonical `m/z` coordinates, selects MS level 1 only,
uses the standard positive m/z coordinates supplied by `targets`, and
calls
[`measure_ms_trace()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_trace.md)
for each XIC. The returned trace rows retain scan IDs, source scan IDs,
statuses, selected point counts, original `.point_indices`, and
`saturation_unknown`. A target is complete only with at least three
selected scans whose retention times are strictly increasing. Its area
is a trapezoid sum on those irregular raw sampled times; no baseline
correction, interpolation, smoothing, mass prediction, or identity
matching is done.

A complete trace with no positive signal has status `no_evidence` even
when `min_height` is positive. A positive signal below that threshold
has status `below_threshold`. Both retain the observed height and area.

Boundary maxima, tied maxima, missing or saturated scans, incomplete
time grids, and signals below `min_height` do not receive an apex claim.
Different candidates sharing one or more actual positive raw points are
flagged as competing candidates. That flag is evidence of shared
measured points only; it does not choose or identify a candidate.
Unknown saturation assessment is retained in both traces and summary and
is not silently converted to `FALSE`.

## Peak-shape diagnostics

When requested, diagnostics use only finite raw XIC rows selected by
`time_range`. The baseline is the larger of the first and last selected
intensities, and prominence is the raw apex height minus that baseline.
An interior plateau counts as one local maximum if both neighbors are
lower. For a single peak, `half_height_left` and `half_height_right` are
the nearest times the trace crosses the baseline plus half the
prominence, using linear interpolation. Their difference is the full
width at half maximum (`fwhm`) in the stream's time unit. This leaves
raw area and height unchanged.

The `shape_status` is `single_peak` for a measured width or
`multiple_peaks` when extra local maxima preclude a width. It is
`unavailable` without a unique detected interior apex or if the
crossings cannot be represented. Competing candidates can share the same
shape and remain ambiguous.

## Examples

``` r
context <- measure_record(
  samples = tibble::tibble(sample_id = "sample-1"),
  injections = tibble::tibble(
    injection_id = "injection-1", sample_id = "sample-1"
  ),
  channels = tibble::tibble(channel_id = "ms")
)
acquisition <- measure_acquisition(
  context,
  streams = tibble::tibble(
    stream_id = "ms-1", injection_id = "injection-1",
    channel_id = "ms", kind = "ms", time_unit = "s", mz_unit = "m/z"
  ),
  scans = tibble::tibble(
    scan_id = paste0("scan-", 1:3), stream_id = "ms-1",
    scan_index = 1:3, scan_status = "acquired", retention_time = 1:3,
    polarity = "positive", ms_level = 1L, spectrum_type = "centroid",
    .measures = list(
      new_measure_tbl(c(100, 101), c(1, 0)),
      new_measure_tbl(c(100, 101), c(4, 0)),
      new_measure_tbl(c(100, 101), c(1, 0))
    )
  )
)
targets <- tibble::tibble(
  candidate_id = "compound-a", ion_id = "[M+H]+", mz = 100
)
result <- measure_ms_targets(
  acquisition, "ms-1", "positive", targets, c(1, 3),
  tolerance = 0.01, tolerance_unit = "mz"
)
result$summary[c("candidate_id", "status", "apex_time", "area")]
#> # A tibble: 1 × 4
#>   candidate_id status   apex_time  area
#>   <chr>        <chr>        <dbl> <dbl>
#> 1 compound-a   detected         2     5
```
