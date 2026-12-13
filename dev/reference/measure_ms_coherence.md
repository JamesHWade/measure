# Compare targeted MS1 ion traces with a chosen peak

Select an anchor ion and test whether other ions peak at a similar time
and follow a similar intensity profile. Keep the original apex scan and
the evidence for every target, including those excluded from the reduced
spectrum. Coelution alone does not establish molecular identity.

## Usage

``` r
measure_ms_coherence(
  x,
  stream_id,
  polarity,
  targets,
  time_range,
  ...,
  anchor,
  tolerance,
  tolerance_unit,
  max_apex_delta,
  min_cosine,
  min_prominence = 0,
  min_height = 0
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

  A target table as in
  [`measure_ms_targets()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_targets.md).
  Each `ion_id` must be unique across the panel so the anchor is
  unambiguous.

- time_range:

  A finite closed two-value retention-time interval in the stream's
  declared time unit. No conversion or interpolation is performed.

- ...:

  Reserved; additional positional arguments are rejected.

- anchor:

  One exact `ion_id` from `targets`.

- tolerance:

  A positive finite half-width. It is an absolute m/z half- width when
  `tolerance_unit = "mz"`, or a ppm half-width when
  `tolerance_unit = "ppm"`.

- tolerance_unit:

  Either `"mz"` or `"ppm"`.

- max_apex_delta:

  Maximum absolute apex-time difference in the stream's time unit,
  finite and nonnegative.

- min_cosine:

  Minimum cosine similarity of the two traces, from 0 to 1.

- min_prominence:

  Minimum height above the higher endpoint of the trace, finite and
  nonnegative, in the same units as `min_height`.

- min_height:

  A finite nonnegative raw-trace height threshold.

## Value

A list containing

- `summary`, the peak-shape summary from
  [`measure_ms_targets()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_targets.md)
  with absolute `apex_delta`, `cosine`, `decision` and logical
  `included`. The time difference is reported whenever both apex times
  are available. The cosine requires two eligible traces. The decision
  keeps non-detection and ambiguity statuses, then checks peak shape,
  shared points, prominence, anchor availability, apex timing, cosine
  and signal at the anchor scan, in that order. Only `anchor` and
  `included` pass.

- `spectrum`, a table in input order with the retained `ion_id`,
  declared target `mz` and raw summed `intensity` **at the anchor
  scan**. Coordinates describe target windows. Use the original scan for
  measured centroids.

- `apex_scan`, the original scan row for the anchor's observed apex, or
  zero rows if it has no apex.

- `traces` and `processing`, the XICs and processing declarations,
  including thresholds and the underlying target analysis.

## Details

Each ion must pass
[`measure_ms_targets()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_targets.md)
with a single peak and a measurable width in the selected window.
Targets sharing positive raw points with a different candidate remain
ambiguous. Within one candidate, overlapping ions that reuse positive
points are excluded as `shared_points`. Unknown saturation is retained
for review. No inference is made about ions outside the declared panel.

For eligible traces, subtract each trace's higher endpoint and clip
negative values to zero. The cosine is the dot product divided by the
product of the Euclidean norms, giving each selected scan equal weight.
There is no interpolation or time alignment in this comparison. A trace
must pass both inclusive thresholds and contribute positive raw signal
at the anchor scan. No ion is retained if the anchor fails.

## Examples

``` r
path <- system.file("extdata", "centroid-ms1.mzML", package = "measure")
run <- measure_read_mzml(path, "sample", "injection", "ms", "ms1", "file")
targets <- data.frame(
  candidate_id = c("unknown", "background"),
  ion_id = c("signal", "control"), mz = c(100, 120)
)
review <- measure_ms_coherence(
  run, "ms1", "positive", targets, c(0, 5),
  anchor = "signal", tolerance = 0.01, tolerance_unit = "mz",
  max_apex_delta = 1, min_cosine = 0.95
)
review$summary[c("ion_id", "decision", "included")]
#> # A tibble: 2 × 3
#>   ion_id  decision included
#>   <chr>   <chr>    <lgl>   
#> 1 signal  anchor   TRUE    
#> 2 control tie      FALSE   
review$spectrum
#> # A tibble: 1 × 3
#>   ion_id    mz intensity
#>   <chr>  <dbl>     <dbl>
#> 1 signal   100        10
```
