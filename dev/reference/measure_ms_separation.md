# Evaluate chromatographic separation of targeted MS1 signals

Measure one peak per required candidate in its own retention window.
Assess the least separated neighboring pair in observed elution order,
retaining the extracted ion chromatograms (XICs) and contributing scans.
A pass applies only to these signals under the declared rule. It does
not establish compound identity or separation from unmeasured
impurities.

## Usage

``` r
measure_ms_separation(
  x,
  stream_id,
  polarity,
  targets,
  ...,
  tolerance,
  tolerance_unit,
  min_resolution,
  min_height = 0,
  min_prominence = 0,
  method_program = NULL,
  max_runtime = NULL,
  runtime_reference = NULL,
  objective_revision = "ms-separation-v1",
  method_space = NULL,
  intended_program = NULL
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

  A data frame as in
  [`measure_ms_targets()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_targets.md)
  with at least two rows, one unique `candidate_id` per row, and numeric
  `time_min` and `time_max` columns. These closed windows use the MS
  stream's time unit. Each row declares one required ion. Use
  [`measure_ms_coherence()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_coherence.md)
  to investigate companion ions before choosing the panel.

- ...:

  Reserved; additional positional arguments are rejected.

- tolerance:

  A positive finite half-width. It is an absolute m/z half- width when
  `tolerance_unit = "mz"`, or a ppm half-width when
  `tolerance_unit = "ppm"`.

- tolerance_unit:

  Either `"mz"` or `"ppm"`.

- min_resolution:

  Required positive threshold for the minimum neighboring resolution.
  Equality passes. Specify a method-specific value.

- min_height:

  A finite nonnegative raw-trace height threshold.

- min_prominence:

  Minimum height above the higher endpoint of the trace, finite and
  nonnegative, in the same units as `min_height`.

- method_program:

  Optional
  [`measure_gradient_program()`](https://jameshwade.github.io/measure/dev/reference/measure_gradient_program.md)
  on the same time axis as the selected stream, with time zero at
  program start. Every measured apex must fall within the analytical
  runtime. Flush, equilibration and detector delay do not extend this
  interval.

- max_runtime, runtime_reference:

  Optional runtime limit and utility scale in the stream's time unit.
  Both require a declared `method_program`. A run's last detected peak
  alone cannot establish its duration.

- objective_revision:

  Identifier for the rules used to assess this panel.

- method_space:

  Optional
  [`measure_method_space()`](https://jameshwade.github.io/measure/dev/reference/measure_method_space.md)
  for the reported `method_program`. Any violation prevents acceptance.
  Peak measurements, the tier score and the analytical `max_runtime`
  rule remain independent of these limits. Use the space to bound total
  instrument time or volume.

- intended_program:

  Optional
  [`measure_gradient_program()`](https://jameshwade.github.io/measure/dev/reference/measure_gradient_program.md)
  planned for this run. Supply the reported `method_program` in the same
  time and volume units for comparison. Only the reported program drives
  acceptance. Both are declarations supplied by the caller.

## Value

A
[`measure_separation_objectives()`](https://jameshwade.github.io/measure/dev/reference/measure_separation_objectives.md)
result with the full target analysis in `evidence`. Its `summary` and
`traces` follow input order. The elution-ordered `peaks` table links to
them by `target_row` and records the original `apex_scan_id`, ion,
extraction and shape statuses. `summary$saturation_unknown` flags any
unassessed saturation in the selected traces. `method` records the
prominence cutoff and any supplied gradient program. Resource costs
remain unknown without that program.

## Details

The baseline in each window is the higher endpoint. A unique interior
maximum must meet both the raw height and baseline-relative prominence
thresholds. The width at half prominence (FWHM) uses linear
interpolation on the observed time grid. For two eligible signals the
resolution is `sqrt(2 * log(2)) * abs(t2 - t1) / (fwhm1 + fwhm2)`. This
uses the Gaussian conversion to equivalent baseline widths in
[`measure_separation_objectives()`](https://jameshwade.github.io/measure/dev/reference/measure_separation_objectives.md).
It does not fit a Gaussian.

Two distinct traces with the same apex time have zero resolution. Shared
positive centroids make the assignment ambiguous. If any required signal
is absent, ambiguous, saturated or lacks a usable width, the panel fails
and no neighboring pairs are inferred. Unknown saturation is flagged for
review and does not exclude a peak.

The [worked MM8
comparison](https://github.com/JamesHWade/measure/tree/main/tools/chromatography)
includes a measured example and an independent Pyteomics calculation.

## References

[IUPAC Gold Book, peak
resolution](https://goldbook.iupac.org/terms/view/P04465)

## Examples

``` r
path <- system.file("extdata", "centroid-ms1.mzML", package = "measure")
run <- measure_read_mzml(path, "sample", "injection", "ms", "ms1", "file")
targets <- data.frame(
  candidate_id = c("signal", "control"), ion_id = c("A", "B"),
  mz = c(100, 105), time_min = 0, time_max = 5
)
result <- measure_ms_separation(
  run, "ms1", "positive", targets,
  tolerance = 0.01, tolerance_unit = "mz", min_resolution = 1.5
)
result$peaks[c("analyte", "apex_scan_id", "width", "extraction_status")]
#> # A tibble: 2 × 4
#>   analyte apex_scan_id width extraction_status
#>   <chr>   <chr>        <dbl> <chr>            
#> 1 signal  scan=13       2.08 detected         
#> 2 control NA           NA    no_evidence      
result$summary[c("acceptance_pass", "critical_resolution")]
#> # A tibble: 1 × 2
#>   acceptance_pass critical_resolution
#>   <lgl>                         <dbl>
#> 1 FALSE                            NA
```
