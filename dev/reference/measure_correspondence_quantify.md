# Calculate concentrations for a tracked compound

Apply a calibration to one track from
[`measure_correspondence()`](https://jameshwade.github.io/measure/dev/reference/measure_correspondence.md).
Each run uses the peak assigned to the track, wherever it eluted. A run
whose assignment is unresolved gets no concentration.

## Usage

``` r
measure_correspondence_quantify(
  correspondence,
  track_id,
  calibration,
  ...,
  dilution_factor = 1,
  lloq = NULL,
  uloq = NULL
)
```

## Arguments

- correspondence:

  A
  [`measure_correspondence()`](https://jameshwade.github.io/measure/dev/reference/measure_correspondence.md)
  result, optionally revised with
  [`measure_correspondence_revise()`](https://jameshwade.github.io/measure/dev/reference/measure_correspondence_revise.md).

- track_id:

  One track identifier in `summary(correspondence)`.

- calibration:

  A
  [`measure_calibration_fit()`](https://jameshwade.github.io/measure/dev/reference/measure_calibration_fit.md)
  result. Its response must be `area` or `height`, measured the same way
  as in the correspondence.

- ...:

  Reserved; must be empty.

- dilution_factor:

  One positive number for every run, or a vector named by run ID. The
  reported concentration is multiplied by it.

- lloq, uloq:

  Quantitation limits for the measured solution. They default to the
  lowest positive and the highest calibration standard.

## Value

A tibble with one row per run. `outcome` is one of:

- `"ok"`: within the quantitation limits.

- `"below_lloq"` or `"above_uloq"`: `estimated_conc` is given and
  `reported_conc` is missing.

- `"missing_peak"`: no peak was assigned and none is in question.

- `"unresolved"`: a match is ambiguous, in conflict or was removed by
  hand. No response or concentration is given.

- `"not_quantified"`: the peak has no response, or the curve gives no
  concentration for it.

The other columns give the peak, its response, the source, the evidence
level, and the revisions of the correspondence and calibration. Revising
the correspondence does not change a result you already have.

## Details

The calibration should come from the compound in this track. measure
cannot check that. For an unknown compound, the result is the
concentration of the calibration compound that would give the same
signal.

## See also

[`measure_correspondence_peaks()`](https://jameshwade.github.io/measure/dev/reference/measure_correspondence_peaks.md)
prepares the peaks of one run for
[`measure_separation_objectives()`](https://jameshwade.github.io/measure/dev/reference/measure_separation_objectives.md).
[`measure_quantify_batch()`](https://jameshwade.github.io/measure/dev/reference/measure_quantify_batch.md)
finds and quantifies peaks in a fixed time window.

## Examples

``` r
uv <- list(A = c(0.1, 0.9, 0.4), B = c(0.8, 0.2, 0.1))
peaks <- tibble::tibble(
  run_id = c("r1", "r1", "r2", "r2"), feature_id = c("p1", "p2", "p1", "p2"),
  location = c(4, 5, 4, 5), area = c(100, 200, 210, 90),
  uv_spectrum = uv[c("A", "B", "B", "A")]
)
tracked <- measure_correspondence(peaks, rt_sigma = 2, min_uv_cosine = 0.9)
standards <- data.frame(conc = c(1, 5, 10, 20), area = c(21, 99, 202, 399))
curve <- measure_calibration_fit(standards, area ~ conc)
measure_correspondence_quantify(
  tracked, tracked$assignments$track_id[[1]], curve
)[c("run_id", "feature_id", "location", "reported_conc", "outcome")]
#> # A tibble: 2 × 5
#>   run_id feature_id location reported_conc outcome
#>   <chr>  <chr>         <dbl>         <dbl> <chr>  
#> 1 r1     p1                4          4.97 ok     
#> 2 r2     p2                5          4.47 ok     
```
