# Prepare the tracked peaks of one run for separation objectives

Sort the peaks of one run into the compounds you expect and everything
else. The two tables go straight to
[`measure_separation_objectives()`](https://jameshwade.github.io/measure/dev/reference/measure_separation_objectives.md).
A compound whose assignment is unresolved is left out of the expected
peaks, so the objective treats it as missing instead of trusting a
guess.

## Usage

``` r
measure_correspondence_peaks(correspondence, run_id, analytes)
```

## Arguments

- correspondence:

  A
  [`measure_correspondence()`](https://jameshwade.github.io/measure/dev/reference/measure_correspondence.md)
  result, optionally revised with
  [`measure_correspondence_revise()`](https://jameshwade.github.io/measure/dev/reference/measure_correspondence_revise.md).

- run_id:

  One run identifier in the correspondence.

- analytes:

  A character vector of track IDs, named by compound:
  `c(caffeine = "TRACK_001")`.

## Value

A list with three tibbles:

- `peaks`: the resolved peaks of the named compounds, with `peak_id`,
  `analyte`, `location`, `width`, `area` and `height`.

- `unassigned`: every other peak in the run, without a compound name.
  `reason` is `"other_track"`, `"unresolved"` or `"conflict"`.

- `status`: `"observed"`, `"missing"` or `"unresolved"` for each
  compound, with the correspondence revision.

## See also

[`measure_correspondence_quantify()`](https://jameshwade.github.io/measure/dev/reference/measure_correspondence_quantify.md)

## Examples

``` r
uv <- list(A = c(0.1, 0.9, 0.4), B = c(0.8, 0.2, 0.1))
peaks <- tibble::tibble(
  run_id = c("r1", "r1", "r2", "r2"), feature_id = c("p1", "p2", "p1", "p2"),
  location = c(4, 5, 4, 5), width = 0.4,
  uv_spectrum = uv[c("A", "B", "B", "A")]
)
tracked <- measure_correspondence(peaks, rt_sigma = 2, min_uv_cosine = 0.9)
tracks <- stats::setNames(tracked$assignments$track_id[1:2], c("A", "B"))
run <- measure_correspondence_peaks(tracked, "r2", tracks)
run$peaks[c("analyte", "peak_id", "location")]
#> # A tibble: 2 × 3
#>   analyte peak_id location
#>   <chr>   <chr>      <dbl>
#> 1 B       p1             4
#> 2 A       p2             5
measure_separation_objectives(
  run$peaks,
  expected_analytes = names(tracks),
  require_complete = TRUE,
  unassigned = run$unassigned
)
#> <measure_separation_objectives>
#>   Status: pass (acceptance_pass = TRUE, revision = obj-v1)
#>   Detection: 2/2 (deficit = 0, unresolved = 0)
#>   Critical Rs (baseline): 2.5 [threshold = 1.5] (pair: p1|p2)
#>   Unassigned peaks: 0
#>   Tier score: 2 (T1=1, T2=1, T3=0)
```
