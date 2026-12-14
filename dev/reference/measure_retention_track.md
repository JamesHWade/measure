# Prepare one correspondence track for retention-model fitting

Select a track from
[`measure_correspondence()`](https://jameshwade.github.io/measure/dev/reference/measure_correspondence.md)
and match its observations to a run manifest. The track ID becomes the
fitting identifier, even for an unknown compound. A reference match
remains separate evidence.

## Usage

``` r
measure_retention_track(correspondence, track_id, runs)
```

## Arguments

- correspondence:

  A
  [`measure_correspondence()`](https://jameshwade.github.io/measure/dev/reference/measure_correspondence.md)
  result, optionally revised with
  [`measure_correspondence_revise()`](https://jameshwade.github.io/measure/dev/reference/measure_correspondence_revise.md).

- track_id:

  One track identifier in `summary(correspondence)`.

- runs:

  A data frame of character columns with one row per run. Supply
  `run_id`, `method_id`, `method_revision`, `source_id` and `time_unit`
  (always `"min"`). Optional `source_sha256` values must agree with any
  digest supplied for the corresponding feature.

## Value

A tibble in manifest order for
[`measure_retention_fit()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_fit.md).
Only a detection without a conflict supplies an observed time.
Ambiguity, a conflict or a manual removal that is still unresolved gives
`"unresolved"`. Other empty cells are `"missing"`. The result keeps the
assignment revision per cell and the active `correspondence_revision`,
along with the original detection status, track label and record level,
reference ID and feature evidence.

## Details

The manifest supplies the method revision and declares that locations
are detector times in minutes. Check the assignments and units before
fitting. To evaluate a held-out gradient, construct the correspondence
from training runs alone. Matching peaks across the entire campaign can
let held-out observations influence the training assignments.

## Examples

``` r
obs <- tibble::tibble(
  run_id = c("r1", "r2"), feature_id = c("p1", "p1"),
  location = c(4, 4.1), method_id = "screen",
  source_id = c("file-1", "file-2")
)
corr <- measure_correspondence(obs, rt_sigma = 1)
manifest <- tibble::tibble(
  run_id = c("r2", "r1"), method_id = "screen",
  method_revision = "method-v1", source_id = c("file-2", "file-1"),
  time_unit = "min"
)
measure_retention_track(corr, corr$tracks$track_id[[1]], manifest)
#> # A tibble: 2 × 20
#>   run_id method_id method_revision analyte_id assignment_revision source_id
#>   <chr>  <chr>     <chr>           <chr>      <chr>               <chr>    
#> 1 r2     screen    method-v1       TRK-001    corr-v1             file-2   
#> 2 r1     screen    method-v1       TRK-001    corr-v1             file-1   
#> # ℹ 14 more variables: status <chr>, time_unit <chr>, location <dbl>,
#> #   feature_id <chr>, record_level <chr>, analyte_label <chr>,
#> #   reference_analyte_id <chr>, observation_type <chr>,
#> #   assignment_status <chr>, detection_status <chr>, conflict_flag <chr>,
#> #   correspondence_revision <chr>, correspondence_feature_id <chr>,
#> #   source_sha256 <chr>
```
