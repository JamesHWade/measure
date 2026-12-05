# Extract record-linked lineage from a quantified batch

`measure_batch_lineage()` extracts a structured, audit-ready lineage
view from a
[`measure_quantify_batch()`](https://jameshwade.github.io/measure/dev/reference/measure_quantify_batch.md)
result, connecting quantified outcomes back to `measure_record` samples,
injections, curves, source digests, parsed source-row intervals and
exact row ordinals, candidate peak assignments, method parameters, and
`calibration_revision`.

## Usage

``` r
measure_batch_lineage(batch, record = NULL)

# S3 method for class 'measure_batch_lineage'
print(x, ...)

# S3 method for class 'measure_batch_lineage'
tidy(
  x,
  type = c("results", "assignments", "candidates", "sources", "method"),
  ...
)
```

## Arguments

- batch:

  A `measure_batch_results` object returned by
  [`measure_quantify_batch()`](https://jameshwade.github.io/measure/dev/reference/measure_quantify_batch.md).

- record:

  Optional
  [`measure_record()`](https://jameshwade.github.io/measure/dev/reference/measure_record.md)
  object to verify referential integrity against. When `NULL` (default),
  lineage is assembled from the provenance carried on `batch` and
  `method$record_verified` is `FALSE`.

- x:

  A `measure_batch_lineage` object.

- ...:

  Additional arguments (unused).

- type:

  Which lineage table to return: `"results"` (default), `"assignments"`,
  `"candidates"`, `"sources"`, or `"method"`.

## Value

A `measure_batch_lineage` object (an S3 list) with five tibble
components:

- `method`: One-row tibble summarizing declared method settings,
  `result_type`, `response_mode`, `calibration_revision`, quantitation
  range, units, `record_verified`, and `measure_version`.

- `sources`: Deduplicated source-file table (`source_id`, `source_name`,
  `source_sha256`, `n_curves`, `source_row_start`, `source_row_end`).

- `assignments`: Per-injection, per-window (`"analyte"` and optional
  `"istd"`) peak assignment table with `n_peak_points`,
  `peak_source_row_start`, `peak_source_row_end`, and `.source_rows`
  (list-column of exact integer parsed source-row ordinals).

- `candidates`: All in-window candidate peaks (`batch$candidates`),
  including non-selected ambiguous candidates in interfered injections.

- `results`: The quantified per-injection results table
  (`batch$results`).

## Details

When `record` is supplied, `measure_batch_lineage()` revalidates the
[`measure_record()`](https://jameshwade.github.io/measure/dev/reference/measure_record.md)
and verifies referential integrity between the batch result and `record`
(channel membership, injection-to-sample links,
curve-to-injection/channel/source links, source SHA-256 digests, and
peak `.source_rows` containment).

## See also

[`measure_quantify_batch()`](https://jameshwade.github.io/measure/dev/reference/measure_quantify_batch.md),
[`measure_record()`](https://jameshwade.github.io/measure/dev/reference/measure_record.md),
[`measure_record_curves()`](https://jameshwade.github.io/measure/dev/reference/measure_record_curves.md)

## Examples

``` r
path <- system.file(
  "extdata",
  "lc_batch_control.csv",
  package = "measure",
  mustWork = TRUE
)
manifest_path <- system.file(
  "extdata",
  "lc_batch_manifest.csv",
  package = "measure",
  mustWork = TRUE
)
cols <- c(
  sample_id = "sample_id",
  injection_id = "injection_id",
  channel_id = "channel_id",
  channel_name = "channel_name",
  curve_id = "curve_id",
  axis_name = "axis_name",
  axis_unit = "axis_unit",
  value_name = "value_name",
  value_unit = "value_unit",
  location = "location",
  value = "value"
)
rec <- read_measure_record_delim(path, cols, source_id = "lc-batch-control")
manifest <- utils::read.csv(manifest_path, stringsAsFactors = FALSE)
batch <- measure_quantify_batch(
  rec,
  manifest,
  window = c(4.8, 5.6),
  analyte = "caffeine_control",
  conc_unit = "mg/L",
  calibration_revision = "cal-control-v1",
  min_prominence = 1.0
)
lin <- measure_batch_lineage(batch, record = rec)
lin
#> <measure_batch_lineage>
#>   Analyte: caffeine_control (channel: uv254, revision: cal-control-v1)
#>   Result type: external_calibrated_concentration (peak_area)
#>   Record verified: yes
#>   Tables: 13 results, 13 peak assignments, 12 window candidates, 1 source
tidy(lin, type = "assignments")
#> # A tibble: 13 × 30
#>    batch_order sample_id injection_id curve_id channel_id injection_type
#>          <int> <chr>     <chr>        <chr>    <chr>      <chr>         
#>  1           1 BLK-01    INJ-01       CURVE-01 uv254      blank         
#>  2           2 STD-05    INJ-02       CURVE-02 uv254      standard      
#>  3           3 STD-10    INJ-03       CURVE-03 uv254      standard      
#>  4           4 STD-25    INJ-04       CURVE-04 uv254      standard      
#>  5           5 STD-50    INJ-05       CURVE-05 uv254      standard      
#>  6           6 STD-100   INJ-06       CURVE-06 uv254      standard      
#>  7           7 QC-LOW    INJ-07       CURVE-07 uv254      qc            
#>  8           8 QC-HIGH   INJ-08       CURVE-08 uv254      qc            
#>  9           9 UNK-01    INJ-09       CURVE-09 uv254      unknown       
#> 10          10 UNK-02    INJ-10       CURVE-10 uv254      unknown       
#> 11          11 UNK-03    INJ-11       CURVE-11 uv254      unknown       
#> 12          12 UNK-04    INJ-12       CURVE-12 uv254      unknown       
#> 13          13 UNK-05    INJ-13       CURVE-13 uv254      unknown       
#> # ℹ 24 more variables: result_type <chr>, calibration_revision <chr>,
#> #   outcome <chr>, qc_status <chr>, window_role <chr>, target_name <chr>,
#> #   window_min <dbl>, window_max <dbl>, peak_count <int>, peak_status <chr>,
#> #   peak_location <dbl>, peak_height <dbl>, left_base <dbl>, right_base <dbl>,
#> #   area <dbl>, n_peak_points <int>, source_id <chr>, source_name <chr>,
#> #   source_sha256 <chr>, source_row_start <int>, source_row_end <int>,
#> #   peak_source_row_start <int>, peak_source_row_end <int>, …
```
