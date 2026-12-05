# Compute typed peak integrals across a scalar chromatography batch

`measure_batch_integrals()` extracts peak integrals across one or more
declared retention windows from a scalar
[`measure_record()`](https://jameshwade.github.io/measure/dev/reference/measure_record.md)
and returns an explicitly typed result:

- `"uncalibrated_integral"`: raw integrated peak areas per
  `(injection_id, analyte)`.

- `"istd_relative_integral"`: response ratio `area / istd_area` relative
  to a declared internal-standard window (`istd_window`).

- `"channel_area_fraction"`: detector-channel area fraction
  `area / denominator` and area percentage (`100 * area_fraction`).

## Usage

``` r
measure_batch_integrals(
  record,
  windows,
  result_type = c("uncalibrated_integral", "istd_relative_integral",
    "channel_area_fraction"),
  manifest = NULL,
  channel_id = NULL,
  istd_window = NULL,
  istd_name = NULL,
  fraction_denominator = c("all_detected_peaks", "declared_windows"),
  peak_algorithm = "prominence",
  min_height = 0,
  min_prominence = 0,
  min_distance = 0,
  algorithm_params = list(),
  integration_method = c("trapezoid", "simpson"),
  baseline = c("local", "none", "global")
)

# S3 method for class 'measure_batch_integrals'
print(x, ...)

# S3 method for class 'measure_batch_integrals'
summary(object, ...)

# S3 method for class 'measure_batch_integrals'
tidy(x, type = c("results", "candidates", "peaks"), ...)
```

## Arguments

- record:

  A
  [`measure_record()`](https://jameshwade.github.io/measure/dev/reference/measure_record.md)
  containing one scalar chromatogram per injection on the target
  channel.

- windows:

  Named list of length-2 finite numeric vectors `c(min, max)` declaring
  pairwise disjoint analyte retention windows (`min < max`).

- result_type:

  Explicit result type: `"uncalibrated_integral"` (default),
  `"istd_relative_integral"`, or `"channel_area_fraction"`.

- manifest:

  Optional data frame selecting and ordering injections, with required
  column `injection_id` and optional columns `batch_order`,
  `injection_type`, and `dilution_factor`. When `NULL` (default), all
  curves on `channel_id` are processed in record order with
  `dilution_factor = 1`.

- channel_id:

  Optional channel ID when `record` has multiple channels. Required if
  `record$channels` has more than one row.

- istd_window:

  Optional length-2 finite numeric vector `c(min, max)` defining an
  internal-standard window disjoint from all analyte `windows`. Required
  when `result_type = "istd_relative_integral"`; disallowed for other
  result types.

- istd_name:

  Optional single non-empty string naming the internal standard
  (defaults to `"istd"` when `result_type = "istd_relative_integral"`).

- fraction_denominator:

  Denominator convention when `result_type = "channel_area_fraction"`:
  `"all_detected_peaks"` (default, sum of positive areas across all
  detected peaks in the injection) or `"declared_windows"` (sum of
  unique areas across `windows`, flagged as `"ambiguous_denominator"` if
  any declared window has multiple peaks).

- peak_algorithm:

  Peak detection algorithm passed to
  [`step_measure_peaks_detect()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_detect.md).
  Default `"prominence"`.

- min_height:

  Minimum peak height passed to
  [`step_measure_peaks_detect()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_detect.md).

- min_prominence:

  Minimum peak prominence passed to
  [`step_measure_peaks_detect()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_detect.md).

- min_distance:

  Minimum peak distance passed to
  [`step_measure_peaks_detect()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_detect.md).

- algorithm_params:

  Optional list of algorithm-specific parameters passed to
  [`step_measure_peaks_detect()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_detect.md).

- integration_method:

  Integration rule passed to
  [`step_measure_peaks_integrate()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_integrate.md):
  `"trapezoid"` (default) or `"simpson"`.

- baseline:

  Peak baseline convention passed to
  [`step_measure_peaks_integrate()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_integrate.md):
  `"local"` (default), `"none"`, or `"global"`.

- x:

  A `measure_batch_integrals` object.

- ...:

  Additional arguments (unused).

- object:

  A `measure_batch_integrals` object.

- type:

  Which table to return: `"results"` (default), `"candidates"`, or
  `"peaks"`.

## Value

A `measure_batch_integrals` object with components:

- `results`: Per-`(injection_id, analyte)` tibble with explicit
  `result_type`, `value`, `value_unit`, peak metrics, `outcome`, and
  record/source-row provenance.

- `candidates`: In-window candidate peak diagnostics across all declared
  windows.

- `peaks`: All detected peaks across injections.

- `method`: Named list of declared parameters, `result_type`, units, and
  source SHA-256 digests.

## Details

None of these three result types represents a calibrated concentration,
molar fraction, or verified chemical purity. Retention-time window
matching assigns peaks strictly by declared window membership. Missing
peaks, coeluting/interfering peaks, missing/interfered internal
standards, and non-positive denominators are reported as explicit
outcomes rather than silently coerced to zero.

## See also

[`measure_quantify_batch()`](https://jameshwade.github.io/measure/dev/reference/measure_quantify_batch.md),
[`measure_reaction_metrics()`](https://jameshwade.github.io/measure/dev/reference/measure_reaction_metrics.md),
[`measure_record_curves()`](https://jameshwade.github.io/measure/dev/reference/measure_record_curves.md)

## Examples

``` r
path <- system.file(
  "extdata",
  "lc_batch_control.csv",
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
ints <- measure_batch_integrals(
  rec,
  windows = list(caffeine_control = c(4.8, 5.6)),
  result_type = "uncalibrated_integral",
  min_prominence = 1.0
)
ints
#> <measure_batch_integrals>
#>   Result type: uncalibrated_integral (channel: uv254)
#>   Analytes: caffeine_control
#>   Injections: 13 (13 analyte rows)
#>   Outcomes: interfered_peak=1, missing_peak=2, ok=10
```
