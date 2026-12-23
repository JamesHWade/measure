# Evaluate traceable chromatography separation objectives

`measure_separation_objectives()` evaluates chromatographic separation
performance from an observed peak table (or directly from a
[`measure_gradient_program()`](https://jameshwade.github.io/measure/dev/reference/measure_gradient_program.md)
paired with peaks) while preserving raw analytical metrics, hard
acceptance, hierarchical tiered scores, and instrument/solvent resource
costs as distinct results.

## Usage

``` r
measure_separation_objectives(
  peaks,
  width_convention = c("baseline", "fwhm", "sigma"),
  n_expected = NULL,
  expected_analytes = NULL,
  target_analyte = NULL,
  method_program = NULL,
  min_resolution = 1.5,
  max_count_deficit = 0.5,
  max_runtime = NULL,
  runtime_reference = NULL,
  time_unit = "min",
  objective_revision = "obj-v1",
  require_complete = FALSE,
  method_space = NULL,
  intended_program = NULL,
  unassigned = NULL,
  require_unassigned = FALSE
)

# S3 method for class 'measure_separation_objectives'
print(x, ...)

# S3 method for class 'measure_separation_objectives'
summary(object, ...)

# S3 method for class 'measure_separation_objectives'
tidy(
  x,
  type = c("summary", "pairs", "unassigned_pairs", "peaks", "resources", "comparison"),
  ...
)
```

## Arguments

- peaks:

  A data frame of detected peaks with required `location` column
  (retention time) and width information matching `width_convention`:

  - `width` column (in `time_unit`), OR

  - `left_base` and `right_base` columns when
    `width_convention = "baseline"`. Optional columns: `peak_id`,
    `analyte`, `area`, `height`, `status` (or `assignment_status` /
    `outcome`), `saturated` (logical), `source_id`, `source_sha256`.

- width_convention:

  Explicit peak-width convention: `"baseline"` (default), `"fwhm"`, or
  `"sigma"`.

- n_expected:

  Optional positive integer declaring the expected number of
  analytes/peaks (e.g., `nC` in peak completeness deficit `nC - n`). If
  `expected_analytes` is supplied, `n_expected` defaults to
  `length(expected_analytes)`.

- expected_analytes:

  Optional character vector of declared expected analyte names (matched
  against `peaks$analyte`).

- target_analyte:

  Optional single non-empty string naming a target analyte for
  target-specific separation from both left and right neighboring peaks
  (including edge targets at the first or last elution position).

- method_program:

  Optional
  [`measure_gradient_program()`](https://jameshwade.github.io/measure/dev/reference/measure_gradient_program.md)
  object supplying explicit `gradient_runtime`, `overhead_time`,
  `total_instrument_time`, and `total_solvent_volume` resource costs.
  Finite peak locations must be within the analytical run, measured from
  program start.

- min_resolution:

  Configurable critical-resolution acceptance threshold (method choice,
  not universal truth). Default `1.5`.

- max_count_deficit:

  Configurable peak count deficit tolerance
  (`count_deficit < max_count_deficit` satisfies Tier 1 completeness).
  Default `0.5`.

- max_runtime:

  Optional positive upper runtime bound (in `time_unit`) checked in hard
  `acceptance_pass` against `gradient_runtime` (or `last_peak_rt` if no
  `method_program` is supplied).

- runtime_reference:

  Optional positive runtime scale used to normalize Tier 3 runtime
  utility `max(0, min(1, 1 - runtime / runtime_reference))`. Defaults to
  `max_runtime`, or `method_program$resources$analytical_runtime`, or
  `last_peak_rt`.

- time_unit:

  Single non-empty string declaring retention-time and width units.
  Default `"min"`.

- objective_revision:

  Single non-empty string identifying the objective specification
  revision. Default `"obj-v1"`.

- require_complete:

  If `TRUE`, require `expected_analytes` and at most one peak per
  declared analyte. Unassigned, extra and duplicate rows are errors. A
  missing or unusable peak (including `censored` or `censored_peak`)
  withholds all neighboring and target resolutions and prevents
  acceptance, regardless of `max_count_deficit`. By default, evaluate
  neighboring peaks in the observed table.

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

- unassigned:

  Optional data frame of peaks detected in the same run that have no
  analyte assignment, with the columns described for `peaks`. Requires
  `require_complete = TRUE`. Each expected analyte is compared with the
  unassigned peaks next to it, and the closest pair is reported as
  `unassigned_resolution`. Pairs of two unassigned peaks are ignored.
  Supply a data frame with no rows to record that none were detected.
  `NULL` records that they were not examined. Apply any reporting
  threshold before the call. A peak hidden beneath an analyte can't be
  listed here, so a pass doesn't rule out full overlap.

- require_unassigned:

  If `TRUE`, acceptance also requires `unassigned_resolution` to reach
  `min_resolution`. An unassigned neighbor without a usable width
  prevents acceptance. By default a close or unmeasurable neighbor adds
  a warning. Neither setting changes `critical_resolution` or the tier
  score, which cover the expected analytes.

- x:

  A `measure_separation_objectives` object.

- ...:

  Additional arguments (unused).

- object:

  A `measure_separation_objectives` object.

- type:

  Table to return: `"summary"` (default), `"pairs"`,
  `"unassigned_pairs"`, `"peaks"`, `"resources"` or `"comparison"`.

## Value

A `measure_separation_objectives` S3 object with components:

- `summary`: One-row tibble containing distinct detection, resolution,
  target-separation, resource-cost, hard `acceptance_pass`, and
  hierarchical `tier_1_detection`, `tier_2_separation`,
  `tier_3_runtime`, `tier_score` (`[0, 3]`) fields, plus `status` and
  `warnings`. `n_unassigned` is `NA` when `unassigned` was not supplied.

- `pairs`: Neighboring-peak pairwise resolution table with widths,
  converted baseline widths, `width_convention`, `resolution`,
  `resolved`, and `pair_status`.

- `unassigned_pairs`: The same table for each expected analyte and an
  unassigned peak next to it, or `NULL` if `unassigned` was not
  supplied.

- `peaks`: Ordered, audited peak table with `baseline_width`,
  `valid_for_resolution`, and `exclusion_reason`.

- `resources`: Distinct resource-cost tibble (`gradient_runtime`,
  `overhead_time`, `total_instrument_time`, `total_solvent_volume`,
  `last_peak_rt`, `time_unit`, `flow_unit`, `volume_unit`).

- `feasibility`:
  [`measure_method_feasibility()`](https://jameshwade.github.io/measure/dev/reference/measure_method_feasibility.md)
  result if a space was supplied, otherwise `NULL`. The summary reports
  `method_feasible` as `NA` when no space was supplied.

- `comparison`: Intended and reported costs, with differences calculated
  as reported minus intended, or `NULL` if no plan was supplied.

- `method`: Named list of thresholds, `width_convention`, units,
  provenance, revisions, `program`, `intended_program` and `space`.

## Details

Width conventions are declared explicitly and converted to USP baseline
width (`w_b = 4 * sigma`):

- `"baseline"`: `w_b = width` (or `right_base - left_base` when `width`
  is omitted and peak bases are present), giving
  `Rs = 2 * (t2 - t1) / (w_b1 + w_b2)`.

- `"fwhm"`: `w_b = (2 / sqrt(2 * log(2))) * fwhm`, giving
  `Rs = (sqrt(2 * log(2)) / 1) * (t2 - t1) / (fwhm1 + fwhm2)` (i.e.
  `~1.17741 * (t2 - t1) / (fwhm1 + fwhm2)`).

- `"sigma"`: `w_b = 4 * sigma`, giving
  `Rs = (t2 - t1) / (2 * (sigma1 + sigma2))`.

Critical resolution with fewer than 2 valid peaks or with unresolved,
saturated, or censored neighbor widths is `NA_real_` (never coerced to
`0`), and unresolved/censored neighbors never inflate resolution by
silently bridging over an intervening peak.

## See also

[`measure_gradient_program()`](https://jameshwade.github.io/measure/dev/reference/measure_gradient_program.md),
[`measure_method_space()`](https://jameshwade.github.io/measure/dev/reference/measure_method_space.md),
[`measure_correspondence()`](https://jameshwade.github.io/measure/dev/reference/measure_correspondence.md),
[`measure_quantify_batch()`](https://jameshwade.github.io/measure/dev/reference/measure_quantify_batch.md)

## Examples

``` r
peaks <- tibble::tibble(
  peak_id = 1:3,
  analyte = c("A", "B", "C"),
  location = c(3.0, 4.5, 6.2),
  width = c(0.4, 0.5, 0.5)
)
obj <- measure_separation_objectives(
  peaks,
  width_convention = "baseline",
  expected_analytes = c("A", "B", "C"),
  target_analyte = "B",
  min_resolution = 1.5,
  max_runtime = 10
)
obj
#> <measure_separation_objectives>
#>   Status: pass (acceptance_pass = TRUE, revision = obj-v1)
#>   Detection: 3/3 (deficit = 0, unresolved = 0)
#>   Critical Rs (baseline): 3.3333 [threshold = 1.5] (pair: 1|2)
#>   Tier score: 2.38 (T1=1, T2=1, T3=0.38)
tidy(obj, type = "pairs")
#> # A tibble: 2 × 14
#>   peak_1 peak_2 analyte_1 analyte_2  rt_1  rt_2 width_1 width_2 baseline_width_1
#>   <chr>  <chr>  <chr>     <chr>     <dbl> <dbl>   <dbl>   <dbl>            <dbl>
#> 1 1      2      A         B           3     4.5     0.4     0.5              0.4
#> 2 2      3      B         C           4.5   6.2     0.5     0.5              0.5
#> # ℹ 5 more variables: baseline_width_2 <dbl>, width_convention <chr>,
#> #   resolution <dbl>, resolved <lgl>, pair_status <chr>

# A small unnamed peak elutes just before A
checked <- measure_separation_objectives(
  peaks,
  expected_analytes = c("A", "B", "C"),
  require_complete = TRUE,
  unassigned = data.frame(peak_id = "unknown-1", location = 2.6, width = 0.4)
)
summary(checked)[c("critical_resolution", "unassigned_resolution", "warnings")]
#> # A tibble: 1 × 3
#>   critical_resolution unassigned_resolution warnings                            
#>                 <dbl>                 <dbl> <chr>                               
#> 1                3.33                     1 unassigned_neighbor_below_min_resol…
```
