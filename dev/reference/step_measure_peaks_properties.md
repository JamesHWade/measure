# Calculate Peak Properties

`step_measure_peaks_properties()` creates a *specification* of a recipe
step that calculates derived peak metrics and compendial USP \<621\> /
EP 2.2.46 chromatographic system suitability descriptors from the
measured signal and stores them in the `.peaks` tibble.

## Usage

``` r
step_measure_peaks_properties(
  recipe,
  properties = c("prominence", "fwhm"),
  measures = NULL,
  dead_time = NULL,
  noise_window = NULL,
  saturation_tolerance = 1e-06,
  role = NA,
  trained = FALSE,
  skip = FALSE,
  id = recipes::rand_id("measure_peaks_properties")
)
```

## Arguments

- recipe:

  A recipe object.

- properties:

  Character vector of peak properties to calculate. Default is
  `c("prominence", "fwhm")`. Use `"sst"` to calculate the complete USP
  \<621\> / EP 2.2.46 system suitability suite, or choose any subset of
  `"prominence"`, `"fwhm"`, `"width_05"`, `"width_10"`, `"width_base"`,
  `"tailing_factor"`, `"asymmetry"`, `"plates"`, `"plates_tangent"`,
  `"plates_foley_dorsey"`, `"resolution"`, `"peak_valley_ratio"`,
  `"retention_factor"`, `"selectivity"`, `"snr"`, `"snr_mad"`, and
  `"saturated"`.

- measures:

  Optional character vector of measure column names.

- dead_time:

  Optional positive column dead time (\\t_0\\) in axis units, used for
  `retention_factor` (\\k'\\) and `selectivity` (\\\alpha\\).

- noise_window:

  Optional length-2 numeric vector `c(min, max)` defining a peak-free
  baseline window for USP/EP `snr` (\\2H/h\\).

- saturation_tolerance:

  Non-negative relative tolerance for flat-top saturation detection.
  Default is `1e-6`.

- role:

  Not used.

- trained:

  Logical indicating if the step has been trained.

- skip:

  Logical. Should the step be skipped when baking?

- id:

  Unique step identifier.

## Value

An updated recipe with the new step added.

## Details

This step calculates peak shape and compendial chromatographic system
suitability metrics for each detected or deconvolved peak. See
[`measure_peak_sst()`](https://jameshwade.github.io/measure/dev/reference/measure_peak_sst.md)
for full formula definitions aligned with USP \<621\>, EP 2.2.46, and
Foley-Dorsey (1983).

The calculated properties are added as new columns in the `.peaks`
tibble and can be exported later with
[`step_measure_peaks_to_table()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_to_table.md).

For fitted peaks, prominence uses the original detected minima, while
peak widths, tailing, asymmetry, and plates are calculated from the
stored component model without a baseline correction.

## See also

[`measure_peak_sst()`](https://jameshwade.github.io/measure/dev/reference/measure_peak_sst.md),
[`measure_system_suitability()`](https://jameshwade.github.io/measure/dev/reference/measure_system_suitability.md)

Other peak-operations:
[`measure_peak_sst()`](https://jameshwade.github.io/measure/dev/reference/measure_peak_sst.md),
[`step_measure_peaks_deconvolve()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_deconvolve.md),
[`step_measure_peaks_detect()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_detect.md),
[`step_measure_peaks_filter()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_filter.md),
[`step_measure_peaks_integrate()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_integrate.md),
[`step_measure_peaks_to_table()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_to_table.md),
[`step_measure_retention_index()`](https://jameshwade.github.io/measure/dev/reference/step_measure_retention_index.md)

## Examples

``` r
library(recipes)

rec <- recipe(water + fat + protein ~ ., data = meats_long) |>
  update_role(id, new_role = "id") |>
  step_measure_input_long(transmittance, location = vars(channel)) |>
  step_measure_peaks_detect(min_height = 0.5) |>
  step_measure_peaks_properties(c("prominence", "fwhm")) |>
  prep()

result <- bake(rec, new_data = NULL)
result$.peaks[[1]]
#> # A tibble: 1 × 10
#>   peak_id location height left_base right_base  area prominence_left_base
#>     <int>    <int>  <dbl>     <int>      <int> <dbl>                <int>
#> 1       1       65   3.39         1        100    NA                    1
#> # ℹ 3 more variables: prominence_right_base <int>, prominence <dbl>, fwhm <dbl>
```
