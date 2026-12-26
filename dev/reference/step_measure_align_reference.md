# Align to Reference Spectrum

`step_measure_align_reference()` creates a *specification* of a recipe
step that aligns spectra to a user-provided reference spectrum using
cross-correlation.

## Usage

``` r
step_measure_align_reference(
  recipe,
  measures = NULL,
  ref_spectrum,
  max_shift = 10L,
  role = NA,
  trained = FALSE,
  skip = FALSE,
  id = recipes::rand_id("measure_align_reference")
)
```

## Arguments

- recipe:

  A recipe object.

- measures:

  An optional character vector of measure column names.

- ref_spectrum:

  A numeric vector containing the reference spectrum. Must have the same
  length as the measurement spectra.

- max_shift:

  Maximum shift (in points) to consider. Default is 10.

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

Similar to
[`step_measure_align_shift()`](https://jameshwade.github.io/measure/dev/reference/step_measure_align_shift.md),
but uses an externally provided reference spectrum instead of computing
one from training data. This is useful when you have a known standard or
calibration spectrum.

## Coordinate grid

The reference uses positions on the first selected column's training
grid. All selected columns must use those locations in the same order
during training and prediction. Resample spectra first if their grids
differ.

## See also

Other measure-align:
[`step_measure_align_cow()`](https://jameshwade.github.io/measure/dev/reference/step_measure_align_cow.md),
[`step_measure_align_dtw()`](https://jameshwade.github.io/measure/dev/reference/step_measure_align_dtw.md),
[`step_measure_align_icoshift()`](https://jameshwade.github.io/measure/dev/reference/step_measure_align_icoshift.md),
[`step_measure_align_ptw()`](https://jameshwade.github.io/measure/dev/reference/step_measure_align_ptw.md),
[`step_measure_align_shift()`](https://jameshwade.github.io/measure/dev/reference/step_measure_align_shift.md)

## Examples

``` r
library(recipes)

sub_meats <- meats_long[meats_long$id <= 5, ]
ref <- sub_meats$transmittance[sub_meats$id == 1]

rec <- recipe(water + fat + protein ~ ., data = sub_meats) |>
  update_role(id, new_role = "id") |>
  step_measure_input_long(transmittance, location = vars(channel)) |>
  step_measure_align_reference(ref_spectrum = ref) |>
  prep()

bake(rec, new_data = NULL)
#> # A tibble: 5 × 6
#>      id water   fat protein .measures channel    
#>   <int> <dbl> <dbl>   <dbl>    <meas> <list>     
#> 1     1  60.5  22.5    16.7 [100 × 2] <int [100]>
#> 2     2  46    40.1    13.5 [100 × 2] <int [100]>
#> 3     3  71     8.4    20.5 [100 × 2] <int [100]>
#> 4     4  72.8   5.9    20.7 [100 × 2] <int [100]>
#> 5     5  58.3  25.5    15.5 [100 × 2] <int [100]>
```
