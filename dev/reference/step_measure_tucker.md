# Tucker Decomposition for Multi-Dimensional Data

`step_measure_tucker()` creates a *specification* of a recipe step that
applies Tucker decomposition to multi-dimensional measurement data,
extracting component scores as features for modeling.

## Usage

``` r
step_measure_tucker(
  recipe,
  ...,
  ranks = 3L,
  center = TRUE,
  scale = FALSE,
  max_iter = 500L,
  tol = 1e-06,
  prefix = "tucker_",
  role = "predictor",
  trained = FALSE,
  skip = FALSE,
  id = recipes::rand_id("measure_tucker")
)
```

## Arguments

- recipe:

  A recipe object.

- ...:

  One or more selector functions to choose measure columns. If empty,
  all nD measure columns are used.

- ranks:

  A vector of ranks for each measurement axis. If a single integer, the
  same rank is used for all axes. Default is 3.

- center:

  Logical. Should data be centered before decomposition? Default is
  `TRUE`.

- scale:

  Logical. Should data be scaled before decomposition? Default is
  `FALSE`.

- max_iter:

  Maximum number of iterations. Default is 500.

- tol:

  Convergence tolerance. Default is 1e-6.

- prefix:

  Prefix for output column names. Default is `"tucker_"`.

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

Tucker decomposition (also known as higher-order SVD or multilinear SVD)
decomposes a tensor into a core tensor multiplied by factor matrices
along each mode. Unlike PARAFAC, Tucker allows different ranks for each
mode, providing more flexibility.

### Requirements

- Input must be `measure_nd_list` with two or three measurement axes

- All samples must have the same grid (regular, aligned)

- The `multiway` package must be installed (in Suggests)

### Output

Creates numeric feature columns representing the unfolded core tensor
scores for each sample. Scores are ordered in the same column-major
order as the core tensor: the first measurement axis varies fastest,
followed by the remaining axes.

## Note

This step requires the `multiway` package. Install with:
`install.packages("multiway")`

## See also

[`step_measure_parafac()`](https://jameshwade.github.io/measure/dev/reference/step_measure_parafac.md)
for PARAFAC decomposition

Other measure-multiway:
[`step_measure_mcr_als()`](https://jameshwade.github.io/measure/dev/reference/step_measure_mcr_als.md),
[`step_measure_parafac()`](https://jameshwade.github.io/measure/dev/reference/step_measure_parafac.md)

## Examples

``` r
library(recipes)

grid <- expand.grid(sample = 1:4, time = 1:4, wavelength = 1:3)
grid$concentration <- grid$sample * 10
grid$absorbance <- abs(
  grid$sample * exp(-0.3 * (grid$time - 2)^2) * (1 + 0.2 * grid$wavelength)
)

rec <- recipe(concentration ~ ., data = grid) |>
  update_role(sample, new_role = "id") |>
  step_measure_input_long(
    absorbance,
    location = vars(time, wavelength)
  ) |>
  step_measure_tucker(ranks = c(2, 2)) |>
  prep()
#> 
  |                                                                            
  |                                                                      |   0%
  |                                                                            
  |=======                                                               |  10%
  |                                                                            
  |==============                                                        |  20%
  |                                                                            
  |=====================                                                 |  30%
  |                                                                            
  |============================                                          |  40%
  |                                                                            
  |===================================                                   |  50%
  |                                                                            
  |==========================================                            |  60%
  |                                                                            
  |=================================================                     |  70%
  |                                                                            
  |========================================================              |  80%
  |                                                                            
  |===============================================================       |  90%
  |                                                                            
  |======================================================================| 100%

bake(rec, new_data = NULL)
#> # A tibble: 4 × 8
#>   sample concentration time   wavelength tucker_.measures_1 tucker_.measures_2
#>    <int>         <dbl> <list> <list>                  <dbl>              <dbl>
#> 1      1            10 <int>  <int [12]>               5.42          -1.66e-15
#> 2      2            20 <int>  <int [12]>               1.81          -7.62e-16
#> 3      3            30 <int>  <int [12]>              -1.81           2.74e-16
#> 4      4            40 <int>  <int [12]>              -5.42           1.05e-15
#> # ℹ 2 more variables: tucker_.measures_3 <dbl>, tucker_.measures_4 <dbl>
```
