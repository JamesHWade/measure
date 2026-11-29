# Set Measure Roles in a Recipe

Batch assign roles to columns based on their detected types or explicit
patterns. This is a convenience wrapper around
[`recipes::update_role()`](https://recipes.tidymodels.org/reference/roles.html)
for common analytical data patterns.

## Usage

``` r
set_measure_roles(
  recipe,
  id_cols = NULL,
  blank_cols = NULL,
  qc_cols = NULL,
  standard_cols = NULL,
  metadata_cols = NULL,
  measure_cols = NULL
)
```

## Arguments

- recipe:

  A recipe object.

- id_cols:

  Column(s) to assign "id" role. Accepts tidyselect.

- blank_cols:

  Column(s) to assign "blank" role. Accepts tidyselect.

- qc_cols:

  Column(s) to assign "qc" role. Accepts tidyselect.

- standard_cols:

  Column(s) to assign "standard" role. Accepts tidyselect.

- metadata_cols:

  Column(s) to assign "metadata" role. Accepts tidyselect.

- measure_cols:

  Column(s) to assign "measure" role. Accepts tidyselect.

## Value

Updated recipe object with roles assigned.

## Details

Common roles for analytical chemistry workflows:

|           |                                           |
|-----------|-------------------------------------------|
| Role      | Purpose                                   |
| id        | Sample identifiers (not used in modeling) |
| blank     | Blank/background samples for subtraction  |
| qc        | Quality control samples                   |
| standard  | Calibration standards                     |
| metadata  | Sample metadata (not used in modeling)    |
| measure   | Measurement columns for input steps       |
| predictor | Columns used as model predictors          |
| outcome   | Target variable(s) for modeling           |

## Examples

``` r
library(recipes)

demo_data <- tibble::tibble(
  sample_id = c("S1", "S2", "S3"),
  batch = c("B1", "B1", "B2"),
  outcome = c(1.2, 2.4, 3.1),
  x1 = c(0.1, 0.2, 0.3),
  x2 = c(0.4, 0.5, 0.6)
)

rec <- recipe(outcome ~ ., data = demo_data) |>
  set_measure_roles(
    id_cols = sample_id,
    metadata_cols = batch
  )
summary(rec)
#> # A tibble: 5 × 4
#>   variable  type      role      source  
#>   <chr>     <list>    <chr>     <chr>   
#> 1 sample_id <chr [3]> id        original
#> 2 batch     <chr [3]> metadata  original
#> 3 x1        <chr [2]> predictor original
#> 4 x2        <chr [2]> predictor original
#> 5 outcome   <chr [2]> outcome   original
```
