# Check Measure Recipe Structure

Validates that a recipe is properly structured for measure operations.
Checks for common issues like missing input steps, incompatible column
types, and role conflicts.

## Usage

``` r
check_measure_recipe(recipe, strict = TRUE, check_applicability = FALSE)
```

## Arguments

- recipe:

  A recipe object to validate.

- strict:

  Logical. If TRUE (default), returns errors as a tibble. If FALSE,
  issues cli warnings and returns the recipe invisibly.

- check_applicability:

  Logical. If `TRUE`, also evaluates each registered `measure` step in
  `recipe` against its declared applicability metadata via
  [`measure_applicable_steps()`](https://jameshwade.github.io/measure/dev/reference/measure_applicable_steps.md)
  and appends any `"not_applicable"` findings as warnings. Defaults to
  `FALSE` to preserve compact structural checks.

## Value

If `strict = TRUE`, returns a tibble with columns:

- level:

  Severity: "error", "warning", or "info"

- check:

  Name of the check that triggered the message

- message:

  Description of the issue

If `strict = FALSE`, returns the recipe invisibly after printing
warnings.

## Details

`check_measure_recipe()` validates a recipe *after* it has been written.
To discover which registered steps can be applied to a dataset *before*
writing a recipe, use
[`measure_applicable_steps()`](https://jameshwade.github.io/measure/dev/reference/measure_applicable_steps.md).

The following checks are performed:

**Errors** (will cause failures):

- No input step (`step_measure_input_*`)

- Output step before input step

- Multiple input steps

**Warnings** (may cause issues):

- No output step (data stays in internal format)

- Processing steps after output step

- No predictor columns identified

**Info** (suggestions):

- Large number of measurement columns (consider dimension reduction)

- No ID column identified

## Examples

``` r
library(recipes)

# Check a properly structured recipe
rec <- recipe(water + fat + protein ~ ., data = meats_long) |>
  update_role(id, new_role = "id") |>
  step_measure_input_long(transmittance, location = vars(channel)) |>
  step_measure_snv() |>
  step_measure_output_wide()

check_measure_recipe(rec)
#> # A tibble: 0 × 3
#> # ℹ 3 variables: level <chr>, check <chr>, message <chr>

# Check a recipe missing an input step
bad_rec <- recipe(water + fat + protein ~ ., data = meats_long) |>
  step_measure_snv()

check_measure_recipe(bad_rec)
#> # A tibble: 3 × 3
#>   level   check     message                                                     
#>   <chr>   <chr>     <chr>                                                       
#> 1 error   no_input  Recipe has no input step. Add step_measure_input_wide() or …
#> 2 warning no_output Recipe has no output step. Data will remain in internal .me…
#> 3 info    no_id     No ID column identified. Consider using update_role(col, ne…
```
