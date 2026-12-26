# Determine which registered steps apply to a dataset

Evaluates declared applicability metadata for registered steps against a
dataset, recipe, measurement record, n-dimensional measurement, or
acquisition. Returns every matching step with a three-valued status
(`"applicable"`, `"not_applicable"`, or `"cannot_be_determined"`), a
plain- language reason, the specific declaration key that decided the
status, and the full declaration object used.

## Usage

``` r
measure_applicable_steps(
  data,
  roles = NULL,
  axis_spacing = NULL,
  axis_domain = NULL,
  packs = NULL,
  categories = NULL,
  techniques = NULL,
  check_packages = TRUE
)

# S3 method for class 'measure_applicability_tbl'
print(x, ...)

# S3 method for class 'measure_applicability_tbl'
summary(object, ...)
```

## Arguments

- data:

  A data frame (wide-format spectra, long-format measurements, or a
  tibble containing `measure_list`/`measure_nd_list` columns), a
  [`recipes::recipe()`](https://recipes.tidymodels.org/reference/recipe.html),
  a
  [`measure_record()`](https://jameshwade.github.io/measure/dev/reference/measure_record.md),
  a `measure_nd_tbl` or `measure_nd_list`, or a
  [`measure_acquisition()`](https://jameshwade.github.io/measure/dev/reference/measure_acquisition.md).

- roles:

  Optional character vector of explicitly declared context roles
  available in `data` (subset of `"blank"`, `"standard"`, `"qc"`,
  `"reference"`, `"outcome"`, `"batch"`, `"run_order"`, `"dilution"`,
  `"surrogate"`, `"calibration"`). Supply
  [`character()`](https://rdrr.io/r/base/character.html) to explicitly
  declare that none of those roles are present. When `NULL` (default),
  roles are read from a `recipe` or inferred from explicit role columns
  when present, and otherwise left undetermined
  (`"cannot_be_determined"` for steps that require them).

- axis_spacing:

  Optional explicit axis spacing declaration (`"regular"` or
  `"irregular"`). When `NULL`, determined via
  [`measure_axis_info()`](https://jameshwade.github.io/measure/dev/reference/measure_axis_info.md)
  for ingested measurements or left undetermined for raw tabular inputs.

- axis_domain:

  Optional explicit axis physical domain declaration (one of
  `"ft_frequency"`, `"time_domain"`, `"chromatographic"`,
  `"wavelength"`, `"mass_charge"`, or `"other"`). When `NULL`, inferred
  from explicit metadata (`axis_unit`/`axis_name` on `measure_record`,
  recipe location column names, or wide spectral column prefixes)
  without guessing from raw numeric ranges.

- packs:

  Optional character vector of pack names to filter by.

- categories:

  Optional character vector of step categories to filter by.

- techniques:

  Optional character vector of techniques to filter by.

- check_packages:

  Logical. If `TRUE` (default), steps declaring `optional_packages` that
  are not installed are marked `"not_applicable"`.

- x:

  A `measure_applicability_tbl` object.

- ...:

  Additional arguments forwarded to tibble printing.

- object:

  A `measure_applicability_tbl` object.

## Value

A tibble of class `measure_applicability_tbl` with columns:

- `step_name`: Registered step function name.

- `pack_name`: Owning package name.

- `category`: Step category.

- `technique`: Declared technique.

- `status`: One of `"applicable"`, `"not_applicable"`, or
  `"cannot_be_determined"`.

- `reason`: Plain-language explanation of the decision.

- `deciding_declaration`: Structured field path that decided `status`.

- `effect`: Declared step effect (or `NA_character_` if undeclared).

- `maturity`: Declared step maturity (or `NA_character_` if undeclared).

- `declarations`: List-column holding the step's
  `measure_step_applicability` object (or `NULL`).

## Details

This function reports **applicability only**. It does not rank methods
or claim that one applicable step is scientifically superior to another;
rows are returned in deterministic registry order.

## See also

[`measure_applicable_packs()`](https://jameshwade.github.io/measure/dev/reference/measure_applicable_packs.md),
[`measure_step_applicability()`](https://jameshwade.github.io/measure/dev/reference/measure_step_applicability.md),
[`measure_steps()`](https://jameshwade.github.io/measure/dev/reference/measure_steps.md),
[`check_measure_recipe()`](https://jameshwade.github.io/measure/dev/reference/check_measure_recipe.md)

## Examples

``` r
# Wide-format spectral table
wide_df <- tibble::tibble(
  sample_id = c("S1", "S2", "S3"),
  wn_1000 = c(0.1, 0.2, 0.3),
  wn_1004 = c(0.2, 0.4, 0.5),
  wn_1008 = c(0.15, 0.3, 0.35)
)
app <- measure_applicable_steps(wide_df, categories = c("io", "smoothing"))
app[, c("step_name", "status", "deciding_declaration")]
#> <measure_applicability_tbl [1 applicable | 9 not applicable | 0 undetermined]>
#> # A tibble: 10 × 3
#>    step_name                    status         deciding_declaration         
#>    <chr>                        <chr>          <chr>                        
#>  1 step_measure_input_long      not_applicable input_structure.data_format  
#>  2 step_measure_input_wide      applicable     all_declared_requirements_met
#>  3 step_measure_output_long     not_applicable input_structure.data_format  
#>  4 step_measure_output_wide     not_applicable input_structure.data_format  
#>  5 step_measure_savitzky_golay  not_applicable input_structure.data_format  
#>  6 step_measure_smooth_ma       not_applicable input_structure.data_format  
#>  7 step_measure_smooth_median   not_applicable input_structure.data_format  
#>  8 step_measure_smooth_gaussian not_applicable input_structure.data_format  
#>  9 step_measure_smooth_wavelet  not_applicable input_structure.data_format  
#> 10 step_measure_filter_fourier  not_applicable input_structure.data_format  
```
