# Determine which registered technique packs apply to a dataset

Evaluates pack-level applicability declarations (and falls back to the
aggregate of a pack's registered steps when a pack has no separate pack
declaration) against `data`.

## Usage

``` r
measure_applicable_packs(
  data,
  roles = NULL,
  axis_spacing = NULL,
  axis_domain = NULL,
  check_packages = TRUE
)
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

- check_packages:

  Logical. If `TRUE` (default), steps declaring `optional_packages` that
  are not installed are marked `"not_applicable"`.

## Value

A tibble with columns `pack_name`, `technique`, `version`, `status`,
`reason`, `deciding_declaration`, `n_applicable_steps`, `n_total_steps`,
and `declarations`.

## See also

[`measure_applicable_steps()`](https://jameshwade.github.io/measure/dev/reference/measure_applicable_steps.md),
[`measure_pack_applicability()`](https://jameshwade.github.io/measure/dev/reference/measure_pack_applicability.md),
[`measure_packs()`](https://jameshwade.github.io/measure/dev/reference/measure_packs.md)

## Examples

``` r
nd <- new_measure_nd_tbl(
  location_1 = c(1, 2),
  location_2 = c(254, 280),
  value = c(0.1, 0.5)
)
measure_applicable_packs(nd)
#> # A tibble: 1 × 9
#>   pack_name technique version    status     reason          deciding_declaration
#>   <chr>     <chr>     <chr>      <chr>      <chr>           <chr>               
#> 1 measure   general   0.0.1.9004 applicable All declared p… all_declared_requir…
#> # ℹ 3 more variables: n_applicable_steps <int>, n_total_steps <int>,
#> #   declarations <list>
```
