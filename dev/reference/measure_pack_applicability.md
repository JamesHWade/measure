# Declare applicability metadata for a registered technique pack

Constructs a validated `measure_pack_applicability` specification
describing which data formats, dimensionalities, techniques, and context
roles a technique pack supports when registered via
[`register_measure_pack()`](https://jameshwade.github.io/measure/dev/reference/register_measure_pack.md).

## Usage

``` r
measure_pack_applicability(
  data_formats = c("tabular_wide", "tabular_long", "measure_list"),
  ndim = "1d",
  required_roles = character(),
  maturity = c("stable", "reference_verified", "experimental", "superseded")
)
```

## Arguments

- data_formats:

  Character vector of supported input representations from
  `"tabular_wide"`, `"tabular_long"`, `"tabular_features"`,
  `"measure_list"`, `"measure_nd_list"`, `"acquisition"`.

- ndim:

  Character vector of supported dimensionalities (`"1d"`, `"nd"`).

- required_roles:

  Optional character vector of sample/column roles typically required by
  the pack's workflows.

- maturity:

  Pack maturity level: `"reference_verified"`, `"stable"`,
  `"experimental"`, or `"superseded"`.

## Value

A validated S3 list of class `measure_pack_applicability`.

## See also

[`measure_step_applicability()`](https://jameshwade.github.io/measure/dev/reference/measure_step_applicability.md),
[`register_measure_pack()`](https://jameshwade.github.io/measure/dev/reference/register_measure_pack.md),
[`measure_applicable_packs()`](https://jameshwade.github.io/measure/dev/reference/measure_applicable_packs.md)

## Examples

``` r
measure_pack_applicability(
  data_formats = c("measure_list", "tabular_long"),
  ndim = "1d",
  maturity = "stable"
)
#> $data_formats
#> [1] "measure_list" "tabular_long"
#> 
#> $ndim
#> [1] "1d"
#> 
#> $required_roles
#> character(0)
#> 
#> $maturity
#> [1] "stable"
#> 
#> attr(,"class")
#> [1] "measure_pack_applicability"
```
