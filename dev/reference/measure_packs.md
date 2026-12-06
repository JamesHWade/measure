# List Registered Technique Packs

Returns a tibble of all registered technique packs, including the core
`measure` package.

## Usage

``` r
measure_packs(include_applicability = FALSE)
```

## Arguments

- include_applicability:

  Logical. If `TRUE`, includes the `applicability` list-column holding
  each pack's
  [`measure_pack_applicability()`](https://jameshwade.github.io/measure/dev/reference/measure_pack_applicability.md)
  declaration (or `NULL`). Defaults to `FALSE` for compact output.

## Value

A tibble with columns:

- `name`: Package name

- `technique`: Technique category (e.g., "general", "SEC/GPC")

- `version`: Package version

- `description`: Brief description

- `applicability`: (only when `include_applicability = TRUE`)
  list-column of `measure_pack_applicability` objects or `NULL`.

## See also

[`measure_steps()`](https://jameshwade.github.io/measure/dev/reference/measure_steps.md),
[`register_measure_pack()`](https://jameshwade.github.io/measure/dev/reference/register_measure_pack.md),
[`measure_applicable_packs()`](https://jameshwade.github.io/measure/dev/reference/measure_applicable_packs.md)

## Examples

``` r
measure_packs()
#> # A tibble: 1 × 4
#>   name    technique version    description                         
#>   <chr>   <chr>     <chr>      <chr>                               
#> 1 measure general   0.0.1.9004 Core measurement preprocessing steps
```
