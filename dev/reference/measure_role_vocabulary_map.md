# Map core sample roles to published vocabulary terms

Returns the core mapping between `measure` sample roles (`"blank"`,
`"standard"`, `"qc"`, `"reference"`, and `"sample"`) and published
vocabulary identifiers. Where no single unambiguous published term
covers the exact laboratory convention, an explicit `"local"` term is
recorded rather than a near match.

## Usage

``` r
measure_role_vocabulary_map()
```

## Value

A tibble with columns `role`, `vocabulary`, `term_id`,
`vocabulary_version`, `label`, and `note`.

## See also

[`measure_vocabularies()`](https://jameshwade.github.io/measure/dev/reference/measure_vocabularies.md),
[`set_measure_roles()`](https://jameshwade.github.io/measure/dev/reference/set_measure_roles.md)

## Examples

``` r
measure_role_vocabulary_map()
#> # A tibble: 5 × 6
#>   role      vocabulary term_id     vocabulary_version label                note 
#>   <chr>     <chr>      <chr>       <chr>              <chr>                <chr>
#> 1 blank     afo        AFR_0001122 2024-09            blank role           Allo…
#> 2 standard  afo        AFR_0001124 2024-09            standard role        Allo…
#> 3 qc        afo        AFR_0001123 2024-09            control sample role  Allo…
#> 4 reference afo        AFR_0001125 2024-09            reference sample ro… Allo…
#> 5 sample    afo        AFR_0001119 2024-09            sample role          Allo…
```
