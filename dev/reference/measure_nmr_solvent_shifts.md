# Standard NMR residual solvent and TMS chemical-shift reference table

Returns the standard residual solvent and TMS lock shifts in ppm for
\\^1\text{H}\\ and \\^{13}\text{C}\\ NMR spectroscopy following Fulmer
et al. (2010), together with typical residual water chemical shifts in
\\^1\text{H}\\ NMR.

## Usage

``` r
measure_nmr_solvent_shifts()
```

## Value

A tibble with columns `solvent`, `shift_1h_ppm`, `shift_13c_ppm`, and
`water_1h_ppm`.

## References

Fulmer, G. R., et al. (2010). NMR Chemical Shifts of Trace Impurities:
Common Laboratory Solvents, Organics, and Gases in Deuterated Solvents
Relevant to the Organometallic Chemist. *Organometallics*, 29(9),
2176-2179.

## See also

[`measure_reference_nmr()`](https://jameshwade.github.io/measure/dev/reference/measure_reference_nmr.md),
[`measure_nmr_extract_multiplets()`](https://jameshwade.github.io/measure/dev/reference/measure_nmr_extract_multiplets.md)

## Examples

``` r
measure_nmr_solvent_shifts()
#> # A tibble: 12 × 4
#>    solvent     shift_1h_ppm shift_13c_ppm water_1h_ppm
#>    <chr>              <dbl>         <dbl>        <dbl>
#>  1 TMS                 0             0           NA   
#>  2 CDCl3               7.26         77.2          1.56
#>  3 DMSO-d6             2.5          39.5          3.33
#>  4 CD3OD               3.31         49            4.87
#>  5 D2O                 4.79         NA            4.79
#>  6 CD3CN               1.94          1.32         2.13
#>  7 acetone-d6          2.05         29.8          2.84
#>  8 C6D6                7.16        128.           0.4 
#>  9 CD2Cl2              5.32         53.8          1.52
#> 10 THF-d8              1.72         67.2          2.46
#> 11 toluene-d8          2.08         20.4          0.43
#> 12 pyridine-d5         8.74        150.           4.92
```
