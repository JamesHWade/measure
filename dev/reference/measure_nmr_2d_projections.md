# Compute 1D F2 and F1 projections from a `measure_nmr_2d` plane

Compute 1D F2 and F1 projections from a `measure_nmr_2d` plane

## Usage

``` r
measure_nmr_2d_projections(
  x,
  method = c("skyline_abs", "skyline_signed", "sum_abs", "sum")
)
```

## Arguments

- x:

  A `measure_nmr_2d` object.

- method:

  Projection aggregation: `"skyline_abs"` (maximum absolute value,
  default), `"skyline_signed"` (signed extremum with largest magnitude),
  `"sum_abs"`, or `"sum"`.

## Value

A named list with `f2` and `f1`
[`new_measure_tbl()`](https://jameshwade.github.io/measure/dev/reference/new_measure_tbl.md)
projections.

## Examples

``` r
hsqc_dir <- system.file("extdata", "ibuprofen-bruker-hsqc", package = "measure")
pl <- measure_read_bruker_2d(hsqc_dir, "ibu", "exp4", "src", experiment = "HSQC")
proj <- measure_nmr_2d_projections(pl, method = "skyline_signed")
proj$f1
#> # A measure_tbl: 512 x 2
#>    location    value
#>       <dbl>    <dbl>
#>  1     153.  -17368.
#>  2     153.   16825 
#>  3     152.  -32561.
#>  4     152.  -67302.
#>  5     152.  -66332.
#>  6     151.  -90710 
#>  7     151. -123916.
#>  8     151.  -71548.
#>  9     150.   47338.
#> 10     150.   43460.
#> # ℹ 502 more rows
```
