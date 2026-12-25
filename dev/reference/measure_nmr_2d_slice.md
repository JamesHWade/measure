# Extract a bounded 2D ppm window from a `measure_nmr_2d` plane

Slices a `measure_nmr_2d` plane to `[min(f2_range), max(f2_range)]` in
`F2` and `[min(f1_range), max(f1_range)]` in `F1`, enforcing a hard
point-count budget (`max_points`) and preserving axis order and
dimension metadata.

## Usage

``` r
measure_nmr_2d_slice(x, f2_range = NULL, f1_range = NULL, max_points = 100000L)
```

## Arguments

- x:

  A `measure_nmr_2d` object.

- f2_range, f1_range:

  Optional length-2 numeric ppm intervals (order insensitive). `NULL`
  keeps the full axis.

- max_points:

  Maximum permitted grid points in the sliced window. Defaults to
  `100000L`.

## Value

A list containing `nd_tbl` (`measure_nd_tbl`), `f2_ppm`, `f1_ppm`,
`matrix`, `spec`, and `n_points`.

## See also

[`measure_read_bruker_2d()`](https://jameshwade.github.io/measure/dev/reference/measure_read_bruker_2d.md),
[`measure_nmr_2d_peaks()`](https://jameshwade.github.io/measure/dev/reference/measure_nmr_2d_peaks.md)

## Examples

``` r
hsqc_dir <- system.file("extdata", "ibuprofen-bruker-hsqc", package = "measure")
pl <- measure_read_bruker_2d(hsqc_dir, "ibu", "exp4", "src", experiment = "HSQC")
win <- measure_nmr_2d_slice(pl, f2_range = c(2.0, 4.0), f1_range = c(35, 55))
win$n_points
#> [1] 6324
```
