# Read one band of a DAD run as a chromatogram

Read one band of a DAD run as a chromatogram

## Usage

``` r
measure_dad_trace(
  x,
  wavelength_range = NULL,
  summary = c("mean", "sum", "max")
)
```

## Arguments

- x:

  A result of
  [`measure_dad_prepare()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_prepare.md).

- wavelength_range:

  Optional increasing pair. The default uses every wavelength.

- summary:

  How to combine the wavelengths: `"mean"`, `"sum"` or `"max"`.

## Value

A
[`new_measure_tbl()`](https://jameshwade.github.io/measure/dev/reference/new_measure_tbl.md)
with time in `location`.

## See also

Other dad-analysis:
[`autoplot.measure_dad_deconvolution()`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_dad_deconvolution.md),
[`autoplot.measure_dad_peaks()`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_dad_peaks.md),
[`autoplot.measure_dad_run()`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_dad_run.md),
[`autoplot.measure_dad_signal()`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_dad_signal.md),
[`measure_dad_candidate()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_candidate.md),
[`measure_dad_deconvolve()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_deconvolve.md),
[`measure_dad_engines()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_engines.md),
[`measure_dad_observations()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_observations.md),
[`measure_dad_peaks()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_peaks.md),
[`measure_dad_prepare()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_prepare.md),
[`measure_dad_process()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_process.md),
[`measure_dad_purity()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_purity.md),
[`measure_dad_quantify()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_quantify.md),
[`measure_dad_refine()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_refine.md),
[`measure_dad_settings()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_settings.md),
[`measure_dad_verify()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_verify.md),
[`write_measure_dad_evidence()`](https://jameshwade.github.io/measure/dev/reference/write_measure_dad_evidence.md)

## Examples

``` r
values <- outer(dnorm(1:40, 20, 3), dnorm(1:8, 4, 2))
run <- measure_dad_prepare(values)
measure_dad_trace(run, c(3, 5))
#> # A measure_tbl: 40 x 2
#>    location    value
#>       <dbl>    <dbl>
#>  1        1 4.77e-11
#>  2        2 3.72e-10
#>  3        3 2.60e- 9
#>  4        4 1.63e- 8
#>  5        5 9.11e- 8
#>  6        6 4.56e- 7
#>  7        7 2.05e- 6
#>  8        8 8.20e- 6
#>  9        9 2.94e- 5
#> 10       10 9.45e- 5
#> # ℹ 30 more rows
```
