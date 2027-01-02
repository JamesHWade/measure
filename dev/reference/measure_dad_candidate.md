# View another component count from a DAD decomposition

When the count is ambiguous,
[`measure_dad_deconvolve()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_deconvolve.md)
shows the smallest supported one. This function shows another count that
was fitted, without fitting again.

## Usage

``` r
measure_dad_candidate(x, n_components)
```

## Arguments

- x:

  A result of
  [`measure_dad_deconvolve()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_deconvolve.md).

- n_components:

  A count in `x$candidates`.

## Value

A `measure_dad_deconvolution` for that count. Choosing a count does not
settle it: an ambiguous result stays ambiguous, and a count the data do
not support is marked that way.

## See also

Other dad-analysis:
[`autoplot.measure_dad_deconvolution()`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_dad_deconvolution.md),
[`autoplot.measure_dad_peaks()`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_dad_peaks.md),
[`autoplot.measure_dad_run()`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_dad_run.md),
[`autoplot.measure_dad_signal()`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_dad_signal.md),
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
[`measure_dad_trace()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_trace.md),
[`measure_dad_verify()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_verify.md),
[`write_measure_dad_evidence()`](https://jameshwade.github.io/measure/dev/reference/write_measure_dad_evidence.md)

## Examples

``` r
times <- seq(0, 4, by = 0.02)
wavelengths <- seq(220, 320, by = 4)
pair <- exp(-0.5 * ((times - 1.9) / 0.1)^2) +
  exp(-0.5 * ((times - 2.2) / 0.1)^2)
x <- measure_dad_deconvolve(
  outer(pair, dnorm(wavelengths, 260, 15)),
  times = times, wavelengths = wavelengths, shape = "gaussian"
)
x$candidates[c("n_components", "r_squared", "supported", "shown")]
#> # A tibble: 3 × 4
#>   n_components r_squared supported shown
#>          <int>     <dbl> <lgl>     <lgl>
#> 1            1     0.921 TRUE      TRUE 
#> 2            2     1.000 TRUE      FALSE
#> 3            3     1.000 FALSE     FALSE
measure_dad_candidate(x, 2)$components[c("apex_time", "relative_area")]
#> # A tibble: 2 × 2
#>   apex_time relative_area
#>       <dbl>         <dbl>
#> 1      1.90         0.500
#> 2      2.20         0.500
```
