# Plot a prepared DAD run

Plot a prepared DAD run

## Usage

``` r
# S3 method for class 'measure_dad_signal'
autoplot(object, type = c("prepared", "raw"), ...)
```

## Arguments

- object:

  A result of
  [`measure_dad_prepare()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_prepare.md).

- type:

  `"prepared"` shows the array after every operation, `"raw"` the array
  as supplied. Saturated readings are red.

- ...:

  Not used.

## Value

A ggplot object.

## See also

Other dad-analysis:
[`autoplot.measure_dad_deconvolution()`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_dad_deconvolution.md),
[`autoplot.measure_dad_peaks()`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_dad_peaks.md),
[`autoplot.measure_dad_run()`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_dad_run.md),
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
[`measure_dad_trace()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_trace.md),
[`measure_dad_verify()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_verify.md),
[`write_measure_dad_evidence()`](https://jameshwade.github.io/measure/dev/reference/write_measure_dad_evidence.md)

## Examples

``` r
run <- measure_dad_prepare(
  outer(dnorm(1:60, 30, 4), dnorm(1:8, 4, 2)),
  time_range = c(10, 50)
)
ggplot2::autoplot(run)

ggplot2::autoplot(run, type = "raw")
```
