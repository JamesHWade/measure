# Plot a DAD decomposition

Every plot carries the status. Components of a result that is not usable
are dashed, and the status is red.

## Usage

``` r
# S3 method for class 'measure_dad_deconvolution'
autoplot(
  object,
  type = c("profiles", "spectra", "planes", "residuals", "candidates", "raw"),
  wavelength = NULL,
  ...
)
```

## Arguments

- object:

  A result of
  [`measure_dad_deconvolve()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_deconvolve.md).

- type:

  What to draw:

  - `"profiles"`: the measured trace at one wavelength, each component
    and their sum.

  - `"spectra"`: component spectra, each scaled to unit length.

  - `"planes"`: the analyzed data and the reconstruction on one color
    scale.

  - `"residuals"`: data minus reconstruction, as a multiple of the
    noise.

  - `"candidates"`: the residual for every component count tried.

  - `"raw"`: the raw array, with the analyzed window outlined.

- wavelength:

  For `"profiles"`, the wavelength of the trace. The default is the one
  at which the weakest component shows best.

- ...:

  Not used.

## Value

A ggplot object.

## See also

Other dad-analysis:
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
[`measure_dad_trace()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_trace.md),
[`measure_dad_verify()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_verify.md),
[`write_measure_dad_evidence()`](https://jameshwade.github.io/measure/dev/reference/write_measure_dad_evidence.md)

## Examples

``` r
times <- seq(0, 4, by = 0.02)
wavelengths <- seq(220, 320, by = 4)
set.seed(1)
x <- measure_dad_deconvolve(
  outer(dnorm(times, 1.9, 0.1), dnorm(wavelengths, 250, 12)) +
    outer(dnorm(times, 2.2, 0.1), dnorm(wavelengths, 280, 12)) +
    rnorm(length(times) * length(wavelengths), sd = 5e-5),
  times = times, wavelengths = wavelengths, shape = "gaussian"
)
ggplot2::autoplot(x)

ggplot2::autoplot(x, type = "residuals")
```
