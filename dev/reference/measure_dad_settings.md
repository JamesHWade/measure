# Settings for DAD processing, and files that hold them

Collects the arguments of
[`measure_dad_prepare()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_prepare.md),
[`measure_dad_peaks()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_peaks.md)
and
[`measure_dad_deconvolve()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_deconvolve.md)
in one object.
[`measure_dad_process()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_process.md)
applies it to one run and
[`measure_dad_batch()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_process.md)
to many, so a preview and the batch cannot drift apart.

## Usage

``` r
measure_dad_settings(
  prepare = list(),
  peaks = list(),
  windows = NULL,
  deconvolve = list()
)

write_measure_dad_settings(settings, path)

read_measure_dad_settings(path)
```

## Arguments

- prepare, peaks, deconvolve:

  Named lists of arguments for the three functions. Leave out the data
  and anything that differs between runs, such as `run_id` or `blank`.

- windows:

  Optional data frame with `start` and `end`, and optionally
  `window_id`. Each row is one peak window, used for every run. Without
  it,
  [`measure_dad_peaks()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_peaks.md)
  finds the windows in each run.

- settings:

  A result of `measure_dad_settings()`.

- path:

  A file ending in `.json`.

## Value

`measure_dad_settings()` and `read_measure_dad_settings()` return a
`measure_dad_settings` object. `write_measure_dad_settings()` returns
`path` invisibly.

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
[`measure_dad_trace()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_trace.md),
[`measure_dad_verify()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_verify.md),
[`write_measure_dad_evidence()`](https://jameshwade.github.io/measure/dev/reference/write_measure_dad_evidence.md)

## Examples

``` r
settings <- measure_dad_settings(
  prepare = list(baseline = "arpls"),
  windows = data.frame(window_id = "pair", start = 1.2, end = 3),
  deconvolve = list(shape = "gaussian", response_wavelength = 260)
)
path <- tempfile(fileext = ".json")
write_measure_dad_settings(settings, path)
identical(read_measure_dad_settings(path), settings)
#> [1] TRUE
```
