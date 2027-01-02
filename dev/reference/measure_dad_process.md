# Process one DAD run or a batch with the same settings

`measure_dad_process()` prepares one run, finds or takes its peak
windows, and decomposes each window. `measure_dad_batch()` does that for
many runs. A run that fails is recorded with its error and the others
continue.

## Usage

``` r
measure_dad_process(
  data,
  settings = measure_dad_settings(),
  run_id = NULL,
  blank = NULL
)

measure_dad_batch(runs, settings = measure_dad_settings(), blank = NULL)
```

## Arguments

- data:

  One run: a matrix, a
  [`measure_acquisition()`](https://jameshwade.github.io/measure/dev/reference/measure_acquisition.md),
  or a list of arguments for
  [`measure_dad_prepare()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_prepare.md)
  (for example `data`, `times`, `wavelengths` and `sample_id`).

- settings:

  A result of
  [`measure_dad_settings()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_settings.md).

- run_id:

  Name of the run. An acquisition has its own.

- blank:

  A prepared blank from
  [`measure_dad_prepare()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_prepare.md).
  For a batch, either one blank for all runs or a list of blanks named
  by run. Runs not named in the list get none.

- runs:

  A named list of runs. The names become run IDs. An element may also be
  a function without arguments that returns a run, so that reading a
  damaged file fails for that run only.

## Value

`measure_dad_process()` returns a `measure_dad_run`:

- `run_id`, `signal` (the whole prepared run), `peaks` (`NULL` with
  declared windows), `windows`, `settings`.

- `results`: one
  [`measure_dad_deconvolve()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_deconvolve.md)
  result per window.

- `summary`: one row per window, with `status`, `usable`,
  `n_components`, `supported_counts` and `message`. An error in one
  window gives the status `"error"`.

`measure_dad_batch()` returns a `measure_dad_batch`: `runs` (those that
finished), `summary` (all runs), `errors` (the condition of each failed
run) and `settings`.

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
make_run <- function(amount) {
  list(
    data = amount * outer(
      dnorm(times, 2, 0.1), dnorm(wavelengths, 260, 15)
    ),
    times = times, wavelengths = wavelengths
  )
}
settings <- measure_dad_settings(
  windows = data.frame(start = 1, end = 3),
  deconvolve = list(shape = "gaussian")
)
measure_dad_process(make_run(1), settings, run_id = "preview")
#> <measure_dad_run> preview
#> # A tibble: 1 × 5
#>   window_id status           usable n_components message
#>   <chr>     <chr>            <lgl>         <int> <chr>  
#> 1 W1        single_component TRUE              1 ""     

batch <- measure_dad_batch(
  list(a = make_run(1), b = make_run(2), broken = matrix(NA_real_, 9, 9)),
  settings
)
batch
#> <measure_dad_batch>
#>   Runs:     2 finished, 1 failed
#>   Windows:  2 usable, 1 not usable
#> # A tibble: 3 × 5
#>   run_id window_id status           n_components message                        
#>   <chr>  <chr>     <chr>                   <int> <chr>                          
#> 1 a      W1        single_component            1 ""                             
#> 2 b      W1        single_component            1 ""                             
#> 3 broken NA        error                      NA "81 cells of the array are mis…
```
