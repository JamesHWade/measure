# Turn DAD components into observations for run-to-run matching

Returns one row per component in the form
[`measure_correspondence()`](https://jameshwade.github.io/measure/dev/reference/measure_correspondence.md)
takes. Components of a result that is not usable do not pass as numbers:
by default their area, height and width are left out, with a warning.

## Usage

``` r
measure_dad_observations(
  x,
  response_wavelength = NULL,
  unresolved = c("withhold", "exclude", "error"),
  method_id = NULL
)
```

## Arguments

- x:

  A result of
  [`measure_dad_deconvolve()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_deconvolve.md),
  [`measure_dad_process()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_process.md)
  or
  [`measure_dad_batch()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_process.md).

- response_wavelength:

  Wavelength at which to report area and height. The default is the one
  each component was reported at. Areas of one compound can only be
  compared between runs at the same wavelength.

- unresolved:

  What to do with components whose result is not usable: `"withhold"`
  keeps the row with its retention time and spectrum, so that it can be
  matched and does not look absent; `"exclude"` drops the row; `"error"`
  stops.

- method_id:

  Optional name of the chromatographic method.

## Value

A tibble with `run_id`, `feature_id` (window and component), `location`,
`width`, `area`, `height`, `record_level` (`"deconvolved_component"`),
`polarity`, `method_id`, `detector_id`, `source_id`, `source_sha256`,
`uv_spectrum` and `ms_spectrum`. The last is the MS1 scan nearest the
apex. It is empty when the acquisition has none or does not declare the
clock offsets of both detectors. Further columns lead back to the
evidence: `window_id`, `window_start`, `window_end`, `component_id`,
`status`, `usable`, `response_wavelength`, `area_low`, `area_high`,
`raw_first_row`, `raw_apex_row`, `raw_last_row`, `array_sha256`,
`engine` and `engine_version`.

## See also

[`measure_dad_refine()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_refine.md),
[`measure_dad_quantify()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_quantify.md)

Other dad-analysis:
[`autoplot.measure_dad_deconvolution()`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_dad_deconvolution.md),
[`autoplot.measure_dad_peaks()`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_dad_peaks.md),
[`autoplot.measure_dad_run()`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_dad_run.md),
[`autoplot.measure_dad_signal()`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_dad_signal.md),
[`measure_dad_candidate()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_candidate.md),
[`measure_dad_deconvolve()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_deconvolve.md),
[`measure_dad_engines()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_engines.md),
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
make_run <- function(shift) {
  list(
    data = outer(dnorm(times, 1.8 + shift, 0.08), dnorm(wavelengths, 250, 12)) +
      outer(dnorm(times, 2.2 + shift, 0.08), dnorm(wavelengths, 280, 12)),
    times = times, wavelengths = wavelengths
  )
}
batch <- measure_dad_batch(
  list(a = make_run(0), b = make_run(0.03)),
  measure_dad_settings(
    windows = data.frame(start = 1, end = 3),
    deconvolve = list(shape = "gaussian", response_wavelength = 264)
  )
)
observations <- measure_dad_observations(batch)
observations[c("run_id", "feature_id", "location", "area", "status")]
#> # A tibble: 4 × 5
#>   run_id feature_id location   area status  
#>   <chr>  <chr>         <dbl>  <dbl> <chr>   
#> 1 a      W1:C1          1.80 0.0168 resolved
#> 2 a      W1:C2          2.20 0.0137 resolved
#> 3 b      W1:C1          1.83 0.0168 resolved
#> 4 b      W1:C2          2.23 0.0137 resolved
measure_correspondence(observations, min_uv_cosine = 0.98)
#> <measure_correspondence>
#>   Revision: corr-v1 (runs = 2, observations = 4)
#>   Tracks: 2 (confirmed = 0, unresolved observations = 0)
#>   Evidence weights: rt=1, width=0, uv=2, ms=0 (min_sim=0.65)
```
