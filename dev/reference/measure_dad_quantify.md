# Calibrate and quantify one DAD track

Takes the integrated responses of one track, fits a calibration to the
standards, and predicts the other runs. It works with an external
standard or, with `internal_standard`, with the ratio to a second track.
Responses and concentrations are kept in separate tables.

## Usage

``` r
measure_dad_quantify(
  correspondence,
  observations,
  track_id,
  manifest,
  internal_standard = NULL,
  response = c("area", "height"),
  ...,
  conc_unit = NULL,
  revision = NULL
)
```

## Arguments

- correspondence:

  A
  [`measure_correspondence()`](https://jameshwade.github.io/measure/dev/reference/measure_correspondence.md)
  built from `observations`.

- observations:

  A result of
  [`measure_dad_observations()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_observations.md).

- track_id:

  The track to quantify.

- manifest:

  A data frame with one row per run to use, which may be only some of
  the runs in `correspondence`: `run_id`, `sample_type` (`"standard"`
  marks the calibration runs), `nominal_conc`, and optionally
  `internal_standard_conc`.

- internal_standard:

  Optional track of the internal standard. The response is then the
  analyte response divided by that of the internal standard, and
  multiplied by `internal_standard_conc` if the manifest has it.

- response:

  `"area"` or `"height"`.

- ...:

  Further arguments for
  [`measure_calibration_fit()`](https://jameshwade.github.io/measure/dev/reference/measure_calibration_fit.md),
  such as `model` or `weights`.

- conc_unit, revision:

  Concentration unit and name of the calibration.

## Value

A `measure_dad_quantitation`, a list with

- `responses`: one row per run with `response`, `internal_response`,
  `calibration_response`, `response_wavelength`, `status` and `outcome`.

- `calibration`: the
  [`measure_calibration_fit()`](https://jameshwade.github.io/measure/dev/reference/measure_calibration_fit.md)
  result.

- `results`: one row per run with `estimated_conc`, `reported_conc` and
  `outcome`. `reported_conc` is given only when `outcome` is `"ok"`.

## Details

A response counts only when its DAD result is usable and its track
assignment is settled. Otherwise `outcome` says why there is no number.
A standard without a usable response is left out of the calibration with
a warning. At least three standard levels are needed.

## See also

[`measure_correspondence_quantify()`](https://jameshwade.github.io/measure/dev/reference/measure_correspondence_quantify.md)
applies a calibration you already have.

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
[`measure_dad_refine()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_refine.md),
[`measure_dad_settings()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_settings.md),
[`measure_dad_trace()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_trace.md),
[`measure_dad_verify()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_verify.md),
[`write_measure_dad_evidence()`](https://jameshwade.github.io/measure/dev/reference/write_measure_dad_evidence.md)

## Examples

``` r
times <- seq(0, 4, by = 0.02)
wavelengths <- seq(220, 320, by = 4)
make_run <- function(conc) {
  list(
    data = conc * outer(dnorm(times, 2, 0.08), dnorm(wavelengths, 260, 12)),
    times = times, wavelengths = wavelengths
  )
}
batch <- measure_dad_batch(
  lapply(c(s1 = 1, s2 = 2, s3 = 4, unknown = 3), make_run),
  measure_dad_settings(
    windows = data.frame(start = 1, end = 3),
    deconvolve = list(shape = "gaussian", response_wavelength = 260)
  )
)
observations <- measure_dad_observations(batch)
tracks <- measure_correspondence(observations)
measure_dad_quantify(
  tracks, observations, tracks$tracks$track_id[1],
  manifest = data.frame(
    run_id = c("s1", "s2", "s3", "unknown"),
    sample_type = c("standard", "standard", "standard", "unknown"),
    nominal_conc = c(1, 2, 4, NA)
  ),
  conc_unit = "mg/L"
)
#> Warning: essentially perfect fit: summary may be unreliable
#> <measure_dad_quantitation>
#>   Calibration: external standard, 3 standards
#> # A tibble: 4 × 6
#>   run_id  sample_type nominal_conc reported_conc conc_unit outcome
#>   <chr>   <chr>              <dbl>         <dbl> <chr>     <chr>  
#> 1 s1      standard               1          1.00 mg/L      ok     
#> 2 s2      standard               2          2    mg/L      ok     
#> 3 s3      standard               4          4    mg/L      ok     
#> 4 unknown unknown               NA          3    mg/L      ok     
```
