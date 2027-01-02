# Refit a batch with one spectrum per compound

Runs that hold the same compound should show the same spectrum for it.
`measure_dad_refine()` averages the spectra along each track of a
correspondence, weighted by area, and refits every usable window with
those spectra held fixed.

## Usage

``` r
measure_dad_refine(
  batch,
  correspondence,
  revision,
  min_runs = 2L,
  min_cosine = 0.98,
  response_wavelength = NULL
)
```

## Arguments

- batch:

  A result of
  [`measure_dad_batch()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_process.md).

- correspondence:

  A
  [`measure_correspondence()`](https://jameshwade.github.io/measure/dev/reference/measure_correspondence.md)
  built from
  [`measure_dad_observations()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_observations.md)
  of the same batch.

- revision:

  Name of the new assignment revision. It must not have been used
  before.

- min_runs:

  Fewest usable runs in a track before its common spectrum is used.

- min_cosine:

  A component whose own spectrum is less similar than this to the common
  one contradicts its assignment. It is taken out of the track.

- response_wavelength:

  The `response_wavelength` given to
  [`measure_dad_observations()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_observations.md)
  when the correspondence was built, or `NULL` if none was. The areas of
  the correspondence must match the batch at this wavelength.

## Value

A `measure_dad_refinement`: `batch` and `correspondence`, both updated,
`observations` of the new batch, `spectra` (one common spectrum per
track) and `changes` (one row per component, with the area before and
after and the outcome).

## Details

Only usable windows take part, and only when every component of the
window is in a track with a common spectrum. An unresolved window stays
unresolved: a spectrum from other runs does not show how many components
it has.

The refit replaces the first fit when its residual is at most
`max_noise_ratio` times the noise, or at most 10% larger than before.
Otherwise the first fit stays, and `changes` says so.

The earlier correspondence is not changed. The new one has the new
revision and a history row for every component whose area or track
changed.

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
[`measure_dad_settings()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_settings.md),
[`measure_dad_trace()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_trace.md),
[`measure_dad_verify()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_verify.md),
[`write_measure_dad_evidence()`](https://jameshwade.github.io/measure/dev/reference/write_measure_dad_evidence.md)

## Examples

``` r
times <- seq(0, 4, by = 0.02)
wavelengths <- seq(220, 320, by = 4)
set.seed(1)
make_run <- function(amount) {
  list(
    data = amount *
      outer(dnorm(times, 1.8, 0.08), dnorm(wavelengths, 250, 12)) +
      outer(dnorm(times, 2.2, 0.08), dnorm(wavelengths, 280, 12)) +
      rnorm(length(times) * length(wavelengths), sd = 2e-4),
    times = times, wavelengths = wavelengths
  )
}
batch <- measure_dad_batch(
  list(a = make_run(1), b = make_run(0.3)),
  measure_dad_settings(
    windows = data.frame(start = 1, end = 3),
    deconvolve = list(shape = "gaussian", response_wavelength = 264)
  )
)
tracks <- measure_correspondence(measure_dad_observations(batch))
refined <- measure_dad_refine(batch, tracks, revision = "refined-1")
refined$changes
#> # A tibble: 4 × 7
#>   run_id feature_id track_id cosine area_before area_after outcome
#>   <chr>  <chr>      <chr>     <dbl>       <dbl>      <dbl> <chr>  
#> 1 a      W1:C1      TRK-001   1.000     0.0168     0.0168  refined
#> 2 a      W1:C2      TRK-002   1.000     0.0137     0.0137  refined
#> 3 b      W1:C1      TRK-001   1.000     0.00505    0.00505 refined
#> 4 b      W1:C2      TRK-002   1.000     0.0137     0.0137  refined
```
