# Check a DAD peak for more than one spectrum

`measure_dad_purity()` asks whether the spectrum changes across a peak.
It compares every scan with the spectrum at the apex, counts spectrally
distinct components, and runs an evolving factor analysis in a moving
window.

## Usage

``` r
measure_dad_purity(
  data,
  ...,
  time_range = NULL,
  wavelength_range = NULL,
  noise_time_range = NULL,
  noise_multiplier = 3,
  angle_floor = 0.2,
  min_signal_frac = 0.1,
  efa_window = 5L
)
```

## Arguments

- data:

  A result of
  [`measure_dad_prepare()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_prepare.md),
  a numeric matrix, or a
  [`measure_acquisition()`](https://jameshwade.github.io/measure/dev/reference/measure_acquisition.md).

- ...:

  For a matrix or an acquisition, arguments for
  [`measure_dad_prepare()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_prepare.md),
  such as `times`, `wavelengths`, `blank` or `baseline`.

- time_range, wavelength_range:

  Optional increasing pairs that select the peak. They apply after
  preparation, so a baseline sees the whole run.

- noise_time_range:

  Optional time pair with no peaks. The noise at each wavelength is then
  the scatter about a straight line in that stretch. Otherwise it comes
  from differences between neighboring scans, which is too low for a
  detector that smooths its output.

- noise_multiplier:

  How many times the noise a difference must reach.

- angle_floor:

  Smallest angle, in degrees, that counts as a difference.

- min_signal_frac:

  Scans below this fraction of the largest signal are left out of the
  decision.

- efa_window:

  Number of scans in the moving window.

## Value

A `measure_dad_purity` object, a list with

- `is_spectrally_homogeneous`: `TRUE` when no scan differs from the apex
  by more than the noise allows and not even a slight sign of a second
  component was found.

- `purity_angle`, `purity_threshold`, `max_purity_ratio`: the largest
  angle to the apex spectrum in degrees, the threshold at the worst
  scan, and the largest ratio of angle to threshold.

- `estimated_rank`, `possible_rank`: spectrally distinct components with
  a clear excess over the noise, and with a slight one.

- `singular_values`, `variance_explained_1`, `reference_spectrum`,
  `noise_sd`, `wavelengths`.

- `profile`: one row per scan, with the angle, its threshold and the
  three leading singular values of the moving window.

- `saturated_scans`, `saturation_assessed`: the number of saturated
  scans, and whether every reading was checked.

- `units`, `operations`, `caveat`.

## Details

A peak with one spectrum throughout is *spectrally homogeneous*. That
does not show it is chemically pure. Two compounds with the same
spectrum, or one that does not absorb, look homogeneous however much
they overlap.

## References

Keller, H. R., & Massart, D. L. (1991). Peak purity control in liquid
chromatography with photodiode-array detection by a fixed size moving
window evolving factor analysis. *Analytica Chimica Acta*, 246(2),
379-390.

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
two <- outer(dnorm(times, 1.9, 0.12), dnorm(wavelengths, 250, 12)) +
  outer(dnorm(times, 2.1, 0.12), dnorm(wavelengths, 280, 12)) +
  rnorm(length(times) * length(wavelengths), sd = 1e-4)
measure_dad_purity(two, times = times, wavelengths = wavelengths)
#> <measure_dad_purity>
#>   Spectra:          more than one spectrum across the peak
#>   Distinct spectra: 2
#>   Largest angle:    38.7 degrees (threshold 0.561 at the worst scan, ratio 58.9)
#>   Saturation:       not assessed
```
