# Find peak windows in a DAD run

`measure_dad_peaks()` turns a prepared run into one trace, finds its
maxima, and groups them into time windows for
[`measure_dad_deconvolve()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_deconvolve.md).
Maxima that a filter removes stay in the table with the reason.

## Usage

``` r
measure_dad_peaks(
  data,
  contraction = c("mean", "max", "weighted_mean"),
  damping = 0.2,
  wavelength_range = NULL,
  time_range = NULL,
  min_rel_height = 0.01,
  min_height = 0,
  min_snr = 10,
  fwhm_range = NULL,
  width_at = 0.1,
  expand_borders = TRUE,
  merge_overlapping = TRUE,
  split_threshold = 0.05,
  noise_time_range = NULL,
  engine = c("native", "mocca2")
)
```

## Arguments

- data:

  A result of
  [`measure_dad_prepare()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_prepare.md).
  Correct the baseline first: borders and splitting assume the trace
  returns to zero.

- contraction:

  How to combine the wavelengths: `"mean"`, `"max"`, or
  `"weighted_mean"`, which gives noisy wavelengths less weight.

- damping:

  For `"weighted_mean"`, a number from 0 (weight by noise alone) to 1
  (equal weights).

- wavelength_range:

  Optional increasing pair used for the trace.

- time_range:

  Optional increasing pair. Maxima outside it are dropped.

- min_rel_height, min_height:

  Smallest prominence, as a fraction of the largest one and in signal
  units.

- min_snr:

  Smallest prominence divided by the noise.

- fwhm_range:

  Optional increasing pair of allowed widths at half prominence, in time
  units.

- width_at:

  Fraction of the prominence at which the first borders are set.

- expand_borders:

  Move each border outward until the trace is down to the noise and no
  longer falling?

- merge_overlapping:

  Put peaks with overlapping borders in one window?

- split_threshold:

  Split a window at a valley lower than this fraction of the smaller
  neighbor. `NULL` never splits.

- noise_time_range:

  Optional time pair without peaks for the noise estimate. Otherwise the
  noise is the scaled median absolute deviation of fourth differences.

- engine:

  `"native"`, or `"mocca2"` to let MOCCA2's `find_peaks()` choose the
  maxima and borders. `min_snr` and `fwhm_range` are then applied
  afterward, because MOCCA2 has neither.

## Value

A `measure_dad_peaks`, a list with

- `peaks`: one row per maximum with a prominence of at least five times
  the noise. It has `peak_id`, `window_id`, `apex_time`, `height`,
  `prominence`, `snr`, `fwhm`, `raw_row`, `kept` and `reason`.

- `windows`: `window_id`, `start`, `end`, `n_maxima`, and the first and
  last raw rows.

- `trace`, `noise`, `n_noise_maxima`, `units`, `settings`.

## Details

The `"max"` trace is always above zero where there is noise, so borders
can run far into the baseline, above all with MOCCA2. Prefer a mean.

Overlapping peaks belong in one window. Splitting them at a valley gives
each side part of the other's area;
[`measure_dad_deconvolve()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_deconvolve.md)
separates them instead. Keep `split_threshold` low for that reason.

MOCCA2 0.1.18 can lose the leftmost peak when it merges. Such a maximum
stays in `peaks` with the reason `"lost when MOCCA2 merged peaks"`, and
a warning is given.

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
times <- seq(0, 10, by = 0.02)
wavelengths <- seq(220, 320, by = 4)
set.seed(1)
run <- measure_dad_prepare(
  outer(
    100 * dnorm(times, 3, 0.1) + 40 * dnorm(times, 3.3, 0.1) +
      20 * dnorm(times, 7, 0.12),
    dnorm(wavelengths, 260, 15)
  ) + rnorm(length(times) * length(wavelengths), sd = 0.005),
  times, wavelengths
)
measure_dad_peaks(run)
#> <measure_dad_peaks>
#>   Engine:   native 0.0.1.9005, mean over wavelength
#>   Maxima:   3 kept, 0 filtered out, 137 below 5 times the noise
#>   Noise:    0.00104
#> # A tibble: 2 × 6
#>   window_id start   end n_maxima raw_first_row raw_last_row
#>   <chr>     <dbl> <dbl>    <int>         <int>        <int>
#> 1 W1         2.58  3.7         2           130          186
#> 2 W2         6.58  7.42        1           330          372
```
