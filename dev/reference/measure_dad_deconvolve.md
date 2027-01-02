# Separate overlapping peaks in a DAD run

`measure_dad_deconvolve()` splits a time by wavelength window into
components, each with an elution profile and a spectrum. It also reports
whether the data settle that answer. Read `status` before you use any
number.

## Usage

``` r
measure_dad_deconvolve(
  data,
  ...,
  time_range = NULL,
  wavelength_range = NULL,
  noise_time_range = NULL,
  n_components = "auto",
  max_components = 4L,
  engine = c("native", "mocca2"),
  method = c("parametric", "mcr_als"),
  shape = c("auto", "bemg", "emg", "fraser_suzuki", "ghvl", "bigaussian",
    "bigaussian_tailing", "gaussian"),
  profile_refinement = c("none", "nonnegative"),
  unimodality = TRUE,
  response_wavelength = NULL,
  min_snr = 10,
  min_points = 5L,
  min_r2 = 0.9,
  min_improvement = 0.5,
  min_explained = 1e-04,
  max_spectral_cosine = 0.995,
  max_overlap = 0.05,
  max_noise_ratio = 1.1,
  max_area_shift = 0.1,
  r2_threshold = 0.995,
  max_iter = 300L,
  tol = 1e-06,
  seed = 1L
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

- n_components:

  A number of components, or `"auto"` to compare counts up to
  `max_components`.

- max_components:

  Largest count that `"auto"` tries.

- engine:

  `"native"`, or `"mocca2"` for the optional Python backend. See
  [`measure_dad_engines()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_engines.md).

- method:

  `"parametric"` fits a peak shape to every component. `"mcr_als"`
  (native only) assumes no shape.

- shape:

  Peak shape for `"parametric"`. `"auto"` starts with `"bemg"` and tries
  others only when that misses the data: see *Peak shape*. Name one to
  keep it: `"bemg"`, `"emg"`, `"fraser_suzuki"`, `"ghvl"`,
  `"bigaussian"`, `"bigaussian_tailing"` or `"gaussian"`. Not every
  engine has every shape.

- profile_refinement:

  `"nonnegative"` drops the peak shape after the fit and solves for
  non-negative profiles.

- unimodality:

  For `"mcr_als"`, allow only one maximum per profile?

- response_wavelength:

  Wavelength at which `height` and `area` are reported. The nearest
  channel is used. The default is each component's own maximum. Set it
  when you compare runs.

- min_snr, min_points:

  Smallest signal-to-noise ratio, and fewest scans above a tenth of the
  peak height, that support a decomposition.

- min_r2:

  Smallest explained variance of a usable fit.

- min_improvement, min_explained:

  A further component must remove at least this fraction of the
  residual, and at least this fraction of the signal energy. When the
  spectra alone call for it, it only has to fit better than chance.

- max_spectral_cosine:

  Two components with more similar spectra than this cannot be told
  apart by their spectra.

- max_overlap:

  Components with the same spectrum still count as separate when less
  than this fraction of the smaller one lies under the other.

- max_noise_ratio:

  Largest residual, as a multiple of the noise, at which a fit without a
  peak shape counts as complete.

- max_area_shift:

  Largest fraction by which an area may be open before the split is
  called unidentifiable. It applies to `total_area`. With a fitted peak
  shape it is compared with twice the standard error and with a second
  solution. Without one it is compared with the whole range of the area.

- r2_threshold:

  Share of the squared signal that a fit must explain, which is also
  where MOCCA2 stops adding components. A fit below it whose residual is
  clearly larger than the noise is not usable. Reaching it proves
  nothing.

- max_iter, tol:

  Limits for the native engine. MOCCA2 sets its own.

- seed:

  Seed for the random start of the MOCCA2 spectral clustering. R's
  random numbers are not touched.

## Value

A `measure_dad_deconvolution`, a list with

- `status`, `usable`, `conditions`: see *Status*.

- `n_components`, `supported_counts`: the count shown, and every count
  the data support.

- `candidates`: one row per count tried, with the fit, convergence,
  largest spectral cosine and whether the count is supported.
  `candidate_fits` holds the profiles and spectra of each.

- `components`: one row per component.

- `shape_comparison`: when shapes were compared, the residual of each at
  the count shown and one more, and the largest difference from the
  areas shown.

- `profiles` (time by component), `spectra` (component by wavelength,
  each with unit length), `wavelength_areas`, `reconstruction`,
  `residuals`.

- `r_squared`, `rmse`, `noise_ratio`: fit statistics. `noise_ratio` is
  the residual relative to the noise and is near 1 for a complete fit.
  High explained variance does not show that the split is right.

- `spectral_cosine`, `profile_overlap`, `purity`.

- `ms_evidence`: for an acquisition with MS scans, the scan nearest each
  apex.

- `signal`: the prepared window, with the raw array and every operation.

- `engine`, `settings`: the engine, its version and every setting.

- `times`, `wavelengths`, `units`, `caveat`.

A component is a mathematical term in a model. It is not an identified
compound.

## Status

`status` is one of these. Only the first two are usable:

- `"resolved"`: two or more components, and both the spectra and the fit
  support that number.

- `"single_component"`: one component explains the data. It cannot rule
  out a second compound with the same spectrum under the same peak, or
  one that rises and falls at exactly the same times.

- `"ambiguous_count"`: more than one count is defensible. See
  `candidates`.

- `"unidentifiable"`: the components have nearly the same spectrum and
  overlap, or their areas can shift freely, so other splits fit as well.

- `"not_converged"`: the optimizer stopped before it finished.

- `"failed"`: the fit gave an error or explains too little.

- `"saturation_limited"`: saturated readings are in the window.

- `"insufficient_support"`: too few scans, too little signal, or a peak
  cut off by the window.

Several problems can occur together. `status` names the most serious
one, and `conditions` lists them all. Rows with `blocks = FALSE` are
notes that leave the result usable.

## How the count is judged

Two kinds of evidence must agree. The first is the number of spectrally
distinct components, from singular values compared with the noise. It
assumes no peak shape. The second is the smallest number of fitted
components after which one more does not help. Two peaks with the same
spectrum add to the second count and not the first, which makes the
result ambiguous unless the peaks are separated in time.

An optimizer can get stuck, so that one more component does not help
although two more would. While a fit leaves real signal behind, one
further count is tried before the search ends.

## Peak shape

A fit with the wrong shape can look good and still split the area
wrongly. So when the residual is more than 1.5 times the noise, or the
count depends on the shape, other shapes are fitted too: `"bemg"` for
tailing from the instrument, `"fraser_suzuki"` for skewed peaks, and
`"ghvl"` for an overloaded column (see
[`ghvl_peak_model()`](https://jameshwade.github.io/measure/dev/reference/ghvl_peak_model.md)).
`shape_comparison` lists them.

With `shape = "auto"`, the best fit is shown, or a simpler shape that
fits as well. A note, `"shape_replaced"`, says so when it is not
`"bemg"`. MOCCA2 has no `"ghvl"`, so the native engine fits that one for
comparison only.

The result is not usable in two more cases:

- Another shape fits about as well but moves an area by more than
  `max_area_shift` (`"shapes_disagree"`).

- One more component, of any shape, removes at least `min_improvement`
  of the squared residual (`"count_not_settled"`). One odd peak can also
  imitate two ordinary ones. So a shape that replaces `"bemg"` must fit
  clearly better than `"bemg"` does with one more component.

A shape you name is checked the same way, but never replaced. For a
calibration, consider naming one shape, so that all runs are integrated
alike.

## Area range

`area_low` and `area_high` show how far each area can move if you
require only non-negative profiles and spectra, for one overlapping pair
at a time. A wide range means the split depends on the assumed peak
shape. It is not a confidence interval.

Both columns, and `area_se`, belong to `area` at `response_wavelength`.
Whether the split is usable is judged on `total_area`. So check them
when you report a component at a wavelength where it absorbs weakly.

`area_se` is the standard error of the area with the fitted shape. It
covers noise and the trade-off between overlapping peaks. When the shape
misses the data, the residuals form lobes instead of speckle, and the
error grows to match. It is an approximation: for barely separated peaks
it can be too small, and it is missing when no shape was fitted.

Sometimes two quite different splits fit equally well with the same
shape. When areas can move, the fit is repeated from both ends of the
range, and a second solution makes the result `"unidentifiable"`.

## Descriptors

`tidy(x, "descriptors")` gives the definition and unit of every column
in `components`.

## References

Oboril, J., Haas, C. P., Lubbesmeyer, M., Nicholls, R., Gressling, T.,
Jensen, K. F., Volpin, G., & Hillenbrand, J. (2024). Automated
processing of chromatograms: a comprehensive python package with a GUI
for intelligent peak identification and deconvolution in chemical
reaction analysis. *Digital Discovery*, 3(10), 2041-2051.
[doi:10.1039/D4DD00214H](https://doi.org/10.1039/D4DD00214H)

Jaumot, J., de Juan, A., & Tauler, R. (2015). MCR-ALS GUI 2.0: New
features and applications. *Chemometrics and Intelligent Laboratory
Systems*, 140, 1-12.

## See also

Other dad-analysis:
[`autoplot.measure_dad_deconvolution()`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_dad_deconvolution.md),
[`autoplot.measure_dad_peaks()`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_dad_peaks.md),
[`autoplot.measure_dad_run()`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_dad_run.md),
[`autoplot.measure_dad_signal()`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_dad_signal.md),
[`measure_dad_candidate()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_candidate.md),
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
noise <- rnorm(length(times) * length(wavelengths), sd = 0.05)
early <- 100 * exp(-0.5 * ((times - 1.9) / 0.1)^2)
late <- 60 * exp(-0.5 * ((times - 2.15) / 0.1)^2)
spectrum_a <- exp(-0.5 * ((wavelengths - 250) / 12)^2)
spectrum_b <- exp(-0.5 * ((wavelengths - 280) / 12)^2)

# Different spectra: the two peaks can be separated.
different <- outer(early, spectrum_a) + outer(late, spectrum_b) + noise
measure_dad_deconvolve(
  different, times = times, wavelengths = wavelengths, shape = "gaussian"
)
#> <measure_dad_deconvolution>
#>   Status:      resolved
#>                components separated, and the count is supported
#>   Engine:      native 0.0.1.9005, parametric (gaussian)
#>   Components:  2 shown; the data support 2
#>   Fit:         residual 0.987 times the noise, R2 0.99998 (not proof of purity)
#>   Notes:
#>   * saturation_not_assessed: Saturation is not assessed for any readings
#> # A tibble: 2 × 8
#>   component_id apex_time response_wavelength height  area area_low area_high
#>   <chr>            <dbl>               <dbl>  <dbl> <dbl>    <dbl>     <dbl>
#> 1 C1                1.90                 248   98.6  24.7     24.7      24.8
#> 2 C2                2.15                 280   60.0  15.0     15.0      15.1
#> # ℹ 1 more variable: area_se <dbl>
#>   Components are terms in a model, not identified compounds.

# The same spectrum: the count is ambiguous, and the result says so.
same <- outer(early + late, spectrum_a) + noise
measure_dad_deconvolve(
  same, times = times, wavelengths = wavelengths, shape = "gaussian"
)
#> <measure_dad_deconvolution>
#>   Status:      ambiguous_count
#>                UNRESOLVED: the number of components is ambiguous
#>   Engine:      native 0.0.1.9005, parametric (gaussian)
#>   Components:  1 shown; the data support 1 or 2
#>   Fit:         residual 43.9 times the noise, R2 0.96481 (not proof of purity)
#>   Problems:
#>   * count_not_settled: The peak shape calls for 2 components, but the
#>     spectra show only 1. Extra components could share a spectrum, or one
#>     peak could have another shape.
#>   * signal_left_over: The residual is 43.9 times the noise, so the
#>     components shown do not explain all of the signal.
#>   Notes:
#>   * saturation_not_assessed: Saturation is not assessed for any readings
#>   Counts compared:
#> # A tibble: 3 × 6
#>   n_components supported converged r_squared noise_ratio max_spectral_cosine
#>          <int> <lgl>     <lgl>         <dbl>       <dbl>               <dbl>
#> 1            1 TRUE      TRUE          0.965       43.9               NA    
#> 2            2 TRUE      TRUE          1.000        1.00               1.000
#> 3            3 FALSE     TRUE          1.000        1.00               1.000
#>   These component values are not usable as results:
#> # A tibble: 1 × 8
#>   component_id apex_time response_wavelength height  area area_low area_high
#>   <chr>            <dbl>               <dbl>  <dbl> <dbl>    <dbl>     <dbl>
#> 1 C1                1.98                 248   93.6  40.6     40.6      40.6
#> # ℹ 1 more variable: area_se <dbl>
#>   Components are terms in a model, not identified compounds.
```
