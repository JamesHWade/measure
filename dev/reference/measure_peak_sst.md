# Compute Compendial Chromatographic Peak System Suitability Metrics

Calculates peak-level chromatographic system suitability descriptors
aligned with harmonized USP \<621\> and European Pharmacopoeia (EP)
2.2.46 definitions, plus Foley-Dorsey asymmetric plate counts, robust
MAD signal-to-noise ratio, and detector saturation checks.

## Usage

``` r
measure_peak_sst(
  location,
  value,
  peaks,
  properties = "sst",
  dead_time = NULL,
  noise_window = NULL,
  saturation_tolerance = 1e-06
)
```

## Arguments

- location:

  Numeric vector of elution axis coordinates (e.g., retention time in
  minutes or elution volume in mL).

- value:

  Numeric vector of detector signal values (same length as `location`).

- peaks:

  A `peaks_tbl` or data frame with required columns `location`,
  `left_base`, and `right_base` (and optional `height`, `fit_model`,
  `fit_params`).

- properties:

  Character vector of properties to compute. Use `"sst"` (default) to
  compute all supported system suitability descriptors, or select any
  subset of `"prominence"`, `"fwhm"`, `"width_05"`, `"width_10"`,
  `"width_base"`, `"tailing_factor"`, `"asymmetry"`, `"plates"`,
  `"plates_tangent"`, `"plates_foley_dorsey"`, `"resolution"`,
  `"peak_valley_ratio"`, `"retention_factor"`, `"selectivity"`, `"snr"`,
  `"snr_mad"`, and `"saturated"`.

- dead_time:

  Optional finite positive column dead time (\\t_0\\) in the same units
  as `location`. Required for non-`NA` `retention_factor` (\\k'\\) and
  `selectivity` (\\\alpha\\).

- noise_window:

  Optional length-2 numeric vector `c(min, max)` defining a peak-free
  baseline region used to measure peak-to-peak baseline noise \\h\\ for
  USP/EP `snr` (\\2H/h\\). When `NULL`, the quietest peak-free baseline
  span of at least \\5 \times W\_{0.5}\\ is used if available.

- saturation_tolerance:

  Non-negative relative tolerance used to detect clipped flat-top
  plateaus near the peak apex. Default is `1e-6`.

## Value

The input `peaks` table augmented with the requested property columns.

## Details

Formulas follow USP General Chapter \<621\> (Chromatography, harmonized
with EP 2.2.46 and JP 2.01):

- **Width at fraction \\\alpha\\** (`fwhm` at 0.50, `width_10` at 0.10,
  `width_05` at 0.05): Linear interpolation on the
  local-baseline-corrected peak (or exact root-finding on the fitted
  component when deconvolved).

- **USP Tailing / EP Symmetry Factor** (`tailing_factor`): \$\$T_f =
  \frac{W\_{0.05}}{2 f\_{0.05}}\$\$ where \\f\_{0.05}\\ is the leading
  half-width at 5% peak height.

- **Asymmetry Factor** (`asymmetry`): \$\$A_s =
  \frac{b\_{0.10}}{a\_{0.10}}\$\$ at 10% peak height, where
  \\a\_{0.10}\\ and \\b\_{0.10}\\ are the leading and tailing
  half-widths.

- **Theoretical Plates** (`plates`): \$\$N = 5.54
  \left(\frac{t_R}{W\_{0.5}}\right)^2\$\$ with baseline-tangent plates
  `plates_tangent` \\= 16(t_R/W_b)^2\\ and Foley-Dorsey asymmetric
  plates `plates_foley_dorsey` \$\$N\_{\mathrm{FD}} = \frac{41.7 (t_R /
  W\_{0.10})^2}{A_s + 1.25}\$\$

- **Resolution** (`resolution`): Harmonized half-height resolution
  relative to the immediately preceding peak (ordered by `location`),
  \$\$R_s = \frac{1.18 (t\_{R,i} - t\_{R,i-1})}{W\_{0.5,i} +
  W\_{0.5,i-1}}\$\$ (`NA` for the earliest peak).

- **Peak-to-Valley Ratio** (`peak_valley_ratio`): \\p/v = H_p / H_v\\
  between adjacent peaks, where \\H_p\\ is the baseline-corrected height
  of the smaller peak and \\H_v\\ is the baseline-corrected signal at
  the intervening valley minimum (`Inf` when the valley touches
  baseline).

- **Retention Factor & Selectivity**: \\k' = (t_R - t_0)/t_0\\ and
  \\\alpha = k'\_i / k'\_{i-1}\\.

- **Signal-to-Noise**: `snr` is the USP/EP peak-to-peak ratio \\2H/h\\;
  `snr_mad` is \\H / \hat{\sigma}\_{\mathrm{MAD}}\\ using the robust
  first-difference noise estimate \\\hat{\sigma}\_{\mathrm{MAD}} =
  \mathrm{MAD}(\Delta y) / (\sqrt{2}\cdot 0.67448975)\\.

- **Detector Saturation** (`saturated`): Flags peaks whose observed apex
  contains a flat-top plateau of at least 3 consecutive points within
  `saturation_tolerance * peak_height` of the apex maximum.

## References

USP General Chapter \<621\> Chromatography (harmonized with Ph. Eur.
2.2.46).

Foley, J. P., & Dorsey, J. G. (1983). Equations for calculation of
chromatographic figures of merit for ideal and skewed peaks. *Analytical
Chemistry*, 55(4), 730-737.

## See also

[`step_measure_peaks_properties()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_properties.md),
[`measure_system_suitability()`](https://jameshwade.github.io/measure/dev/reference/measure_system_suitability.md)

Other peak-operations:
[`step_measure_peaks_deconvolve()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_deconvolve.md),
[`step_measure_peaks_detect()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_detect.md),
[`step_measure_peaks_filter()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_filter.md),
[`step_measure_peaks_integrate()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_integrate.md),
[`step_measure_peaks_properties()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_properties.md),
[`step_measure_peaks_to_table()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_to_table.md),
[`step_measure_retention_index()`](https://jameshwade.github.io/measure/dev/reference/step_measure_retention_index.md)
