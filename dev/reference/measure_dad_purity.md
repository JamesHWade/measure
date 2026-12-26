# Assess DAD/PDA Chromatographic Spectral Purity and Local Rank (EFA)

Evaluates spectral homogeneity across a 2D time \\\times\\ wavelength
diode-array detector (DAD/PDA) peak window using noise-calibrated
spectral angle vs. purity threshold curves, SVD rank estimation, and
Fixed-Size Moving Window Evolving Factor Analysis (FSMW-EFA).

## Usage

``` r
measure_dad_purity(
  data,
  times = NULL,
  wavelengths = NULL,
  array_id = NULL,
  time_axis = 1L,
  time_range = NULL,
  wavelength_range = NULL,
  blank = NULL,
  baseline = c("none", "linear", "arpls", "als"),
  baseline_lambda = 1e+05,
  noise_time_range = NULL,
  noise_multiplier = 3,
  angle_floor = 0.2,
  min_signal_frac = 0.1,
  efa_window = 5L
)
```

## Arguments

- data:

  A numeric time \\\times\\ wavelength absorbance matrix (rows = time,
  columns = wavelength), or a
  [`measure_acquisition()`](https://jameshwade.github.io/measure/dev/reference/measure_acquisition.md)
  containing a 2D DAD array.

- times:

  Numeric vector of retention times (rows of `data`). Inferred from
  `rownames(data)` or row indices if omitted for a matrix.

- wavelengths:

  Numeric vector of wavelengths in nm (columns of `data`). Inferred from
  `colnames(data)` or column indices if omitted for a matrix.

- array_id:

  Optional array ID when `data` is a `measure_acquisition`.

- time_axis:

  Axis index (`1` or `2`) representing retention time in a
  `measure_acquisition` array. Default is `1L`.

- time_range:

  Optional length-2 numeric vector `c(min, max)` cropping retention
  time.

- wavelength_range:

  Optional length-2 numeric vector `c(min, max)` cropping wavelength.

- blank:

  Optional numeric blank matrix of identical dimensions to `data` for
  explicit blank subtraction prior to cropping.

- baseline:

  Per-wavelength baseline correction applied after cropping: `"none"`
  (default), `"linear"`, `"arpls"`, or `"als"`.

- baseline_lambda:

  Smoothness penalty for `"arpls"` or `"als"` baseline.

- noise_time_range:

  Optional length-2 numeric vector defining a quiet baseline stretch
  used to measure per-wavelength noise. When `NULL`, robust
  first-difference MAD noise is estimated per wavelength.

- noise_multiplier:

  Multiplier \\z\\ applied to baseline noise when computing the purity
  angle threshold (default `3.0`).

- angle_floor:

  Minimum optical-drift floor in degrees added in quadrature to the
  noise threshold (default `0.2`).

- min_signal_frac:

  Fraction of peak maximum norm above which scans are evaluated for the
  summary purity decision (default `0.1`).

- efa_window:

  Integer window size (number of consecutive scans) for Fixed-Size
  Moving Window EFA (default `5L`).

## Value

An object of class `measure_dad_purity` containing:

- `is_spectrally_homogeneous`: Logical (`TRUE` when
  `max_purity_ratio <= 1` and `estimated_rank <= 1`). Never proves
  chemical purity on its own.

- `purity_angle`: Maximum spectral angle (degrees) within the core peak
  region (`norm >= min_signal_frac * max_norm`).

- `purity_threshold`: Noise-calibrated threshold (degrees) at the scan
  with the worst purity ratio.

- `max_purity_ratio`: Maximum `spectral_angle / purity_threshold` within
  the core peak region (`> 1` indicates detectable spectral
  heterogeneity).

- `estimated_rank`: Estimated number of spectrally distinct components
  from singular values exceeding the Marchenko-Pastur noise edge.

- `singular_values`: Leading singular values of the peak matrix.

- `variance_explained_1`: Fraction of variance explained by rank 1.

- `reference_spectrum`: Unit-norm apex reference spectrum.

- `profile`: Tibble per scan with `time`, `total_absorbance`,
  `spectral_norm`, `spectral_angle`, `purity_threshold`, `purity_ratio`,
  `in_core`, and `efa_sv1`, `efa_sv2`, `efa_sv3`.

- `noise_sd`: Per-wavelength noise standard deviations.

- `saturated_scans`: Integer count of scans with flagged saturation.

- `caveat`: Explicit limitation statement (spectral homogeneity does not
  establish chemical purity).

## References

Keller, H. R., & Massart, D. L. (1991). Peak purity control in liquid
chromatography with photodiode-array detection by a fixed size moving
window evolving factor analysis. *Analytica Chimica Acta*, 246(2),
379-390.

Haas, C. P., et al. (2024). MOCCA2: automated chromatogram analysis with
bi-exponentially modified Gaussian deconvolution. *Digital Discovery*,
3.

## See also

[`measure_dad_deconvolve()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_deconvolve.md)

Other dad-analysis:
[`measure_dad_deconvolve()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_deconvolve.md)
