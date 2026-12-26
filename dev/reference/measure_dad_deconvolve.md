# 2D DAD/PDA Multi-Component Chromatographic Deconvolution

Resolves overlapping peaks in a 2D time \\\times\\ wavelength
diode-array detector (DAD/PDA) window into pure component elution
profiles and non-negative UV-Vis component spectra using either
MOCCA2-style variable- projection parametric deconvolution or
constrained MCR-ALS.

## Usage

``` r
measure_dad_deconvolve(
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
  n_components = "auto",
  max_components = 4L,
  method = c("parametric", "mcr_als"),
  shape = c("bemg", "emg", "fraser_suzuki", "bigaussian", "gaussian"),
  unimodality = TRUE,
  r2_threshold = 0.995,
  min_r2 = 0.9,
  max_spectral_cosine = 0.995,
  max_iter = 300L,
  tol = 1e-06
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

- n_components:

  Number of components to resolve: a positive integer or `"auto"`
  (default) to select automatically up to `max_components` using
  explained-variance, noise-floor, and spectral-identifiability
  criteria.

- max_components:

  Maximum number of components tested when `n_components = "auto"`.
  Default is `4L`.

- method:

  Deconvolution algorithm: `"parametric"` (default, MOCCA2 variable
  projection with parametric elution profiles and Lawson-Hanson NNLS
  component spectra) or `"mcr_als"` (SIMPLISMA-initialized Alternating
  Least Squares with non-negativity and optional unimodality).

- shape:

  Chromatographic peak shape model for `method = "parametric"`: `"bemg"`
  (default, Bi-Exponentially Modified Gaussian), `"emg"`,
  `"fraser_suzuki"`, `"bigaussian"`, or `"gaussian"`.

- unimodality:

  Logical. Apply exact PAVA unimodality constraint to elution profiles
  when `method = "mcr_als"`? Default is `TRUE`.

- r2_threshold:

  Target explained variance (\\R^2\\) stopping threshold for automatic
  component selection (default `0.995`).

- min_r2:

  Minimum \\R^2\\ required to classify a fit as resolved (default
  `0.90`).

- max_spectral_cosine:

  Maximum pairwise cosine similarity between resolved component UV
  spectra above which components are flagged as `"unresolved_collinear"`
  (default `0.995`).

- max_iter:

  Maximum optimizer / ALS iterations (default `300L`).

- tol:

  Convergence tolerance (default `1e-6`).

## Value

An object of class `measure_dad_deconvolution` containing:

- `status`: One of `"single_component"`, `"resolved"`,
  `"unresolved_collinear"`, or `"failed"`.

- `n_components`: Number of resolved components.

- `method`, `shape`: Algorithm and profile model used.

- `components`: Tibble with one row per component (`component_id`,
  `apex_time`, `total_area`, `relative_area`, `fwhm`, `max_wavelength`,
  `params`).

- `profiles`: Numeric matrix (`time x component`) of non-negative
  elution profiles scaled so `profiles %*% spectra` reconstructs the DAD
  matrix.

- `spectra`: Numeric matrix (`component x wavelength`) of unit-L2-norm
  non-negative pure component UV spectra.

- `wavelength_areas`: Numeric matrix (`component x wavelength`) of
  integrated component areas at each wavelength.

- `times`, `wavelengths`: Axis vectors.

- `reconstruction`, `residuals`: Reconstructed and residual DAD
  matrices.

- `r_squared`, `rmse`: Overall 2D fit diagnostics.

- `spectral_cosine`: Pairwise cosine similarity matrix of resolved
  spectra.

- `purity`: Embedded
  [`measure_dad_purity()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_purity.md)
  diagnostic summary.

- `warnings`, `caveat`: Explicit warnings and chemical-identifiability
  caveat.

## References

Haas, C. P., et al. (2024). MOCCA2: automated chromatogram analysis with
bi-exponentially modified Gaussian deconvolution. *Digital Discovery*,
3.

Jaumot, J., de Juan, A., & Tauler, R. (2015). MCR-ALS GUI 2.0: New
features and applications. *Chemometrics and Intelligent Laboratory
Systems*, 140, 1-12.

## See also

[`measure_dad_purity()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_purity.md),
[`bemg_peak_model()`](https://jameshwade.github.io/measure/dev/reference/bemg_peak_model.md)

Other dad-analysis:
[`measure_dad_purity()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_purity.md)
