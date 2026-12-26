# Annotate Detected Peaks with Retention Indices

`step_measure_retention_index()` creates a *specification* of a recipe
step that computes Kovats or Van den Dool-Kratz retention indices for
every peak in `.peaks` using a supplied standard ladder.

## Usage

``` r
step_measure_retention_index(
  recipe,
  standards,
  method = c("linear", "kovats"),
  dead_time = 0,
  extrapolate = c("none", "warn", "linear"),
  peaks_col = ".peaks",
  role = NA,
  trained = FALSE,
  skip = FALSE,
  id = recipes::rand_id("measure_retention_index")
)
```

## Arguments

- recipe:

  A recipe object.

- standards:

  A data frame of reference standards with required column `location`
  (strictly increasing finite retention times) and either `carbon`
  (carbon number \\n\\, converted to index \\100 n\\) or `index`
  (explicit retention index values, strictly increasing).

- method:

  Retention index law:

  - `"linear"` (default): Van den Dool-Kratz linear
    temperature-programmed retention index: \$\$I = I_n + (I_N - I_n)
    \frac{t_R - t\_{R,n}}{t\_{R,N} - t\_{R,n}}\$\$

  - `"kovats"`: Isothermal Kovats logarithmic retention index using
    adjusted retention times \\t'\_R = t_R - t_0\\: \$\$I = I_n + (I_N -
    I_n) \frac{\ln(t_R - t_0) - \ln(t\_{R,n} - t_0)}{\ln(t\_{R,N} -
    t_0) - \ln(t\_{R,n} - t_0)}\$\$

- dead_time:

  Non-negative column dead time (\\t_0\\) in the same units as
  `retention` and `standards$location`. Used when `method = "kovats"`
  (default `0`, assuming pre-adjusted retention times if not supplied).
  All standard and analyte retention times must exceed `dead_time` for
  Kovats indices.

- extrapolate:

  How to handle retention times outside the standard ladder:

  - `"none"` (default): return `NA_real_` outside the ladder range.

  - `"warn"`: extrapolate linearly from the nearest standard pair and
    warn.

  - `"linear"`: extrapolate silently from the nearest standard pair.

- peaks_col:

  Name of the peaks list column. Default is `".peaks"`.

- role:

  Not used.

- trained:

  Logical indicating if the step has been trained.

- skip:

  Logical. Should the step be skipped when baking?

- id:

  Unique step identifier.

## Value

An updated recipe with `retention_index` and `ri_bracketed` columns
added to each peak table in `peaks_col`.

## See also

[`measure_retention_index()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_index.md)

Other peak-operations:
[`measure_peak_sst()`](https://jameshwade.github.io/measure/dev/reference/measure_peak_sst.md),
[`step_measure_peaks_deconvolve()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_deconvolve.md),
[`step_measure_peaks_detect()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_detect.md),
[`step_measure_peaks_filter()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_filter.md),
[`step_measure_peaks_integrate()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_integrate.md),
[`step_measure_peaks_properties()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_properties.md),
[`step_measure_peaks_to_table()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_to_table.md)
