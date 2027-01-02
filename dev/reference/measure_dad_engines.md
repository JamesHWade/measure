# Compare the engines that can decompose a DAD run

Lists what each engine supports.
[`measure_dad_deconvolve()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_deconvolve.md)
rejects any combination that is not listed here.

## Usage

``` r
measure_dad_engines(check = FALSE)
```

## Arguments

- check:

  Look for MOCCA2 in the active Python environment? This can start
  Python. With `FALSE`, `available` is `NA` for MOCCA2.

## Value

A tibble with one row per engine, method and peak shape: `engine`,
`method`, `shape`, `profile_refinement` (a list of the allowed values),
`max_components`, `time_grid`, `stopping`, `version` and `available`.

## Details

MOCCA2 is an open-source Python package (MIT license) from Oboril and
co-workers. To install the version that was checked:

    reticulate::py_require("mocca2==0.1.18", python_version = ">=3.10")

measure works without Python. Another MOCCA2 version runs, but every
result from it carries the condition `"engine_version_not_checked"`.

MOCCA2 stops when the mean squared residual changes by less than 1e-10
in the units of the signal. To make the fit independent of those units,
measure scales each window to a maximum of 1000 for MOCCA2 and scales
the result back. `engine$data_scaled_to` in a result records this.

Both engines keep spectra non-negative. They differ in what the elution
profiles may do:

- `"none"` keeps the fitted peak shape.

- `"nonnegative"` drops the shape after the fit. It solves for
  non-negative profiles with the spectra fixed, then for the spectra.
  MOCCA2 calls this `relaxe_concs`. It always does both parts together,
  so an unconstrained shape with signed profiles is not available.

## See also

Other dad-analysis:
[`autoplot.measure_dad_deconvolution()`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_dad_deconvolution.md),
[`autoplot.measure_dad_peaks()`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_dad_peaks.md),
[`autoplot.measure_dad_run()`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_dad_run.md),
[`autoplot.measure_dad_signal()`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_dad_signal.md),
[`measure_dad_candidate()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_candidate.md),
[`measure_dad_deconvolve()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_deconvolve.md),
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
measure_dad_engines(check = FALSE)
#> # A tibble: 11 × 9
#>    engine method     shape  profile_refinement max_components time_grid stopping
#>    <chr>  <chr>      <chr>  <list>             <chr>          <chr>     <chr>   
#>  1 native parametric bemg   <chr [2]>          scans - 1, an… any incr… L-BFGS-…
#>  2 native parametric emg    <chr [2]>          scans - 1, an… any incr… L-BFGS-…
#>  3 native parametric frase… <chr [2]>          scans - 1, an… any incr… L-BFGS-…
#>  4 native parametric ghvl   <chr [2]>          scans - 1, an… any incr… L-BFGS-…
#>  5 native parametric bigau… <chr [2]>          scans - 1, an… any incr… L-BFGS-…
#>  6 native parametric gauss… <chr [2]>          scans - 1, an… any incr… L-BFGS-…
#>  7 native mcr_als    NA     <chr [1]>          scans - 1, an… any incr… relativ…
#>  8 mocca2 parametric bemg   <chr [2]>          scans - 1, an… even ste… L-BFGS-…
#>  9 mocca2 parametric frase… <chr [2]>          scans - 1, an… even ste… L-BFGS-…
#> 10 mocca2 parametric bigau… <chr [2]>          scans - 1, an… even ste… L-BFGS-…
#> 11 mocca2 parametric bigau… <chr [2]>          scans - 1, an… even ste… L-BFGS-…
#> # ℹ 2 more variables: version <chr>, available <lgl>
```
