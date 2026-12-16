# Which peaks will be hardest to separate on a new LC gradient?

Predict the time and width of each peak, then calculate resolution for
each pair of neighbors in elution order. The lowest resolution
determines whether all the pairs meet your threshold.

## Usage

``` r
measure_predict_separation(
  fits,
  method,
  expected_analytes,
  min_resolution = 1.5
)
```

## Arguments

- fits:

  A list with one
  [`measure_retention_width_fit()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_width_fit.md)
  per target. Targets are matched by the analyte ID in the underlying
  retention fit. List names and order are ignored.

- method:

  One
  [`measure_retention_method()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_method.md)
  compatible with each fit.

- expected_analytes:

  A character vector of at least two distinct, nonempty analyte IDs.
  Supply the full set of targets to compare.

- min_resolution:

  Smallest acceptable resolution for a pair. Choose a positive finite
  value appropriate for your method.

## Value

A list containing the input `method` and three tables marked with
`evidence = "predicted"`.

- `summary` records method identifiers, expected and eluted counts,
  completeness and the number of eluted targets flagged by either model
  as extrapolated. `meets_threshold` is `TRUE` if the unrounded
  `critical_resolution` is at least `min_resolution`.

- `peaks` contains all width and retention predictions in the order
  supplied in `expected_analytes`.

- `pairs` contains adjacent targets in elution order, breaking ties by
  analyte ID.

## Details

[`measure_separation_objectives()`](https://jameshwade.github.io/measure/dev/reference/measure_separation_objectives.md)
converts predicted FWHM in minutes to Gaussian baseline width and
calculates resolution between adjacent targets. For Gaussian peaks, the
baseline width is \\2\\\mathrm{FWHM}/\sqrt{2\ln(2)}\\. Tied times give
zero resolution. An expected peak outside the acquisition window has an
unknown position. The result then has no pairs and both
`critical_resolution` and `meets_threshold` are `NA`.

Check `summary$complete` first. Even when every peak elutes, the
gradient may take you beyond the training data. Look in `peaks` for
`extrapolated` (retention) and `width_extrapolated` (nominal width). For
quadratic fits, also inspect `outside_hull` and `increasing_k`.

This comparison leaves out unmodeled peaks and peak asymmetry. The
standard errors in `peaks` describe individual time and width estimates
under the assumed models and timing. They don't tell you how uncertain
the resolution is. Check the prediction against measured peaks before
using it to accept a method.

## See also

[`vignette("lc-separation")`](https://jameshwade.github.io/measure/dev/articles/lc-separation.md)
shows how to check a prediction against measured peaks with
[`measure_separation_objectives()`](https://jameshwade.github.io/measure/dev/reference/measure_separation_objectives.md).

## Examples

``` r
example_method <- function(id, fraction, end = 15) {
  program <- measure_gradient_program(
    data.frame(time = c(0, end), A = 1 - fraction, B = fraction),
    flow_rate = 0.5, temperature = 30, detector_delay = 0.125,
    column_id = "C18", instrument_id = "LC-1", method_id = id
  )
  measure_retention_method(program, "B", "water-ACN", 0.5, 0.25)
}
example_fit <- function(analyte, ln_k0) {
  fractions <- c(0.2, 0.3, 0.4, 0.5)
  methods <- Map(
    example_method, LETTERS[seq_along(fractions)], fractions
  )
  adjusted <- 0.5 * exp(ln_k0 - 8 * fractions)
  observations <- data.frame(
    run_id = paste0(analyte, seq_along(fractions)),
    method_id = LETTERS[seq_along(fractions)], method_revision = "method-v1",
    analyte_id = analyte, source_id = "constructed",
    assignment_revision = "review-1", feature_id = paste0("p", seq_along(fractions)),
    status = "observed", location = 0.625 + adjusted, time_unit = "min",
    fwhm_min = sqrt(8 * log(2)) * (0.5 + adjusted) / 100
  )
  measure_retention_width_fit(measure_retention_fit(observations, methods))
}
fits <- list(example_fit("target", 4), example_fit("impurity", 4.2))
held_out <- example_method("held-out", 0.35)
measure_predict_separation(fits, held_out, c("target", "impurity"))$summary
#> # A tibble: 1 × 10
#>   method_id method_revision n_expected n_eluted complete critical_resolution
#>   <chr>     <chr>                <int>    <int> <lgl>                  <dbl>
#> 1 held-out  method-v1                2        2 TRUE                    3.92
#> # ℹ 4 more variables: min_resolution <dbl>, meets_threshold <lgl>,
#> #   n_extrapolated <int>, evidence <chr>
```
