# How likely is a gradient to separate every peak?

A single predicted resolution hides how uncertain it is. Draw plausible
retention coefficients, peak widths and run errors from your fits.
Predict every gradient under every draw, and count how often all
neighboring peaks meet your threshold.

## Usage

``` r
measure_separation_probability(
  fits,
  methods,
  expected_analytes,
  seed,
  min_resolution = 1.5,
  draws = 500,
  clock = NULL,
  include_residual = TRUE
)
```

## Arguments

- fits, expected_analytes, min_resolution:

  As for
  [`measure_predict_separation()`](https://jameshwade.github.io/measure/dev/reference/measure_predict_separation.md).

- methods:

  One
  [`measure_retention_method()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_method.md)
  or a list of them, each compatible with every fit.

- seed:

  Whole number that sets the random draws. The global random number
  stream is left as it was.

- draws:

  Number of draws, at least 100. Every gradient uses the same draws, so
  a difference between two gradients is less noisy than either
  probability.

- clock:

  Optional
  [`measure_retention_clock_fit()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_clock_fit.md)
  whose `fits` you used to make `fits`. Its uncertainty, including
  `held_std_error`, is then drawn too. Without it, the hold-up and dwell
  times are treated as exact.

- include_residual:

  Add each fit's residual scatter to the time and width of every peak,
  independently per peak. This stands in for run-to-run error and for
  error in the retention law on a new gradient. With `FALSE`, the draws
  cover the fitted parameters only.

## Value

A list of tables marked with `evidence = "predicted"`, and the
`settings` used.

- `summary` has one row per gradient. `probability` is the share of
  draws that `passed`. `not_eluted` and `failed` count the draws that
  lost a peak or left the numerical range. `nominal_resolution` is the
  critical resolution from
  [`measure_predict_separation()`](https://jameshwade.github.io/measure/dev/reference/measure_predict_separation.md).
  The 5%, 50% and 95% quantiles of critical resolution are missing where
  they fall on a draw without one. `n_extrapolated` counts the peaks
  flagged at the fitted values, and `extrapolated_share` is the share of
  draws with any such peak.

- `pairs` gives how often each pair of neighbors has the lowest
  resolution.

- `peaks` gives the fitted time and width of each peak, the 5% and 95%
  quantiles of its time, and the share of draws in which it leaves the
  calibrated range.

- `draws` has the critical resolution of every gradient and draw, so you
  can try other thresholds.

## Details

For each draw, retention coefficients come from their fitted covariance.
The plate count is calibrated again on the training runs with those
coefficients, then varied by its own standard error. If you supply
`clock`, both timing constants are drawn as well, and the coefficients
move with them as a refit would, to first order. That needs a well-known
hold-up time. The function stops if its standard error is more than a
fifth of its value.

A draw passes if every expected peak leaves inside the acquisition
window and every neighboring pair reaches `min_resolution`. A draw that
loses a peak, or leaves the numerical range, counts as a failure to
separate. Both are counted in the summary.

**Extrapolation is reported and never changes the probability.** A peak
outside its calibrated range can still separate, and the draws can't
tell you whether the retention law holds there. Read
`extrapolated_share` and `increasing_k_share` next to `probability`.
Decide for yourself whether to run that gradient or add scouting runs
first.

**A high probability is a prediction, not a measurement.** It describes
the fitted models on the system you calibrated. An unexpected compound,
an asymmetric peak or an error shared by all your scouting runs is not
in it. Neither is a change after scouting. `clock` covers not knowing
the hold-up and dwell times, which the coefficients largely make up for.
It does not cover a hold-up time that has drifted since, which they
can't.

`mc_std_error` covers only the finite number of draws. If all `n` draws
pass, the failure rate could still be as high as about `3 / n`.

## See also

[`measure_predict_separation()`](https://jameshwade.github.io/measure/dev/reference/measure_predict_separation.md)
explains the resolution calculation.

## Examples

``` r
example_method <- function(id, fraction, end = 15) {
  program <- measure_gradient_program(
    data.frame(time = c(0, end), A = 1 - fraction, B = fraction),
    flow_rate = 0.5, temperature = 30,
    column_id = "C18", instrument_id = "LC-1", method_id = id
  )
  measure_retention_method(program, "B", "water-ACN", 0.5, 0.25)
}
fractions <- c(A = 0.2, B = 0.25, C = 0.3, D = 0.35, E = 0.4)
scouting <- Map(example_method, names(fractions), fractions)
example_fit <- function(analyte, ln_k0, error) {
  adjusted <- 0.5 * exp(ln_k0 - 8 * fractions)
  observations <- data.frame(
    run_id = paste0(analyte, names(fractions)), method_id = names(fractions),
    method_revision = "method-v1", analyte_id = analyte,
    source_id = "constructed", assignment_revision = "review-1",
    feature_id = "peak", status = "observed", time_unit = "min",
    location = 0.5 + adjusted + error,
    fwhm_min = sqrt(8 * log(2)) * (0.5 + adjusted) / 80 * (1 + error)
  )
  measure_retention_width_fit(
    measure_retention_fit(observations, scouting, loss = "minutes")
  )
}
fits <- list(
  example_fit("target", 4, c(0.02, -0.02, 0.01, -0.01, 0.01)),
  example_fit("impurity", 4.13, c(-0.01, 0.02, -0.02, 0.01, 0.01))
)
candidates <- list(example_method("weak", 0.24), example_method("strong", 0.38))
result <- measure_separation_probability(
  fits, candidates, c("target", "impurity"), seed = 1
)
result$summary[c("method_id", "nominal_resolution", "probability")]
#> # A tibble: 2 × 3
#>   method_id nominal_resolution probability
#>   <chr>                  <dbl>       <dbl>
#> 1 weak                    2.31       1    
#> 2 strong                  2.00       0.952
```
