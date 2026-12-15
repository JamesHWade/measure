# Compare LC timing assumptions across scouting programs

How sensitive are peak predictions to the delay before a gradient
reaches the column? Compare combinations of column hold-up and inlet
delay in minutes. Each combination applies to every analyte. Refit a
separate retention model per analyte with one group of programs left out
at a time.

## Usage

``` r
measure_retention_timing(
  observations,
  methods,
  candidates,
  model = c("lss", "quadratic"),
  loss = c("log", "minutes")
)

# S3 method for class 'measure_retention_timing'
print(x, ...)

# S3 method for class 'measure_retention_timing'
summary(object, ...)

# S3 method for class 'measure_retention_timing'
tidy(x, type = c("scores", "predictions"), ...)
```

## Arguments

- observations:

  Training rows as for
  [`measure_retention_fit()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_fit.md),
  with a nonempty character `fold_id` for each run. You can stack
  multiple analytes. Supply at most one row per analyte and run, with
  the same method revision and fold across analytes in a run. Reserve
  independent test runs outside this table.

- methods:

  One
  [`measure_retention_method()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_method.md)
  per method ID and revision represented in the training data. Use a
  single LC system. Each candidate replaces the common `hold_up_time`
  and `dwell_time` for this comparison only. The programs and detector
  delay stay fixed.

- candidates:

  Data frame with unique, nonempty character `candidate_id` and distinct
  pairs of positive `hold_up_time` and nonnegative `dwell_time` in
  minutes.

- model, loss:

  Retention law and fitting loss passed to
  [`measure_retention_fit()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_fit.md).
  Use the same choices for every fold and candidate. The comparison
  score is always in minutes.

- x, object:

  A `measure_retention_timing` result.

- ...:

  Reserved for future use.

- type:

  Return one row per candidate (`"scores"`) or all out-of-fold
  predictions in candidate order, then input row order
  (`"predictions"`).

## Value

A `measure_retention_timing` object containing the original
`observations` and `methods`, `scores` and `predictions`.
[`summary()`](https://rdrr.io/r/base/summary.html) and
[`tidy()`](https://generics.r-lib.org/reference/tidy.html) report the
number of observed and compared peaks and the `complete` or `incomplete`
score status. `tidy(x, "predictions")` retains the observed status,
estimated time, residual (observed minus predicted) and
`prediction_status` (`eluted`, `not_eluted`, `fit_failed` or
`numerical_error`). A failed fit or numerical error withholds that
analyte's predictions for the fold. Check `problem` for the reason.

## Details

Choose at least two folds before comparing errors. Keep replicates and
related runs together. Identical time and strong solvent fraction
vectors must share a fold, even across different method IDs. Group
equivalent programs with different knot representations yourself. Every
prediction uses only the other folds to estimate the coefficients, with
the default slope bounds of
[`measure_retention_fit()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_fit.md).

The score is mean absolute error (`mae`) in minutes, pooled over
observed peaks. Analytes with more observations have more weight. A
candidate receives no score if a fit fails or an observed peak lacks a
prediction. Missing, unresolved, failed and censored observations stay
in the output and contribute no error. Inspect all scores, including
ties. To evaluate a chosen scenario, construct methods with those
timings and refit on all training runs before predicting new programs.

This profiles predictive sensitivity. Several timings can explain the
same data. For instance, keeping the sum of column and detector transit
fixed lets a change in column hold-up be absorbed by the fitted
intercept. Isocratic runs alone give no information on gradient delay.
Use independent measurements to establish instrument constants.

## Examples

``` r
scout <- function(id, start) {
  b <- c(start, 0.9)
  program <- measure_gradient_program(
    data.frame(time = c(0, 12), A = 1 - b, B = b),
    flow_rate = 0.5, temperature = 30,
    column_id = "C18", instrument_id = "LC", method_id = id
  )
  measure_retention_method(program, "B", "water-ACN", 0.5, 0.25)
}
methods <- Map(scout, LETTERS[1:6], seq(0.05, 0.3, by = 0.05))
times <- vapply(methods, function(x) {
  measure_retention_time(x, 4, 8)$retention_time
}, numeric(1))
runs <- data.frame(
  run_id = paste0("r", 1:6), method_id = LETTERS[1:6],
  method_revision = "method-v1", source_id = "constructed",
  analyte_id = "target", feature_id = "peak-1", assignment_revision = "v1",
  status = "observed", location = times, time_unit = "min",
  fold_id = rep(c("early", "late"), each = 3)
)
scenarios <- data.frame(
  candidate_id = c("immediate", "delayed"),
  hold_up_time = 0.5, dwell_time = c(0, 0.25)
)
timing <- measure_retention_timing(runs, methods, scenarios)
summary(timing)
#> # A tibble: 2 × 10
#>   candidate_id hold_up_time dwell_time model loss  detector_delay observed
#>   <chr>               <dbl>      <dbl> <chr> <chr>          <dbl>    <int>
#> 1 immediate             0.5       0    lss/1 log                0        6
#> 2 delayed               0.5       0.25 lss/1 log                0        6
#> # ℹ 3 more variables: compared <int>, mae <dbl>, status <chr>
tidy(timing, "predictions")
#> # A tibble: 12 × 18
#>    run_id analyte_id method_id method_revision source_id   assignment_revision
#>    <chr>  <chr>      <chr>     <chr>           <chr>       <chr>              
#>  1 r1     target     A         method-v1       constructed v1                 
#>  2 r2     target     B         method-v1       constructed v1                 
#>  3 r3     target     C         method-v1       constructed v1                 
#>  4 r4     target     D         method-v1       constructed v1                 
#>  5 r5     target     E         method-v1       constructed v1                 
#>  6 r6     target     F         method-v1       constructed v1                 
#>  7 r1     target     A         method-v1       constructed v1                 
#>  8 r2     target     B         method-v1       constructed v1                 
#>  9 r3     target     C         method-v1       constructed v1                 
#> 10 r4     target     D         method-v1       constructed v1                 
#> 11 r5     target     E         method-v1       constructed v1                 
#> 12 r6     target     F         method-v1       constructed v1                 
#> # ℹ 12 more variables: feature_id <chr>, fold_id <chr>, status <chr>,
#> #   time_unit <chr>, location <dbl>, candidate_id <chr>, model <chr>,
#> #   loss <chr>, predicted <dbl>, prediction_status <chr>, problem <chr>,
#> #   residual <dbl>
```
