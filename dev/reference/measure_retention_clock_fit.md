# Fit the LC clock along with retention

How long does the mobile phase take to pass through the column? How long
does a solvent change take to reach it? Estimate one or both times from
the scouting runs of every analyte on one LC system. All analytes share
the clock. Each keeps its own retention coefficients.

## Usage

``` r
measure_retention_clock_fit(
  observations,
  methods,
  estimate = "dwell_time",
  held_std_error = 0,
  model = c("lss", "quadratic"),
  slope_bounds = c(0, 100),
  fit_revision = "clock-v1"
)

# S3 method for class 'measure_retention_clock_fit'
print(x, ...)

# S3 method for class 'measure_retention_clock_fit'
summary(object, ...)

# S3 method for class 'measure_retention_clock_fit'
tidy(x, type = c("clock", "coefficients", "runs"), ...)
```

## Arguments

- observations:

  Training rows as for
  [`measure_retention_fit()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_fit.md).
  Stack the analytes. Supply at most one row per analyte and run, with
  the same method revision across analytes in a run.

- methods:

  One
  [`measure_retention_method()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_method.md)
  per method ID and revision in `observations`, all on one LC system.
  Their timing constants are the starting point for an estimated
  constant and the fixed value for a held one. The detector delay is
  always held.

- estimate:

  Constants to estimate: `"dwell_time"` (the default), `"hold_up_time"`
  or both.

- held_std_error:

  Standard error, in minutes, of the constant you hold. Use it when you
  measured that constant. It widens the uncertainty of the estimated
  constant and doesn't change the estimate. Leave it at zero when you
  estimate both.

- model, slope_bounds, fit_revision:

  Passed to
  [`measure_retention_fit()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_fit.md)
  for every analyte. The loss is always in minutes, because the clock is
  shared across analytes on that scale.

- x, object:

  A `measure_retention_clock_fit`.

- ...:

  Reserved for future use.

- type:

  Return the clock (`"clock"`), the retention coefficients of all
  analytes (`"coefficients"`) or the evidence per input run (`"runs"`).

## Value

A `measure_retention_clock_fit` containing

- `clock`: a tibble with one row per constant, its `estimate` and
  `std_error` in minutes and whether it was `estimated`

- `covariance`: the covariance of the two constants

- `methods`: the input methods with the fitted clock

- `fits`: one
  [`measure_retention_fit()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_fit.md)
  per analyte at the fitted clock, named by analyte. Their standard
  errors are conditional on the clock.

- `sensitivity`: per analyte, the change in each coefficient per minute
  of change in each constant.

Use the fitted times in
[`measure_retention_method()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_method.md)
when you describe a new program.
[`summary()`](https://rdrr.io/r/base/summary.html) reports the
correlation between the constants, the condition number of the clock's
Jacobian, the number of runs and the timing errors.

## Details

**Measure the hold-up time if you can.** An injection of an unretained
compound gives it directly. A retention law is an approximation, and a
free clock absorbs part of its error. The result then predicts well with
times that no column has. Fit both the linear and quadratic laws. If
their clocks differ by more than their standard errors, treat both as
effective values for prediction, not as properties of the instrument.
The [model
comparison](https://jameshwade.github.io/measure/articles/howto-lc-models.html)
shows this on measured data.

Detector delay and hold-up time both shift every peak. Only their
different effects on retention separate them, so declare the detector
delay and don't expect these data to check it. Isocratic runs carry no
information on dwell time. Neither do peaks that leave during the
initial hold.

The fit minimizes squared differences between measured and predicted
detector times over all analytes, with equal weight per peak. It starts
at the clock in `methods` and again at other clocks. It stops with an
error of class `measure_retention_calibration_error` if

- the programs carry no information on an estimated constant

- the best clock is on a limit. Dwell time cannot be negative. The
  hold-up time must leave every observed peak after column and detector
  transit.

- a different clock explains the data nearly as well.

Peaks from one program share its timing errors and its error in the
retention law. The clock's standard errors treat programs, not peaks, as
independent. They approximate the spread you would see by leaving out
one program at a time, and include the uncertainty in the retention
coefficients and `held_std_error`. With few programs a standard error is
itself uncertain and can be too small by chance. None of them covers an
error in the law that affects every program alike.

## See also

[`measure_retention_timing()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_timing.md)
compares clocks you choose on programs left out of the fit.

## Examples

``` r
scout <- function(id, start, end, dwell = 0.5) {
  b <- c(start, end)
  program <- measure_gradient_program(
    data.frame(time = c(0, 12), A = 1 - b, B = b),
    flow_rate = 0.5, temperature = 30,
    column_id = "C18", instrument_id = "LC", method_id = id
  )
  measure_retention_method(program, "B", "water-ACN", 0.5, dwell)
}
start <- c(0.05, 0.1, 0.2, 0.3, 0.1, 0.2)
end <- c(0.9, 0.7, 0.9, 0.6, 0.4, 0.5)
ids <- LETTERS[1:6]
truth <- Map(scout, ids, start, end, dwell = 0.8)
runs <- lapply(c(first = 3, second = 4), function(ln_k0) {
  data.frame(
    run_id = ids, method_id = ids, method_revision = "method-v1",
    source_id = "constructed", feature_id = "peak-1",
    assignment_revision = "v1", status = "observed", time_unit = "min",
    location = vapply(truth, function(x) {
      measure_retention_time(x, ln_k0, 9)$retention_time
    }, numeric(1))
  )
})
observations <- dplyr::bind_rows(runs, .id = "analyte_id")
# The methods assume 0.5 minutes of delay. The peaks were made with 0.8.
clock <- measure_retention_clock_fit(observations, Map(scout, ids, start, end))
tidy(clock)
#> # A tibble: 2 × 5
#>   term         estimate std_error estimated unit 
#>   <chr>           <dbl>     <dbl> <lgl>     <chr>
#> 1 hold_up_time    0.5    0        FALSE     min  
#> 2 dwell_time      0.800  1.72e-15 TRUE      min  
summary(clock)
#> # A tibble: 1 × 13
#>   hold_up_time hold_up_std_error dwell_time dwell_std_error correlation
#>          <dbl>             <dbl>      <dbl>           <dbl>       <dbl>
#> 1          0.5                 0      0.800        1.72e-15          NA
#> # ℹ 8 more variables: condition_number <dbl>, detector_delay <dbl>,
#> #   model <chr>, analytes <int>, runs <int>, observed <int>, mae <dbl>,
#> #   rmse <dbl>
```
