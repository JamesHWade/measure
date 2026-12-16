# Fit an LC retention model to scouting runs

Estimate one analyte's retention from isocratic or gradient runs on one
LC system. Keep the measured times, method revisions and all
unsuccessful runs for review. Supply only training runs. Use
[`predict()`](https://rdrr.io/r/stats/predict.html) with a separate
[`measure_retention_method()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_method.md)
to evaluate a held-out program.

## Usage

``` r
measure_retention_fit(
  observations,
  methods,
  slope_bounds = c(0, 100),
  fit_revision = "fit-v1",
  model = c("lss", "quadratic"),
  loss = c("log", "minutes")
)

# S3 method for class 'measure_retention_fit'
predict(object, newdata, ...)

# S3 method for class 'measure_retention_fit'
print(x, ...)

# S3 method for class 'measure_retention_fit'
summary(object, ...)

# S3 method for class 'measure_retention_fit'
tidy(x, type = c("coefficients", "runs"), ...)
```

## Arguments

- observations:

  A data frame with one row per run for one analyte. Supply these
  columns:

  - `run_id` (unique), `analyte_id`, `source_id`, `assignment_revision`,
    `method_id` and `method_revision` are nonempty character
    identifiers. The assignment revision identifies the evidence for
    linking a peak to the analyte. Preserve the original peak's
    `feature_id`.

  - `status` is `"observed"`, `"missing"`, `"unresolved"`, `"failed"` or
    `"censored"` (known only to be beyond the acquisition window).

  - `location` is the measured detector time, with `time_unit = "min"`.
    For every unobserved time set `location` and `feature_id` to typed
    missing values (`NA_real_` and `NA_character_`).

- methods:

  List of
  [`measure_retention_method()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_method.md)
  objects, one per distinct method ID and revision in `observations`.
  Order is immaterial. All must share the same column, instrument,
  detector, temperature, phases, flow and timing constants.

- slope_bounds:

  Increasing pair within `[0, 100]` for the solvent strength
  coefficient. A solution on a bound is rejected.

- fit_revision:

  Identifier for this fit. Change it when refitting after a correction
  or a new set of runs.

- model:

  Retention law. Use `"lss"` for linear solvent strength or
  `"quadratic"` to also estimate curvature. See
  [`measure_retention_time()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_method.md)
  for the equations and coefficient conventions.

- loss:

  Fit squared log transport residuals (`"log"`, the default) or squared
  differences between measured and predicted detector times
  (`"minutes"`).

- object, x:

  A `measure_retention_fit`.

- newdata:

  A
  [`measure_retention_method()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_method.md)
  or list of such methods. Give a changed program a new ID or revision.

- ...:

  Reserved for future use.

- type:

  Return estimates with standard errors (`"coefficients"`) or one row of
  evidence per input run (`"runs"`).

## Value

`measure_retention_fit()` returns a `measure_retention_fit` with
coefficients, covariance, methods, run diagnostics and fit settings.
`tidy(fit, "runs")` retains the signed log residual and the measured
minus predicted time in minutes where both are available.
[`summary()`](https://rdrr.io/r/base/summary.html) reports fit
diagnostics. [`predict()`](https://rdrr.io/r/stats/predict.html) returns
a tibble with one row per requested method in input order, including the
acquisition limit, model status, time and standard error in minutes.

## Details

LSS requires at least three observed times. A quadratic fit needs at
least four. The fit checks sensitivity to the coefficients at observed
and predicted training peaks. Only observed times contribute to
estimation. Censored runs supply no exact time and are excluded, so
substantial censoring can bias the estimate. No run is silently replaced
by its window endpoint or by zero.

With `loss = "log"`, subtract the column and detector transit times from
each observed time to obtain \\z_i\\. For LSS, minimize the sum of
squared residuals \$\$r_i = \ln(\int_0^{z_i}\exp(S \phi_i(u))\\du /
t_0) - \ln k_0.\$\$ See
[`measure_retention_time()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_method.md)
for the gradient clock and model. This gives equal weight to log
transport residuals, not to errors in minutes. For isocratic runs this
reduces to linear regression of log retention factor on strong solvent
fraction. The intercept is profiled out at each slope. A grid of 1,001
slopes brackets local minima for refinement. This finite search can miss
a narrow minimum. Competing minima within `1e-6 * max(1, loss)` and
optima within `max(1e-6, 1e-4 * span)` of a slope bound are rejected.
Both the observed and fitted effective fractions must span at least
0.00001. These are numerical safeguards. Inspect the reported condition
number and uncertainty before using the result.

For a quadratic fit replace \\S \phi\\ inside the exponential by \\S
\phi - C \phi^2\\. Profile out the intercept and optimize slope and
curvature jointly from a three-by-three grid of starting points. A
curvature within 0.01 of either limit in `[-50, 50]` is rejected. A fit
can fail if the best solution is on a bound, competing solutions give
similar errors or the residual Jacobian has condition number above
`1e8`. Two programs alone cannot identify three coefficients. Even a
successful local search can miss a better solution. Check coefficient
uncertainty and predictions on new programs.

With `loss = "minutes"`, start at the corresponding log fit. Take
Gauss-Newton steps with a line search, solving for detector time on
every observed training program. This is a local fit. It requires a
successful log fit with every observed peak predicted inside its window.
A trial that loses a crossing is rejected. A censored prediction on a
new method is still returned as `not_eluted`.

`sigma` is the residual standard deviation on the chosen loss scale.
Standard errors assume independent residuals of common variance on that
scale. The local covariance uses the residual Jacobian with `n - p`
degrees of freedom for `p` fitted coefficients. Prediction `std_error`
propagates coefficient uncertainty to the mean time via the delta
method. It excludes variation in a new run, model error and uncertainty
in the timing constants.

`effective_fraction` averages the inlet fraction up to the adjusted
time, weighting by the reciprocal retention factor. `extrapolated` flags
a predicted average beyond the range at the observed training peaks.
This check cannot establish applicability to a new gradient shape.
Censored predictions have neither an estimated peak time nor a support
flag.

For quadratic fits, `effective_square` is the weighted mean of
\\\phi^2\\. The two moments determine the local sensitivity to slope and
curvature. `outside_hull` flags a combination outside the convex hull of
the observed training moments. Even an intermediate isocratic fraction
can have this flag, since a point on a parabola lies outside the chord
between neighboring points. Inspect it alongside `extrapolated` and
`increasing_k` when assessing a new gradient.

## See also

Use
[`measure_retention_width_fit()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_width_fit.md)
to add peak widths to a retention fit. For an example that follows seven
compounds from scouting runs to a new gradient, see
[`vignette("lc-separation")`](https://jameshwade.github.io/measure/dev/articles/lc-separation.md).

## Examples

``` r
scout <- function(id, b) {
  program <- measure_gradient_program(
    data.frame(time = c(0, 15), A = 1 - b, B = b),
    flow_rate = 0.5, temperature = 30,
    column_id = "C18-1", instrument_id = "LC-1", method_id = id
  )
  measure_retention_method(program, "B", "water-ACN", 0.5, 0.2)
}
runs <- data.frame(
  run_id = paste0("r", 1:4), method_id = LETTERS[1:4],
  method_revision = "method-v1", source_id = "constructed",
  analyte_id = "target", feature_id = "peak-1", assignment_revision = "v1",
  status = "observed", location = c(6.02, 2.95, 1.63, 0.99), time_unit = "min"
)
methods <- Map(scout, runs$method_id, c(0.2, 0.3, 0.4, 0.5))
fit <- measure_retention_fit(runs, methods)
tidy(fit)
#> # A tibble: 2 × 3
#>   term  estimate std.error
#>   <chr>    <dbl>     <dbl>
#> 1 ln_k0     4.01    0.0293
#> 2 slope     8.04    0.0798
tidy(fit, "runs")
#> # A tibble: 4 × 17
#>   run_id method_id method_revision source_id   analyte_id feature_id
#>   <chr>  <chr>     <chr>           <chr>       <chr>      <chr>     
#> 1 r1     A         method-v1       constructed target     peak-1    
#> 2 r2     B         method-v1       constructed target     peak-1    
#> 3 r3     C         method-v1       constructed target     peak-1    
#> 4 r4     D         method-v1       constructed target     peak-1    
#> # ℹ 11 more variables: assignment_revision <chr>, status <chr>, location <dbl>,
#> #   time_unit <chr>, used <lgl>, log_residual <dbl>, effective_fraction <dbl>,
#> #   prediction_status <chr>, window_end <dbl>, predicted <dbl>, residual <dbl>
predict(fit, scout("gradient", c(0.1, 0.8)))
#> # A tibble: 1 × 16
#>   method_id method_revision model ln_k0 slope status retention_time window_end
#>   <chr>     <chr>           <chr> <dbl> <dbl> <chr>           <dbl>      <dbl>
#> 1 gradient  method-v1       lss/1  4.01  8.04 eluted           5.27         15
#> # ℹ 8 more variables: time_unit <chr>, temperature_assumed <lgl>,
#> #   analyte_id <chr>, fit_revision <chr>, loss <chr>, effective_fraction <dbl>,
#> #   extrapolated <lgl>, std_error <dbl>
curved <- measure_retention_fit(runs, methods, model = "quadratic")
tidy(curved)
#> # A tibble: 3 × 3
#>   term      estimate std.error
#>   <chr>        <dbl>     <dbl>
#> 1 ln_k0        3.95      0.129
#> 2 slope        7.63      0.790
#> 3 curvature   -0.582     1.12 
direct <- measure_retention_fit(runs, methods, loss = "minutes")
summary(direct)
#> # A tibble: 1 × 11
#>   analyte_id fit_revision observed excluded model loss       df  sigma
#>   <chr>      <chr>           <int>    <int> <chr> <chr>   <int>  <dbl>
#> 1 target     fit-v1              4        0 lss/1 minutes     2 0.0225
#> # ℹ 3 more variables: condition_number <dbl>, min_fraction <dbl>,
#> #   max_fraction <dbl>
```
