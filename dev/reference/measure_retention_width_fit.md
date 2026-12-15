# Fit peak widths to an LC scouting series

Calibrate one effective plate count for an analyte on a fixed LC system.
The
[`measure_retention_fit()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_fit.md)
supplies the gradient, clock, assignment history and predicted elution
time for each run. The width fit leaves the retention coefficients
unchanged.

## Usage

``` r
measure_retention_width_fit(fit, width_revision = "width-v1")

# S3 method for class 'measure_retention_width_fit'
predict(object, newdata, ...)

# S3 method for class 'measure_retention_width_fit'
tidy(x, type = c("coefficients", "runs"), ...)

# S3 method for class 'measure_retention_width_fit'
summary(object, ...)

# S3 method for class 'measure_retention_width_fit'
print(x, ...)
```

## Arguments

- fit:

  A
  [`measure_retention_fit()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_fit.md).
  Include a numeric `fwhm_min` column in its original observations,
  giving full width at half maximum in minutes. Supply positive widths
  from one measurement convention, or `NA_real_` when unavailable. Only
  observed peaks may have a width. Preserve other source values in
  separate columns.

- width_revision:

  Nonempty identifier for this width calibration. Change it when the
  measurements or their interpretation change.

- object, x:

  A fitted `measure_retention_width_fit`.

- newdata:

  One
  [`measure_retention_method()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_method.md)
  or a list of such methods. The same compatibility checks apply as for
  retention prediction.

- ...:

  Reserved for future use.

- type:

  Return the effective plate count and its conditional standard error
  (`"coefficients"`) or the observations with diagnostics (`"runs"`).

## Value

`measure_retention_width_fit()` returns a width fit containing the
original retention fit, width parameters, support and diagnostics.
[`predict()`](https://rdrr.io/r/stats/predict.html) adds `fwhm_min`,
`fwhm_std_error` (minutes), width support, effective plate count and
model identifiers to retention predictions. Censored peaks have no width
estimate or width support flag.

## Details

Let \\k(s)\\ be the fitted LSS or quadratic retention factor along the
delayed inlet program and \\z\\ the predicted adjusted crossing from
[`measure_retention_time()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_method.md).
For Gaussian peaks and constant plate height the nominal width in
minutes at unit plate count is \$\$a = \sqrt{8\ln 2}\\ k(z) \sqrt{t_0
\int_0^z (1 + k(s))^2/k(s)^3\\ds}.\$\$ The predicted FWHM is
\\a/\sqrt{N}\\. This uses \\H/u = t_0/N\\ with linear velocity \\u\\,
column length \\L\\, and \\N=L/H\\. In the isocratic limit the predicted
standard deviation is the column retention time divided by \\\sqrt{N}\\.
Post-column transit shifts the clock without adding dispersion.

Estimate \\-\ln(N)/2\\ as the mean of \\\ln(\mathrm{FWHM})-\ln(a)\\ over
at least three observed widths with predicted in-window peaks. This
gives a conditional median under normal log errors. Excluded runs stay
in the audit table. The fitted count absorbs model error, detector
broadening and other unmodeled effects. Do not use it to infer a
physical plate height or transfer it to another system.

Standard errors use independent log-width residuals of common variance
and first-order propagation of the fitted log multiplier. They condition
on the retention model and clock, and exclude uncertainty in those
inputs and variation in a new injection. `width_extrapolated` flags a
nominal width outside the range used for calibration. Check
`extrapolated` for retention support separately. Neither flag tests a
new gradient shape.

## References

[Theory of separation performance and peak width in gradient elution
liquid chromatography](https://pubmed.ncbi.nlm.nih.gov/35701036/).

## Examples

``` r
b <- c(0.2, 0.3, 0.4, 0.5)
methods <- Map(function(id, fraction) {
  program <- measure_gradient_program(
    data.frame(time = c(0, 15), A = 1 - fraction, B = fraction),
    flow_rate = 0.5, temperature = 30, method_id = id,
    column_id = "C18", instrument_id = "LC-1"
  )
  measure_retention_method(program, "B", "water-ACN", 0.5, 0.2)
}, LETTERS[1:4], b)
runs <- data.frame(
  run_id = paste0("run", 1:4), method_id = LETTERS[1:4],
  method_revision = "method-v1", source_id = "constructed",
  analyte_id = "A", feature_id = "p1", assignment_revision = "v1",
  status = "observed", location = 0.5 * (1 + exp(4 - 8 * b)),
  time_unit = "min", fwhm_min = c(0.141, 0.072, 0.037, 0.025)
)
fit <- measure_retention_width_fit(measure_retention_fit(runs, methods))
tidy(fit)
#> # A tibble: 1 × 3
#>   term             estimate std.error
#>   <chr>               <dbl>     <dbl>
#> 1 effective_plates    9721.      364.
predict(fit, methods[[1]])
#> # A tibble: 1 × 22
#>   method_id method_revision model ln_k0 slope status retention_time window_end
#>   <chr>     <chr>           <chr> <dbl> <dbl> <chr>           <dbl>      <dbl>
#> 1 A         method-v1       lss/1     4     8 eluted           6.01         15
#> # ℹ 14 more variables: time_unit <chr>, temperature_assumed <lgl>,
#> #   analyte_id <chr>, fit_revision <chr>, loss <chr>, effective_fraction <dbl>,
#> #   extrapolated <lgl>, std_error <dbl>, width_model <chr>,
#> #   width_revision <chr>, effective_plates <dbl>, fwhm_min <dbl>,
#> #   fwhm_std_error <dbl>, width_extrapolated <lgl>
```
