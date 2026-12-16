# Fit peak widths for LC retention predictions

Fit a width model to one analyte's scouting runs. The retention fit
supplies the programs, timing, assignments and predicted elution times.
Adding widths leaves the retention coefficients unchanged. Use
[`predict()`](https://rdrr.io/r/stats/predict.html) to estimate both the
time and width of a peak on a new gradient.

## Usage

``` r
measure_retention_width_fit(
  fit,
  width_revision = "width-v1",
  width_model = c("constant-plates", "variance-floor")
)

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

  An LSS or quadratic
  [`measure_retention_fit()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_fit.md)
  for one analyte. Include a numeric `fwhm_min` column in the
  observations you pass to that function. Give the full width at half
  maximum (FWHM) in minutes. Use one measurement convention throughout.
  Supply positive widths and use `NA_real_` when a width is unavailable.
  Only observed peaks may have a width, and at least three widths must
  correspond to peaks predicted inside their acquisition windows. Keep
  other source values in separate columns.

- width_revision:

  Nonempty identifier for this width calibration. Record a new
  identifier when the measurements or their interpretation change.

- width_model:

  Choose `"constant-plates"` when one effective plate count provides an
  adequate width scale. Choose `"variance-floor"` when widths suggest an
  additional constant variance contribution and the nominal widths vary
  enough to estimate both terms.

- object, x:

  A fitted `measure_retention_width_fit`.

- newdata:

  One
  [`measure_retention_method()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_method.md)
  or a list of such methods. The method or methods must be compatible
  with the retention fit. A changed program needs a new method ID or
  revision.

- ...:

  Reserved for future use.

- type:

  Return the width parameters and conditional standard errors
  (`"coefficients"`) or the observations with diagnostics (`"runs"`).

## Value

`measure_retention_width_fit()` returns a width fit containing the
original retention fit, width parameters, support and diagnostics.
[`summary()`](https://rdrr.io/r/base/summary.html) reports the numbers
of used and excluded widths, the effective plate count, the fitted floor
when present, residual spread and nominal width support. `tidy(fit)`
returns parameter estimates and standard errors, while
`tidy(fit, "runs")` combines the original runs with width diagnostics.
[`predict()`](https://rdrr.io/r/stats/predict.html) adds `fwhm_min`,
`fwhm_std_error` (minutes), the `width_extrapolated` flag, effective
plate count and model identifiers to retention predictions. For the
variance model, `floor_fwhm` records the fitted floor in minutes. A
prediction with `status = "not_eluted"` has no width estimate or width
support flag.

## Details

For each method, the retention model predicts an adjusted crossing. Let
\\k(s)\\ be the fitted LSS or quadratic retention factor along the
delayed inlet program and \\z\\ that crossing from
[`measure_retention_time()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_method.md).
For Gaussian peaks and constant plate height, the nominal width in
minutes at unit plate count is \$\$a = \sqrt{8\ln 2}\\ k(z) \sqrt{t_0
\int_0^z (1 + k(s))^2/k(s)^3\\ds}.\$\$ The predicted FWHM is
\\a/\sqrt{N}\\. This uses \\H/u = t_0/N\\ with linear velocity \\u\\,
column length \\L\\, and \\N=L/H\\. In the isocratic limit the predicted
standard deviation is the column retention time divided by \\\sqrt{N}\\.
Post-column transit shifts the clock without adding dispersion.

With `width_model = "constant-plates"`, estimate \\-\ln(N)/2\\ as the
mean of \\\ln(\mathrm{FWHM})-\ln(a)\\ over at least three observed
widths with predicted in-window peaks. This gives a conditional median
under normal log errors. Excluded runs stay in the audit table. The
fitted count absorbs model error, detector broadening and other
unmodeled effects. Treat it as an effective calibration for this analyte
and system. Physical plate height and transfer to another system require
separate evidence.

With `width_model = "variance-floor"`, fit \\N\\ and a nonnegative FWHM
\\b\\ in minutes by minimizing squared log-width errors. The prediction
is \\\sqrt{a^2/N + b^2}\\. Independent Gaussian contributions add on the
variance scale. The estimated floor can also absorb errors in the
retention law or the way widths were measured. It is specific to this
analyte and system. Identifying both terms requires variation in the
nominal widths. An optimum with no plate contribution is rejected.

[`tidy()`](https://generics.r-lib.org/reference/tidy.html) and
[`predict()`](https://rdrr.io/r/stats/predict.html) use independent
log-width residuals of common variance and first-order propagation of
the fitted parameters. At a zero floor the fit reduces to constant
plates, so the floor standard error is missing and the other standard
errors condition on zero floor. All standard errors condition on the
retention model and clock. They exclude uncertainty in those inputs and
variation in a new injection.

A peak can elute within the range of the retention fit and still be
unusually narrow or wide. Check `width_extrapolated` for a nominal width
outside the range used for calibration and `extrapolated` for retention.
Neither flag tests whether the model fits a new gradient shape.

## References

[Theory of separation performance and peak width in gradient elution
liquid chromatography](https://pubmed.ncbi.nlm.nih.gov/35701036/).

## See also

[`vignette("lc-separation")`](https://jameshwade.github.io/measure/dev/articles/lc-separation.md)
compares both width models on the same gradient using
[`measure_predict_separation()`](https://jameshwade.github.io/measure/dev/reference/measure_predict_separation.md).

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
floor_fit <- measure_retention_width_fit(
  fit$retention, width_model = "variance-floor"
)
tidy(floor_fit)
#> # A tibble: 2 × 3
#>   term                estimate std.error
#>   <chr>                  <dbl>     <dbl>
#> 1 effective_plates 10124.      521.     
#> 2 floor_fwhm           0.00779   0.00355
```
