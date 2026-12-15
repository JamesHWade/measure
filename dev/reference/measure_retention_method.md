# Predict ideal LC retention under a binary gradient

Add the timing and mobile phase information needed to interpret a
[`measure_gradient_program()`](https://jameshwade.github.io/measure/dev/reference/measure_gradient_program.md).
Use `measure_retention_time()` to predict one peak given linear solvent
strength (LSS) or quadratic coefficients.

## Usage

``` r
measure_retention_method(
  program,
  strong_solvent,
  mobile_phase_id,
  hold_up_time,
  dwell_time,
  assume_constant_temperature = FALSE
)

measure_retention_time(method, ln_k0, slope, curvature = NULL)
```

## Arguments

- program:

  A binary, constant-flow
  [`measure_gradient_program()`](https://jameshwade.github.io/measure/dev/reference/measure_gradient_program.md)
  with strictly increasing times in minutes, flow in mL/min, temperature
  in degrees C, and explicit method, instrument and column IDs. Time
  zero marks both program start and analyte entry into the column. For
  this model, `detector_delay` means **only** transit from column outlet
  to detector. Conditioning, washing and equilibration outside the
  analytical program do not extend the acquisition window.

- strong_solvent:

  Name of the strong solvent column in `program`.

- mobile_phase_id:

  Identifier for both phase formulations, including pH and additives.
  Change this ID if either formulation changes.

- hold_up_time:

  Mobile-phase transit time through the column, in minutes, excluding
  detector transit.

- dwell_time:

  Minutes for the programmed gradient to reach the column inlet relative
  to analyte entry. The inlet stays at the initial composition during
  this delay. Use zero for an inlet profile.

- assume_constant_temperature:

  If the program lacks a temperature, set this to `TRUE` only to assume
  that all runs shared one unknown temperature. Such methods cannot be
  combined with a known temperature. This assumption remains visible in
  predictions.

- method:

  A `measure_retention_method` object.

- ln_k0:

  Natural logarithm of the retention factor at zero strong solvent, in
  `[-100, 100]`.

- slope:

  Nonnegative solvent strength coefficient in `[0, 100]`, per unit
  fraction of strong solvent. These numerical limits do not indicate a
  physically calibrated range.

- curvature:

  Optional coefficient of squared strong solvent fraction in
  `[-50, 50]`. Omit it for LSS. Supplying a number, including zero,
  selects the quadratic model.

## Value

`measure_retention_method()` retains the supplied program and
declarations in a `measure_retention_method` object.
`measure_retention_time()` returns one row with method ID and revision,
model version, coefficients, `status` (`"eluted"` or `"not_eluted"`),
`retention_time` (`NA` if censored), and `window_end`, in minutes.
Quadratic predictions also report `curvature` and `increasing_k`. The
latter flags a positive derivative of log retention factor with respect
to solvent fraction anywhere in the inlet history before the crossing.
It is missing for a censored peak.

## Details

LSS uses \\\ln k = \ln k_0 - S \phi\\, with strong solvent fraction
\\\phi\\ between zero and one. Assuming equilibrium and an undistorted
gradient, solve \\\int_0^z 1/k(\phi(u))\\du = t_0\\ for the adjusted
retention time \\z\\. Here \\t_0\\ is `hold_up_time` and \\\phi(u)\\ is
the delayed inlet profile. Add \\t_0\\ and `detector_delay` to obtain
the detector time. For an isocratic run this gives \\t_0(1 + k)\\ plus
detector transit, independent of dwell.

The quadratic model uses \\\ln k = \ln k_0 - S \phi + C \phi^2\\, with
curvature \\C\\. It uses the same clock and integrates the reciprocal
retention factor separately on each gradient segment. Positive curvature
can make retention increase with solvent strength above \\S/(2C)\\.
Check the predicted range before using this empirical model outside the
compositions that informed the fit.

A peak exactly at the acquisition endpoint counts as eluted. A later
peak is right-censored at that endpoint. Censoring describes the model's
prediction within the available time. It cannot establish whether an
instrument detected a peak.

## References

Den Uijl et al. (2021). Recent applications of retention modelling in
liquid chromatography.
[doi:10.1002/jssc.202000905](https://doi.org/10.1002/jssc.202000905) .

## Examples

``` r
program <- measure_gradient_program(
  data.frame(time = c(0, 2, 10), A = c(0.9, 0.9, 0.2), B = c(0.1, 0.1, 0.8)),
  flow_rate = 0.5, temperature = 30, detector_delay = 0.1,
  column_id = "C18-1", instrument_id = "LC-1", method_id = "ramp"
)
method <- measure_retention_method(
  program, "B", "water-acetonitrile", hold_up_time = 0.5, dwell_time = 0.2
)
measure_retention_time(method, ln_k0 = 4, slope = 8)
#> # A tibble: 1 × 10
#>   method_id method_revision model ln_k0 slope status retention_time window_end
#>   <chr>     <chr>           <chr> <dbl> <dbl> <chr>           <dbl>      <dbl>
#> 1 ramp      method-v1       lss/1     4     8 eluted           5.78         10
#> # ℹ 2 more variables: time_unit <chr>, temperature_assumed <lgl>
measure_retention_time(method, ln_k0 = 4, slope = 8, curvature = 2)
#> # A tibble: 1 × 12
#>   method_id method_revision model   ln_k0 slope status retention_time window_end
#>   <chr>     <chr>           <chr>   <dbl> <dbl> <chr>           <dbl>      <dbl>
#> 1 ramp      method-v1       quadra…     4     8 eluted           6.00         10
#> # ℹ 4 more variables: time_unit <chr>, temperature_assumed <lgl>,
#> #   curvature <dbl>, increasing_k <lgl>
measure_retention_time(method, ln_k0 = 15, slope = 8)
#> # A tibble: 1 × 10
#>   method_id method_revision model ln_k0 slope status   retention_time window_end
#>   <chr>     <chr>           <chr> <dbl> <dbl> <chr>             <dbl>      <dbl>
#> 1 ramp      method-v1       lss/1    15     8 not_elu…             NA         10
#> # ℹ 2 more variables: time_unit <chr>, temperature_assumed <lgl>
```
