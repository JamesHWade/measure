# Declare applicability metadata for a registered step

Constructs a validated `measure_step_applicability` specification
describing the structural inputs, required context, effect,
preconditions/conflicts, and maturity of a recipe step registered via
[`register_measure_step()`](https://jameshwade.github.io/measure/dev/reference/register_measure_step.md).

## Usage

``` r
measure_step_applicability(
  data_format = "measure_list",
  ndim = "1d",
  axis_spacing = c("any", "regular"),
  excluded_axis_domains = character(),
  min_points = 1L,
  min_channels = 1L,
  min_samples = 1L,
  allow_missing_values = TRUE,
  value_domain = c("any", "positive", "transmittance"),
  required_roles = character(),
  required_columns = character(),
  optional_packages = character(),
  effect = "transform_signal",
  requires_before = character(),
  conflicts_with = character(),
  maturity = c("stable", "reference_verified", "experimental", "superseded")
)
```

## Arguments

- data_format:

  Character vector of supported input representations: any subset of
  `"tabular_wide"`, `"tabular_long"`, `"tabular_features"`,
  `"measure_list"`, `"measure_nd_list"`, `"acquisition"`.

- ndim:

  Character vector of supported measurement dimensionalities: subset of
  `c("1d", "nd")`.

- axis_spacing:

  Required coordinate spacing: `"any"` or `"regular"`.

- excluded_axis_domains:

  Optional character vector of axis domains for which the step is
  physically inapplicable (subset of `"ft_frequency"`, `"time_domain"`,
  `"chromatographic"`, `"wavelength"`, `"mass_charge"`, `"other"`). For
  example, nonlinear time-warping steps declare
  `excluded_axis_domains = "ft_frequency"` because warping a
  Fourier-transform frequency axis (`ppm`, `Hz`, `cm^-1`) distorts
  scalar couplings, lineshapes, and quantitative integrals.

- min_points:

  Positive integer minimum number of observed points per measurement.

- min_channels:

  Positive integer minimum number of measurement channels (e.g., `2L`
  for multi-channel alignment/ratio/combine steps).

- min_samples:

  Positive integer minimum number of samples required (e.g., `2L` for
  cross-sample scaling, MSC, or outlier detection).

- allow_missing_values:

  Logical; whether `NA` signal values are tolerated without prior
  imputation.

- value_domain:

  Required signal domain: `"any"`, `"positive"` (strictly `> 0`), or
  `"transmittance"` (positive transmittance values).

- required_roles:

  Character vector of required sample/column roles from `"blank"`,
  `"standard"`, `"qc"`, `"reference"`, `"outcome"`, `"batch"`,
  `"run_order"`, `"dilution"`, `"surrogate"`, `"calibration"`.

- required_columns:

  Character vector of required internal column kinds (currently subset
  of `c("peaks", ".peaks")`).

- optional_packages:

  Character vector of optional R packages required at runtime (e.g.,
  `"dtw"`, `"ptw"`, `"multiway"`, `"reticulate"`).

- effect:

  Single non-blank string summarizing what the step adds or changes
  (e.g., `"baseline_correct"`, `"smooth_signal"`, `"detect_peaks"`).

- requires_before:

  Character vector of step categories that must precede this step (e.g.,
  `"io"`, `"peaks"`).

- conflicts_with:

  Character vector of step names or categories that conflict with this
  step.

- maturity:

  Maturity level: `"reference_verified"`, `"stable"`, `"experimental"`,
  or `"superseded"`.

## Value

A validated S3 list of class `measure_step_applicability`.

## Details

Declarations are evaluated by
[`measure_applicable_steps()`](https://jameshwade.github.io/measure/dev/reference/measure_applicable_steps.md)
to classify each step as `"applicable"`, `"not_applicable"`, or
`"cannot_be_determined"` for a given dataset without ranking methods or
claiming scientific superiority.

## See also

[`measure_pack_applicability()`](https://jameshwade.github.io/measure/dev/reference/measure_pack_applicability.md),
[`register_measure_step()`](https://jameshwade.github.io/measure/dev/reference/register_measure_step.md),
[`measure_applicable_steps()`](https://jameshwade.github.io/measure/dev/reference/measure_applicable_steps.md)

## Examples

``` r
measure_step_applicability(
  data_format = "measure_list",
  ndim = "1d",
  axis_spacing = "regular",
  min_points = 5L,
  allow_missing_values = FALSE,
  effect = "smooth_signal",
  requires_before = "io",
  maturity = "reference_verified"
)
#> $input_structure
#> $input_structure$data_format
#> [1] "measure_list"
#> 
#> $input_structure$ndim
#> [1] "1d"
#> 
#> $input_structure$axis_spacing
#> [1] "regular"
#> 
#> $input_structure$excluded_axis_domains
#> character(0)
#> 
#> $input_structure$min_points
#> [1] 5
#> 
#> $input_structure$min_channels
#> [1] 1
#> 
#> $input_structure$min_samples
#> [1] 1
#> 
#> $input_structure$allow_missing_values
#> [1] FALSE
#> 
#> $input_structure$value_domain
#> [1] "any"
#> 
#> 
#> $required_context
#> $required_context$required_roles
#> character(0)
#> 
#> $required_context$required_columns
#> character(0)
#> 
#> $required_context$optional_packages
#> character(0)
#> 
#> 
#> $effect
#> [1] "smooth_signal"
#> 
#> $preconditions
#> $preconditions$requires_before
#> [1] "io"
#> 
#> $preconditions$conflicts_with
#> character(0)
#> 
#> 
#> $maturity
#> [1] "reference_verified"
#> 
#> attr(,"class")
#> [1] "measure_step_applicability"
```
