# Map optimizer suggestions to feasible chromatography programs

Give an optimizer the numeric bounds and categorical choices from
`measure_method_domain()`. Pass each suggestion to
`measure_method_candidate()` before using it. A point inside the
individual bounds can still violate a mixture, timing, slope, equipment
or cycle constraint.

## Usage

``` r
measure_method_domain(
  space,
  n_segments = NULL,
  isocratic = FALSE,
  representation = c("duration", "time"),
  backend = c("mixed", "continuous")
)

measure_method_candidate(domain, parameters, method_id = NULL)
```

## Arguments

- space:

  A
  [`measure_method_space()`](https://jameshwade.github.io/measure/dev/reference/measure_method_space.md).
  These variables describe the analytical method. Keep reaction and
  formulation conditions separate.

- n_segments:

  Number of segments to optimize. If the space permits a range, select
  one count per domain so each suggestion has a fixed size.

- isocratic:

  If `TRUE`, optimize a single composition for all knots.

- representation:

  Use segment durations or absolute times from zero.

- backend:

  Parameter types accepted by the optimizer. `"continuous"` rejects
  domains with varying categorical choices. `"mixed"` accepts both
  numeric and character coordinates. Both require a caller that can
  reject infeasible suggestions and request another.

- domain:

  The complete list returned by `measure_method_domain()`.

- parameters:

  Named list of scalar values, one for each entry in `domain$bounds` and
  `domain$choices`. Omit fixed settings. Use the units in
  `domain$units`.

- method_id:

  Optional identifier for the proposed method.

## Value

`measure_method_domain()` returns a list with numeric `bounds`,
categorical `choices`, `fixed` settings, `units`, `balance_solvent`, and
the space. When `fixed_runtime` is set, subtract the sum of the supplied
durations from it to obtain the last duration.
`measure_method_candidate()` returns a validated
[`measure_gradient_program()`](https://jameshwade.github.io/measure/dev/reference/measure_gradient_program.md).
Its `metadata$optimizer` retains the original suggestion, fixed
settings, solvent order, space revision and conversion settings. Save
the domain with the program for replay.

## Details

The initial knot is at zero. `duration_1` or `time_1` describes the
first segment end. For a fixed runtime, the final duration follows from
the earlier segments. `fraction_0_A` gives the fraction of solvent A at
the initial knot. The last varying solvent in `space$solvent_bounds`
supplies the balance at each knot. Flow and column temperature stay
constant. Overheads use the space's durations and the program's default
compositions.

A suggestion that violates a method constraint raises
`measure_error_infeasible_method` with a `violations` table. Malformed
parameters and unsupported backends raise separate errors. No function
here sends commands to an instrument.

## See also

[`measure_method_sample()`](https://jameshwade.github.io/measure/dev/reference/measure_method_sample.md),
[`measure_method_feasibility()`](https://jameshwade.github.io/measure/dev/reference/measure_method_feasibility.md),
[`measure_separation_objectives()`](https://jameshwade.github.io/measure/dev/reference/measure_separation_objectives.md)

## Examples

``` r
space <- measure_method_space(
  list(A = c(0.1, 0.9), B = c(0.1, 0.9)),
  runtime_bounds = c(3, 6), segment_duration_bounds = c(1, 4),
  n_segments = 2, flow_bounds = c(0.5, 0.5),
  columns = c("C8", "C18")
)
domain <- measure_method_domain(space)
domain$bounds
#> $duration_1
#> [1] 1 4
#> 
#> $duration_2
#> [1] 1 4
#> 
#> $fraction_0_A
#> [1] 0.1 0.9
#> 
#> $fraction_1_A
#> [1] 0.1 0.9
#> 
#> $fraction_2_A
#> [1] 0.1 0.9
#> 
domain$choices
#> $column_id
#> [1] "C8"  "C18"
#> 
plan <- measure_method_candidate(domain, list(
  duration_1 = 2, duration_2 = 3,
  fraction_0_A = 0.8, fraction_1_A = 0.2, fraction_2_A = 0.5,
  column_id = "C18"
))
as_gradient_times(plan)
#> # A tibble: 3 × 4
#>    time flow_rate     A     B
#>   <dbl>     <dbl> <dbl> <dbl>
#> 1     0       0.5   0.8   0.2
#> 2     2       0.5   0.2   0.8
#> 3     5       0.5   0.5   0.5
```
