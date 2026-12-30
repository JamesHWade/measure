# Define a bounded chromatography method search space

`measure_method_space()` declares feasible bounds on gradient runtime,
segment counts and durations, solvent compositions, flow rate,
temperature, optional gradient slope, and categorical
instrument/column/detector options. Impossible spaces (for example,
incompatible solvent-sum bounds or minimum segment duration exceeding
maximum runtime) are rejected upfront.

## Usage

``` r
measure_method_space(
  solvent_bounds,
  runtime_bounds,
  segment_duration_bounds,
  n_segments = c(1L, 4L),
  flow_bounds = c(0.1, 2),
  temperature_bounds = NULL,
  max_gradient_slope = NULL,
  columns = NULL,
  detectors = NULL,
  instruments = NULL,
  overheads = list(pre_flush_time = 0, post_flush_time = 0, equilibration_time = 0,
    detector_delay = 0),
  time_unit = "min",
  flow_unit = "mL/min",
  temp_unit = "C",
  space_revision = "space-v1",
  max_instrument_time = NULL,
  max_solvent_volume = NULL,
  equipment = NULL
)

# S3 method for class 'measure_method_space'
print(x, ...)
```

## Arguments

- solvent_bounds:

  Named list of length-2 numeric vectors `c(min, max)` in `[0, 1]` for
  each solvent channel (at least 2 solvents).

- runtime_bounds:

  Length-2 positive numeric vector `c(min, max)` for analytical gradient
  runtime (in `time_unit`).

- segment_duration_bounds:

  Length-2 positive numeric vector `c(min, max)` for individual segment
  durations.

- n_segments:

  Integer scalar or length-2 integer vector `c(min, max)` of allowed
  analytical segments (`>= 1`). Default `c(1L, 4L)`.

- flow_bounds:

  Length-2 positive numeric vector `c(min, max)` for flow rate (in
  `flow_unit`). Default `c(0.1, 2.0)`.

- temperature_bounds:

  Optional length-2 numeric vector `c(min, max)` for column temperature
  (in `temp_unit`).

- max_gradient_slope:

  Optional positive numeric ceiling on `|dc/dt|` (solvent fraction per
  `time_unit`).

- columns:

  Optional character vector of allowed `column_id` values.

- detectors:

  Optional character vector of allowed `detector_id` values.

- instruments:

  Optional character vector of allowed `instrument_id` values.

- overheads:

  Named list of default overhead timings (`pre_flush_time`,
  `conditioning_time`, `post_flush_time`, `equilibration_time`,
  `detector_delay`) applied to sampled and suggested candidates.
  Reported programs can have different overheads.

- time_unit:

  Time unit declaration. Default `"min"`.

- flow_unit:

  Flow-rate unit declaration. Default `"mL/min"`.

- temp_unit:

  Temperature unit declaration. Default `"C"`.

- space_revision:

  Non-empty string identifying the search-space revision. Default
  `"space-v1"`.

- max_instrument_time:

  Optional finite non-negative ceiling on total instrument occupancy
  time (in `time_unit`). Detector delay is excluded.

- max_solvent_volume:

  Optional finite non-negative ceiling on total solvent volume (in the
  volume numerator of `flow_unit`).

- equipment:

  Optional data frame of compatible setups. Supply this in place of
  `columns`, `detectors` and `instruments` when choices depend on one
  another. Each row gives a unique combination of character
  `instrument_id`, `column_id` and `detector_id`. Optional numeric
  columns `max_flow` and `max_temperature` limit each setup in
  `flow_unit` and `temp_unit`. Temperature limits require
  `temperature_bounds`.

  For a pressure screen, supply both `max_pressure_bar` and
  `bar_per_flow`. The latter is a caller-supplied upper bound on
  pressure in bar per unit of flow over the entire declared range of
  solvents and temperatures. The screen multiplies this bound by the
  highest flow in each active phase. Use it only if you have established
  such a bound for that setup. It cannot verify actual pressure or
  qualify hardware.

- x:

  A `measure_method_space` object.

- ...:

  Additional arguments (unused).

## Value

A `measure_method_space` S3 object.

## See also

[`measure_gradient_program()`](https://jameshwade.github.io/measure/dev/reference/measure_gradient_program.md),
[`measure_method_feasibility()`](https://jameshwade.github.io/measure/dev/reference/measure_method_feasibility.md),
[`measure_method_sample()`](https://jameshwade.github.io/measure/dev/reference/measure_method_sample.md),
[`measure_method_domain()`](https://jameshwade.github.io/measure/dev/reference/measure_method_domain.md)

## Examples

``` r
space <- measure_method_space(
  solvent_bounds = list(A = c(0.1, 0.95), B = c(0.05, 0.9)),
  runtime_bounds = c(5, 20),
  segment_duration_bounds = c(1, 15),
  n_segments = c(1L, 3L),
  flow_bounds = c(0.3, 1.0),
  max_gradient_slope = 0.25
)
space
#> <measure_method_space>
#>   Revision: space-v1
#>   Runtime: [5, 20] min (segments: 1..3, seg duration: [1, 15] min)
#>   Flow: [0.3, 1] mL/min
#>   Solvents: A=[0.1,0.95], B=[0.05,0.9]
#>   Max slope: 0.25 fraction/min
```
