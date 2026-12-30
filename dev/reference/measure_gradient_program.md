# Define an isocratic or piecewise-linear chromatography gradient program

`measure_gradient_program()` constructs a validated chromatography
method program from either absolute-time knots (`time`) or segment
durations (`duration`), supporting general increasing, decreasing, hold,
or multi-solvent programs without imposing monotonic composition rules.

## Usage

``` r
measure_gradient_program(
  program,
  flow_rate = 1,
  solvent_cols = NULL,
  time_unit = "min",
  flow_unit = "mL/min",
  temperature = NULL,
  temp_unit = "C",
  pre_flush_time = 0,
  pre_flush_composition = NULL,
  pre_flush_flow = NULL,
  post_flush_time = 0,
  post_flush_composition = NULL,
  post_flush_flow = NULL,
  equilibration_time = 0,
  equilibration_composition = NULL,
  equilibration_flow = NULL,
  detector_delay = 0,
  column_id = NULL,
  detector_id = NULL,
  instrument_id = NULL,
  method_id = NULL,
  method_revision = "method-v1",
  allow_step = FALSE,
  sum_tol = 1e-06,
  conditioning_time = 0,
  conditioning_composition = NULL,
  conditioning_flow = NULL
)

# S3 method for class 'measure_gradient_program'
print(x, ...)

# S3 method for class 'measure_gradient_program'
tidy(x, type = c("schedule", "overheads", "resources", "solvent"), ...)
```

## Arguments

- program:

  A data frame specifying the analytical gradient table with:

  - Either a `time` column (absolute times starting at `0`, strictly
    increasing for linear ramps or non-decreasing when
    `allow_step = TRUE`) OR a `duration` column (with row 1 equal to `0`
    for the initial state and subsequent rows `> 0`, or `>= 0` when
    `allow_step = TRUE`). Supply exactly one of `time` or `duration`.

  - One or more solvent fraction columns (`solvent_cols`, defaulting to
    all columns other than `time`, `duration`, and `flow_rate`), each in
    `[0, 1]` and summing to `1` per row within `sum_tol`.

  - Optional per-knot `flow_rate` column (overrides scalar `flow_rate`).

- flow_rate:

  Positive finite scalar flow rate (in `flow_unit`) when `program` does
  not include a `flow_rate` column. Default `1.0`.

- solvent_cols:

  Optional character vector naming the solvent fraction columns in
  `program`. Defaults to all columns except `time`, `duration`, and
  `flow_rate`. Names must be unique. The fields `knot_id`, `phase`,
  `time`, `duration` and `flow_rate` are reserved.

- time_unit:

  Single non-empty string declaring time units. Default `"min"`.

- flow_unit:

  Single non-empty string declaring flow-rate units. Default `"mL/min"`.

- temperature:

  Optional finite scalar column temperature.

- temp_unit:

  Single non-empty string declaring temperature units. Default `"C"`.

- pre_flush_time:

  Non-negative finite pre-acquisition flush duration (in `time_unit`).
  Default `0`.

- pre_flush_composition:

  Optional named numeric solvent composition vector for pre-flush
  (defaults to initial gradient composition).

- pre_flush_flow:

  Optional positive flow rate for pre-flush (defaults to initial
  gradient flow rate).

- post_flush_time:

  Non-negative finite post-acquisition flush duration. Default `0`.

- post_flush_composition:

  Optional named numeric solvent composition vector for post-flush
  (defaults to final gradient composition).

- post_flush_flow:

  Optional positive flow rate for post-flush (defaults to final gradient
  flow rate).

- equilibration_time:

  Non-negative finite re-equilibration duration. Default `0`.

- equilibration_composition:

  Optional named numeric solvent composition vector for equilibration
  (defaults to initial gradient composition).

- equilibration_flow:

  Optional positive flow rate for equilibration (defaults to initial
  gradient flow rate).

- detector_delay:

  Non-negative finite detector/dwell delay time (in `time_unit`).
  Default `0`.

- column_id:

  Optional character column identifier.

- detector_id:

  Optional character detector identifier.

- instrument_id:

  Optional character instrument identifier.

- method_id:

  Optional character method identifier.

- method_revision:

  Non-empty string declaring the method revision. Default `"method-v1"`.

- allow_step:

  Logical; allow zero-duration instantaneous step transitions (repeated
  timestamps)? Default `FALSE`.

- sum_tol:

  Tolerance for checking solvent fraction row sums equal 1. Default
  `1e-6`.

- conditioning_time:

  Duration of a separate conditioning phase between pre-flush and
  acquisition, in `time_unit`. Zero omits this phase.

- conditioning_composition, conditioning_flow:

  Solvent fractions and flow during conditioning. Both default to the
  initial gradient state.

- x:

  A `measure_gradient_program` object.

- ...:

  Additional arguments (unused).

- type:

  Table to return. Choose `"schedule"` (default), `"overheads"`,
  `"resources"` or `"solvent"`. The solvent table has one row for each
  phase and solvent, including unused phases. Phase duration repeats
  across solvents. Sum volumes across rows and count each duration once.

## Value

A `measure_gradient_program` S3 object with components:

- `schedule`: Canonical tibble with `knot_id`, `time`, `duration`,
  `flow_rate`, and solvent fraction columns.

- `overheads`: Tibble of `phase` (`"pre_flush"`, optional
  `"conditioning"`, `"post_flush"`, `"equilibration"`), `duration`,
  `flow_rate`, and solvent fractions.

- `resources`: Named list of exact `analytical_runtime`,
  `overhead_time`, `total_instrument_time`, `detector_delay`,
  `analytical_solvent`, `overhead_solvent`, `total_solvent`,
  `total_solvent_volume`, `max_gradient_slope`, and `is_isocratic`.

- `metadata`: Declared units, `representation` (`"time"` or
  `"duration"`), `solvent_cols`, `temperature`, `column_id`,
  `detector_id`, `instrument_id`, `method_id`, and `method_revision`.

## Details

Analytical gradient runtime, pre/post flush, conditioning,
equilibration, detector delay, total instrument occupancy time, and
exact piecewise solvent consumption per solvent channel are computed and
stored separately. Use `tidy(program, type = "solvent")` to audit each
phase. Volumes use the numerator of `flow_unit`. Detector delay
describes a timing offset and adds neither occupancy nor solvent
consumption.

## See also

[`as_gradient_durations()`](https://jameshwade.github.io/measure/dev/reference/as_gradient_durations.md),
[`as_gradient_times()`](https://jameshwade.github.io/measure/dev/reference/as_gradient_durations.md),
[`measure_method_space()`](https://jameshwade.github.io/measure/dev/reference/measure_method_space.md),
[`measure_method_feasibility()`](https://jameshwade.github.io/measure/dev/reference/measure_method_feasibility.md),
[`measure_separation_objectives()`](https://jameshwade.github.io/measure/dev/reference/measure_separation_objectives.md)

## Examples

``` r
grad <- measure_gradient_program(
  tibble::tibble(
    time = c(0, 2, 10, 12),
    A = c(0.95, 0.95, 0.20, 0.20),
    B = c(0.05, 0.05, 0.80, 0.80)
  ),
  flow_rate = 0.5,
  post_flush_time = 2,
  equilibration_time = 3
)
grad
#> <measure_gradient_program>
#>   Kind: piecewise_linear (revision: method-v1)
#>   Timeline: analytical = 12 min, overheads = 5 min, total = 17 min
#>   Solvent use: total = 8.5 mL (A=5.075, B=3.425)
tidy(grad, type = "solvent")
#> # A tibble: 8 × 6
#>   phase         solvent volume volume_unit duration time_unit
#>   <chr>         <chr>    <dbl> <chr>          <dbl> <chr>    
#> 1 pre_flush     A        0     mL                 0 min      
#> 2 pre_flush     B        0     mL                 0 min      
#> 3 analysis      A        3.45  mL                12 min      
#> 4 analysis      B        2.55  mL                12 min      
#> 5 post_flush    A        0.2   mL                 2 min      
#> 6 post_flush    B        0.8   mL                 2 min      
#> 7 equilibration A        1.42  mL                 3 min      
#> 8 equilibration B        0.075 mL                 3 min      
```
