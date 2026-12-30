# Reproducibly sample feasible chromatography methods from a search space

Generates `n` distinct, feasibility-verified
[`measure_gradient_program()`](https://jameshwade.github.io/measure/dev/reference/measure_gradient_program.md)
candidates from a
[`measure_method_space()`](https://jameshwade.github.io/measure/dev/reference/measure_method_space.md)
using either `"random_gradient"` or `"isocratic_scouting"`
initialization, retaining seed and RNG provenance. Sampling uses
constant flow throughout the cycle. When the space lists compatible
setups, each draw uses one row and its limits. Occupancy and solvent
limits narrow the runtime and flow draws before the full feasibility
check. The resulting draws need not be uniform over the space.

## Usage

``` r
measure_method_sample(
  space,
  n,
  strategy = c("random_gradient", "isocratic_scouting"),
  seed = NULL,
  method_id_prefix = "M",
  max_attempts = max(200, 50 * n)
)

# S3 method for class 'measure_method_design'
print(x, ...)

# S3 method for class 'measure_method_design'
tidy(x, ...)
```

## Arguments

- space:

  A `measure_method_space` object.

- n:

  Positive integer number of feasible programs to generate.

- strategy:

  Sampling strategy: `"random_gradient"` (default) or
  `"isocratic_scouting"`.

- seed:

  Optional integer seed for deterministic reproducibility.

- method_id_prefix:

  Prefix for generated `method_id` strings. Default `"M"`.

- max_attempts:

  Maximum candidate draws before erroring if the space is too tightly
  constrained. Default `max(200, 50 * n)`.

- x:

  A `measure_method_design` object.

- ...:

  Additional arguments (unused).

## Value

A list with class `measure_method_design` containing:

- `programs`: List of `n` feasible `measure_gradient_program` objects.

- `summary`: Tibble summarizing each candidate's `method_id`,
  `n_segments`, `analytical_runtime`, `total_instrument_time`,
  `total_solvent_volume`, `flow_rate`, declared units, `temperature`,
  `column_id`, `detector_id`, `instrument_id`, `is_isocratic`, and
  `feasible`.

- `space`: The `measure_method_space` used for sampling.

- `provenance`: Named list recording `strategy`, `seed`, `rng_kind`,
  `rng_kind_components`, `space_revision`, `method_id_prefix`, and
  `n_attempts`.

## See also

[`measure_method_extend()`](https://jameshwade.github.io/measure/dev/reference/measure_method_extend.md),
[`measure_method_space()`](https://jameshwade.github.io/measure/dev/reference/measure_method_space.md),
[`measure_method_feasibility()`](https://jameshwade.github.io/measure/dev/reference/measure_method_feasibility.md)
