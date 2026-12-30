# Evaluate feasibility of a gradient program against a method search space

Checks units, solvent channels, segment count and durations, total
analytical runtime, solvent fraction bounds, flow rate, optional
temperature and gradient-slope limits, total instrument-time and
solvent-volume ceilings, and categorical column/detector/instrument
compatibility. Each active overhead phase has its own flow, pressure and
solvent checks. Returns every violated constraint with units and bounds
without mutating the program. Rebuild an edited program with
[`measure_gradient_program()`](https://jameshwade.github.io/measure/dev/reference/measure_gradient_program.md)
first. Inconsistent schedules and stale resource totals raise an error.

## Usage

``` r
measure_method_feasibility(program, space, tol = 1e-09)

# S3 method for class 'measure_method_feasibility'
print(x, ...)

# S3 method for class 'measure_method_feasibility'
tidy(x, ...)
```

## Arguments

- program:

  A `measure_gradient_program` object.

- space:

  A `measure_method_space` object.

- tol:

  Non-negative finite numerical boundary tolerance. Default `1e-9`.

- x:

  A `measure_method_feasibility` object.

- ...:

  Additional arguments (unused).

## Value

A `measure_method_feasibility` S3 object with `feasible` (logical),
`n_violations` (integer), and `violations` (tibble with `constraint`,
`observed`, `limit`, `unit`, `message`).

## See also

[`measure_gradient_program()`](https://jameshwade.github.io/measure/dev/reference/measure_gradient_program.md),
[`measure_method_space()`](https://jameshwade.github.io/measure/dev/reference/measure_method_space.md),
[`measure_method_sample()`](https://jameshwade.github.io/measure/dev/reference/measure_method_sample.md)
