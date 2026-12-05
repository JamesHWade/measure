# Convert a gradient program between absolute-time and segment-duration tables

Convert a gradient program between absolute-time and segment-duration
tables

## Usage

``` r
as_gradient_durations(program)

as_gradient_times(program)
```

## Arguments

- program:

  A `measure_gradient_program` object from
  [`measure_gradient_program()`](https://jameshwade.github.io/measure/dev/reference/measure_gradient_program.md).

## Value

A tibble in duration form (`as_gradient_durations()`) or absolute-time
form (`as_gradient_times()`), suitable for lossless round-tripping back
into
[`measure_gradient_program()`](https://jameshwade.github.io/measure/dev/reference/measure_gradient_program.md).

## See also

[`measure_gradient_program()`](https://jameshwade.github.io/measure/dev/reference/measure_gradient_program.md)
