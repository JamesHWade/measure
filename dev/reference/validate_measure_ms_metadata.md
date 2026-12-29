# Validate MS acquisition metadata

Rechecks schema, numeric ranges, unit pairing, uniqueness, and (when
`target` is supplied) foreign-key references against a
[`measure_acquisition()`](https://jameshwade.github.io/measure/dev/reference/measure_acquisition.md).

## Usage

``` r
validate_measure_ms_metadata(x, target = NULL)
```

## Arguments

- x:

  A `measure_ms_metadata` object.

- target:

  Optional
  [`measure_acquisition()`](https://jameshwade.github.io/measure/dev/reference/measure_acquisition.md)
  to validate `stream_id` and `scan_id` references against.

## Value

`x`, invisibly, when valid.
