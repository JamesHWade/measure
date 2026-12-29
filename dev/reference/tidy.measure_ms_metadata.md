# Tidy MS acquisition metadata

Return either the `precursors` table or the `stream_context` table from
a
[`measure_ms_metadata()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_metadata.md)
object.

## Usage

``` r
# S3 method for class 'measure_ms_metadata'
tidy(x, type = c("precursors", "stream_context"), ...)
```

## Arguments

- x:

  A
  [`measure_ms_metadata()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_metadata.md)
  object.

- type:

  Which table to return: `"precursors"` or `"stream_context"`.

- ...:

  Reserved; currently unused.

## Value

A tibble.
