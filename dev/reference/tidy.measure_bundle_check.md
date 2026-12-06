# Tidy a bundle conformance check result

Tidy a bundle conformance check result

## Usage

``` r
# S3 method for class 'measure_bundle_check'
tidy(x, ...)
```

## Arguments

- x:

  A `measure_bundle_check` object.

- ...:

  Additional arguments; currently unused.

## Value

The `violations` tibble with columns `severity`, `table`, `key`, `rule`,
and `message`.
