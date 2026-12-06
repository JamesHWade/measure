# Validate a parser declaration

Rechecks all fields, optional vocabulary terms, source digests, and
profile compatibility of a `measure_parser_declaration`.

## Usage

``` r
validate_measure_parser_declaration(
  x,
  target = NULL,
  call = rlang::caller_env()
)
```

## Arguments

- x:

  A `measure_parser_declaration` object.

- target:

  Optional measurement object to verify profile compatibility and source
  SHA-256 consistency against.

- call:

  Execution environment for error attribution.

## Value

`x`, invisibly, if valid.

## Examples

``` r
decl <- measure_parser_declaration("p", "1.0.0", "CSV export")
validate_measure_parser_declaration(decl)
```
