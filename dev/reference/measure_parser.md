# Retrieve or attach a parser declaration

`measure_parser()` retrieves the attached `measure_parser_declaration`
from a `measure_record`, `measure_nd_tbl`, `measure_nd_list`,
`measure_acquisition`, or `measure_results` object (returning `NULL`
when absent). `measure_set_parser()` attaches or removes a validated
parser declaration.

## Usage

``` r
measure_parser(x)

measure_set_parser(x, declaration)
```

## Arguments

- x:

  A `measure_record`, `measure_nd_tbl`, `measure_nd_list`,
  `measure_acquisition`, or `measure_results` object.

- declaration:

  A
  [`measure_parser_declaration()`](https://jameshwade.github.io/measure/dev/reference/measure_parser_declaration.md)
  object, or `NULL` to remove any attached declaration.

## Value

`measure_parser()` returns a `measure_parser_declaration` or `NULL`.
`measure_set_parser()` returns `x` with the declaration attached or
removed.

## See also

[`measure_parser_declaration()`](https://jameshwade.github.io/measure/dev/reference/measure_parser_declaration.md),
[`check_measure_bundle()`](https://jameshwade.github.io/measure/dev/reference/check_measure_bundle.md)

## Examples

``` r
rec <- measure_record()
decl <- measure_parser_declaration("demo-parser", "1.0.0", "CSV export")
rec <- measure_set_parser(rec, decl)
measure_parser(rec)
#> <measure_parser_declaration>
#>   Parser: demo-parser 1.0.0
#>   Profile: measure-record v1
#>   Source format: CSV export
#>   Source digests: 0
#>   Omitted fields: 0
#>   Assumptions: 0
```
