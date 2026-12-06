# Test whether an object is a parser declaration

Test whether an object is a parser declaration

## Usage

``` r
is_measure_parser_declaration(x)
```

## Arguments

- x:

  Object to test.

## Value

`TRUE` if `x` inherits from `measure_parser_declaration`, otherwise
`FALSE`.

## Examples

``` r
decl <- measure_parser_declaration("p", "1.0.0", "CSV export")
is_measure_parser_declaration(decl)
#> [1] TRUE
```
