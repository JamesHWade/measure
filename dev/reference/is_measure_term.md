# Test whether an object is a vocabulary term

Test whether an object is a vocabulary term

## Usage

``` r
is_measure_term(x)
```

## Arguments

- x:

  Object to test.

## Value

`TRUE` if `x` inherits from `measure_term`, otherwise `FALSE`.

## Examples

``` r
is_measure_term(measure_term("ucum", "cm-1"))
#> [1] TRUE
is_measure_term("cm-1")
#> [1] FALSE
```
