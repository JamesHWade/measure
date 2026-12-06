# Test whether an object is a vocabulary annotation table

Test whether an object is a vocabulary annotation table

## Usage

``` r
is_measure_annotations(x)
```

## Arguments

- x:

  Object to test.

## Value

`TRUE` if `x` inherits from `measure_annotations`, otherwise `FALSE`.

## Examples

``` r
is_measure_annotations(measure_annotations())
#> [1] TRUE
```
