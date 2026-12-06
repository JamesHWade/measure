# Locate the command-line bundle conformance script

Returns the path to the installed `check-measure-bundle.R` script that
runs
[`check_measure_bundle()`](https://jameshwade.github.io/measure/dev/reference/check_measure_bundle.md)
from the command line (`Rscript`).

## Usage

``` r
measure_bundle_checker_script()
```

## Value

Single character file path to `inst/scripts/check-measure-bundle.R`.

## See also

[`check_measure_bundle()`](https://jameshwade.github.io/measure/dev/reference/check_measure_bundle.md)

## Examples

``` r
measure_bundle_checker_script()
#> [1] "/home/runner/work/_temp/Library/measure/scripts/check-measure-bundle.R"
```
