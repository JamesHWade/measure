# List files that a folder import skipped

List files that a folder import skipped

## Usage

``` r
measure_import_problems(x)
```

## Arguments

- x:

  A record from
  [`measure_read_folder()`](https://jameshwade.github.io/measure/dev/reference/measure_read_folder.md).

## Value

A tibble with the `file` and the `reason` for each skipped file.

## Examples

``` r
folder <- tempfile("runs-")
dir.create(folder)
writeLines(c("time,ri", "10,0.1", "11,0.9"), file.path(folder, "good.csv"))
writeLines("no numbers here", file.path(folder, "notes.csv"))
runs <- suppressWarnings(
  measure_read_folder(folder, reader = measure_read_delim)
)
measure_import_problems(runs)
#> # A tibble: 1 × 2
#>   file      reason                                                              
#>   <chr>     <chr>                                                               
#> 1 notes.csv "\u001b[1m\u001b[22mNo rows of numbers were found in the selected c…
```
