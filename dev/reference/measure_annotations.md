# Retrieve or construct vocabulary annotations

When `x` is a supported measurement object (`measure_record`,
`measure_nd_tbl`, `measure_nd_list`, `measure_acquisition`, or
`measure_results`), returns its attached `measure_annotations` table (or
an empty typed `measure_annotations` tibble when unannotated). When `x`
is a data frame or `NULL`, constructs and validates a
`measure_annotations` tibble directly.

## Usage

``` r
measure_annotations(x = NULL)

# S3 method for class 'measure_annotations'
print(x, ...)
```

## Arguments

- x:

  A `measure_annotations` tibble to print.

- ...:

  Additional arguments forwarded to tibble printing.

## Value

A tibble with class `measure_annotations` and nine canonical character
columns: `target_type`, `target_id`, `element`, `vocabulary`, `term_id`,
`vocabulary_version`, `label`, `declared_by`, and `note`.

## See also

[`measure_annotate()`](https://jameshwade.github.io/measure/dev/reference/measure_annotate.md),
[`validate_measure_annotations()`](https://jameshwade.github.io/measure/dev/reference/validate_measure_annotations.md),
[`measure_term()`](https://jameshwade.github.io/measure/dev/reference/measure_term.md)

## Examples

``` r
record <- measure_record()
measure_annotations(record)
#> <measure_annotations [0 terms]>
#> # A tibble: 0 × 9
#> # ℹ 9 variables: target_type <chr>, target_id <chr>, element <chr>,
#> #   vocabulary <chr>, term_id <chr>, vocabulary_version <chr>, label <chr>,
#> #   declared_by <chr>, note <chr>
```
