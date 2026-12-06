# Validate a vocabulary annotation table

Checks schema, controlled target types and elements, registered
vocabularies, vocabulary-specific identifier syntax, non-blank
provenance fields, uniqueness, and (when `target` is supplied)
referential integrity against the target record or acquisition.

## Usage

``` r
validate_measure_annotations(
  annotations,
  target = NULL,
  call = rlang::caller_env()
)
```

## Arguments

- annotations:

  A `measure_annotations` table or data frame with annotation columns.

- target:

  Optional `measure_record`, `measure_nd_tbl`, `measure_nd_list`,
  `measure_acquisition`, or `measure_results` to check target references
  against.

- call:

  Execution environment for error attribution.

## Value

A validated `measure_annotations` tibble.

## See also

[`measure_annotate()`](https://jameshwade.github.io/measure/dev/reference/measure_annotate.md),
[`measure_annotations()`](https://jameshwade.github.io/measure/dev/reference/measure_annotations.md)

## Examples

``` r
ann <- measure_annotations(tibble::tibble(
  target_type = "record",
  target_id = NA_character_,
  element = "technique",
  vocabulary = "chmo",
  term_id = "CHMO:0000630",
  vocabulary_version = "2024-06-01",
  label = "Fourier transform infrared spectroscopy",
  declared_by = "analyst",
  note = NA_character_
))
validate_measure_annotations(ann)
#> <measure_annotations [1 term]>
#> # A tibble: 1 × 9
#>   target_type target_id element   vocabulary term_id    vocabulary_version label
#>   <chr>       <chr>     <chr>     <chr>      <chr>      <chr>              <chr>
#> 1 record      NA        technique chmo       CHMO:0000… 2024-06-01         Four…
#> # ℹ 2 more variables: declared_by <chr>, note <chr>
```
