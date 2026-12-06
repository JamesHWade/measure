# Annotate a measurement object with published vocabulary terms

Attaches declared vocabulary annotations to a `measure_record`,
`measure_nd_tbl`, `measure_nd_list`, `measure_acquisition`, or
`measure_results` object without modifying its measurements or inferring
undeclared semantics.

## Usage

``` r
measure_annotate(
  x,
  annotations = NULL,
  target_type = NULL,
  target_id = NULL,
  element = NULL,
  term = NULL,
  vocabulary = NULL,
  term_id = NULL,
  vocabulary_version = NULL,
  label = NULL,
  declared_by = "analyst",
  note = NULL,
  replace = FALSE
)
```

## Arguments

- x:

  A `measure_record`, `measure_nd_tbl`, `measure_nd_list`,
  `measure_acquisition`, or `measure_results` object.

- annotations:

  Optional data frame or `measure_annotations` table of annotation rows
  to attach. Cannot be combined with single-term arguments.

- target_type:

  Element kind being annotated: one of `"record"`, `"sample"`,
  `"injection"`, `"channel"`, `"curve"`, `"axis"`, `"value"`,
  `"source"`, `"stream"`, `"scan"`, `"array"`, `"result"`, or
  `"processing"`.

- target_id:

  Identifier of the annotated element. May be `NULL` or `NA_character_`
  for whole-object targets (`"record"`, `"result"`, `"processing"`).

- element:

  Semantic role of the annotation: one of `"technique"`,
  `"quantity_kind"`, `"unit"`, `"sample_role"`, `"axis_quantity_kind"`,
  `"axis_unit"`, `"value_quantity_kind"`, `"value_unit"`,
  `"scan_property"`, `"processing_step"`, `"source_format"`,
  `"instrument_family"`, or `"custom"`.

- term:

  Optional
  [`measure_term()`](https://jameshwade.github.io/measure/dev/reference/measure_term.md)
  object.

- vocabulary:

  Registered vocabulary name (used when `term` is `NULL`).

- term_id:

  Machine-readable term identifier (used when `term` is `NULL`).

- vocabulary_version:

  Published vocabulary version (defaults to the registered default
  version when `NULL`).

- label:

  Optional human-readable label.

- declared_by:

  Non-blank string recording who declared the term (e.g., `"analyst"`,
  `"importer:measure_read_jcamp"`, `"pack:measure.sec"`).

- note:

  Optional clarifying note.

- replace:

  If `FALSE` (default), appends to existing annotations on `x`. If
  `TRUE`, replaces existing annotations.

## Value

`x` with validated annotations attached (or with the annotation
attribute removed when `replace = TRUE` and zero rows remain).

## Details

You can supply either a full data frame via `annotations`, or a single
declaration via `target_type`, `element`, and either
`term = measure_term(...)` or `vocabulary` + `term_id`. By default, new
annotations are appended to any existing annotations; set
`replace = TRUE` to replace them.

## See also

[`measure_annotations()`](https://jameshwade.github.io/measure/dev/reference/measure_annotations.md),
[`measure_term()`](https://jameshwade.github.io/measure/dev/reference/measure_term.md),
[`measure_vocabularies()`](https://jameshwade.github.io/measure/dev/reference/measure_vocabularies.md)

## Examples

``` r
rec <- measure_record(
  samples = tibble::tibble(sample_id = "s1"),
  injections = tibble::tibble(injection_id = "inj1", sample_id = "s1"),
  channels = tibble::tibble(channel_id = "ir", channel_name = "FTIR"),
  curves = tibble::tibble(
    curve_id = "c1",
    injection_id = "inj1",
    channel_id = "ir",
    axis_name = "wavenumber",
    axis_unit = "1/cm",
    value_name = "absorbance",
    value_unit = "AU",
    .measures = list(new_measure_tbl(c(1700, 1750), c(0.1, 0.5)))
  )
)
rec <- measure_annotate(
  rec,
  target_type = "record",
  element = "technique",
  term = measure_term("chmo", "CHMO:0000630", label = "FTIR spectroscopy"),
  declared_by = "analyst"
)
measure_annotations(rec)
#> <measure_annotations [1 term]>
#> # A tibble: 1 × 9
#>   target_type target_id element   vocabulary term_id    vocabulary_version label
#>   <chr>       <chr>     <chr>     <chr>      <chr>      <chr>              <chr>
#> 1 record      NA        technique chmo       CHMO:0000… 2024-06-01         FTIR…
#> # ℹ 2 more variables: declared_by <chr>, note <chr>
```
