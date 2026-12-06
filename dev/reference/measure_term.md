# Construct a validated vocabulary term

Creates a `measure_term` referencing an identifier from a registered
analytical vocabulary (see
[`measure_vocabularies()`](https://jameshwade.github.io/measure/dev/reference/measure_vocabularies.md)).
Unknown vocabularies and malformed identifiers are rejected immediately.
When no published term fits accurately, use `vocabulary = "local"` with
a `local:<slug>` identifier rather than an approximate published match.

## Usage

``` r
measure_term(
  vocabulary,
  term_id,
  vocabulary_version = NULL,
  label = NULL,
  note = NULL
)

# S3 method for class 'measure_term'
print(x, ...)
```

## Arguments

- vocabulary:

  Registered vocabulary key (e.g., `"chmo"`, `"qudt"`, `"ucum"`,
  `"afo"`, `"prov"`, `"psi-ms"`, `"nmrcv"`, or `"local"`).

- term_id:

  Machine-readable identifier in `vocabulary` (e.g., `"CHMO:0000630"`,
  `"quantitykind:Wavenumber"`, `"cm-1"`).

- vocabulary_version:

  Published release or version string for `vocabulary`. Defaults to the
  registry's `default_version` for that vocabulary when `NULL`.

- label:

  Optional human-readable label for the term.

- note:

  Optional clarifying note (for example, explaining why a `local` term
  was chosen).

- x:

  A `measure_term` to print.

- ...:

  Additional arguments; currently unused.

## Value

An S3 list of class `measure_term` containing `vocabulary`, `term_id`,
`vocabulary_version`, `label`, and `note`.

## See also

[`measure_vocabularies()`](https://jameshwade.github.io/measure/dev/reference/measure_vocabularies.md),
[`measure_annotate()`](https://jameshwade.github.io/measure/dev/reference/measure_annotate.md),
[`is_measure_term()`](https://jameshwade.github.io/measure/dev/reference/is_measure_term.md)

## Examples

``` r
measure_term(
  vocabulary = "chmo",
  term_id = "CHMO:0000630",
  label = "Fourier transform infrared spectroscopy"
)
#> <measure_term> [chmo@2024-06-01] CHMO:0000630 (Fourier transform infrared spectroscopy)

measure_term(
  vocabulary = "local",
  term_id = "local:endpoint-baseline-band-area",
  label = "Absorbance area above straight endpoint baseline",
  note = "No published term fixes this endpoint-line baseline convention."
)
#> <measure_term> [local@local] local:endpoint-baseline-band-area (Absorbance area above straight endpoint baseline)
```
