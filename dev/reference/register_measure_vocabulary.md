# Register an analytical vocabulary

Registers a published analytical vocabulary for use in
[`measure_term()`](https://jameshwade.github.io/measure/dev/reference/measure_term.md)
and
[`measure_annotate()`](https://jameshwade.github.io/measure/dev/reference/measure_annotate.md).
Technique packs should call this from `.onLoad()` when introducing a
domain-specific controlled vocabulary. Registration is idempotent on
`vocabulary`.

## Usage

``` r
register_measure_vocabulary(
  vocabulary,
  name,
  license,
  default_version,
  id_pattern,
  owner = "pack",
  url = NA_character_,
  description = ""
)
```

## Arguments

- vocabulary:

  Short lowercase identifier (e.g., `"psi-ms"`, `"obi"`). Must match
  `^[a-z][a-z0-9-]*$`.

- name:

  Full human-readable vocabulary name.

- license:

  License or reuse terms for referencing identifiers.

- default_version:

  Default published release string used when a caller omits
  `vocabulary_version` in
  [`measure_term()`](https://jameshwade.github.io/measure/dev/reference/measure_term.md).

- id_pattern:

  Regular expression (Perl-compatible) that valid `term_id` values in
  this vocabulary must match.

- owner:

  Ownership scope, typically `"pack"` (or `"pack:<name>"`) or `"core"`.

- url:

  Optional reference URL for the published vocabulary.

- description:

  Optional short summary of the vocabulary scope.

## Value

`TRUE`, invisibly.

## See also

[`measure_vocabularies()`](https://jameshwade.github.io/measure/dev/reference/measure_vocabularies.md),
[`measure_term()`](https://jameshwade.github.io/measure/dev/reference/measure_term.md)

## Examples

``` r
measure_vocabularies()[, c("vocabulary", "license", "owner")]
#> # A tibble: 8 × 3
#>   vocabulary license                           owner
#>   <chr>      <chr>                             <chr>
#> 1 chmo       CC BY 4.0                         core 
#> 2 qudt       CC BY 4.0                         core 
#> 3 ucum       UCUM License                      core 
#> 4 afo        CC BY 4.0                         core 
#> 5 prov       W3C Software and Document License core 
#> 6 psi-ms     CC BY 4.0                         pack 
#> 7 nmrcv      CC BY 4.0                         pack 
#> 8 local      Local declaration                 core 
```
