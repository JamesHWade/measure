# List supported analytical vocabularies

Returns the registry of published analytical vocabularies (plus the
explicit `"local"` fallback namespace) that can be used to annotate
measurement records and results.

## Usage

``` r
measure_vocabularies()
```

## Value

A tibble with columns `vocabulary`, `name`, `license`,
`default_version`, `id_pattern`, `owner`, `url`, and `description`.

## Details

Core `measure` owns technique-neutral vocabularies (`chmo`, `qudt`,
`ucum`, `afo`, `prov`, and `local`). Technique-specific vocabularies
(`psi-ms`, `nmrcv`, and any vocabularies registered via
[`register_measure_vocabulary()`](https://jameshwade.github.io/measure/dev/reference/register_measure_vocabulary.md))
are owned by technique packs and domain importers.

## See also

[`register_measure_vocabulary()`](https://jameshwade.github.io/measure/dev/reference/register_measure_vocabulary.md),
[`measure_term()`](https://jameshwade.github.io/measure/dev/reference/measure_term.md),
[`measure_annotate()`](https://jameshwade.github.io/measure/dev/reference/measure_annotate.md)

## Examples

``` r
measure_vocabularies()
#> # A tibble: 8 × 8
#>   vocabulary name     license default_version id_pattern owner url   description
#>   <chr>      <chr>    <chr>   <chr>           <chr>      <chr> <chr> <chr>      
#> 1 chmo       Chemica… CC BY … 2024-06-01      "\\ACHMO:… core  http… Analytical…
#> 2 qudt       QUDT Qu… CC BY … 2.1.40          "\\A(quan… core  http… Physical q…
#> 3 ucum       Unified… UCUM L… 2.1             "\\A[!-~]… core  http… Case-sensi…
#> 4 afo        Allotro… CC BY … 2024-09         "\\AAF[EO… core  http… Analytical…
#> 5 prov       W3C PRO… W3C So… 2013-04-30      "\\Aprov:… core  http… Processing…
#> 6 psi-ms     HUPO PS… CC BY … 4.1.150         "\\AMS:[0… pack  http… Mass spect…
#> 7 nmrcv      nmrCV N… CC BY … 1.1.0           "\\ANMR:[… pack  http… NMR spectr…
#> 8 local      Explici… Local … local           "\\Alocal… core  NA    Explicit l…
```
