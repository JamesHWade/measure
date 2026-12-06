# Declare an external parser for a native measurement bundle

Creates a validated `measure_parser_declaration` recording which parser
produced a native measurement bundle, which source format and instrument
or software family it read, the SHA-256 digests of the input source
files, and any source fields omitted or values derived/assumed during
conversion.

## Usage

``` r
measure_parser_declaration(
  parser_name,
  parser_version,
  source_format,
  instrument_family = NULL,
  profile = c("measure-record", "measure-nd", "measure-acquisition"),
  profile_version = "1",
  source_digests = NULL,
  omitted_fields = character(),
  assumptions = character(),
  declared_at = NULL
)

# S3 method for class 'measure_parser_declaration'
print(x, ...)
```

## Arguments

- parser_name:

  Non-blank name of the parser (e.g., `"lab-ftir-parser"`).

- parser_version:

  Non-blank version string (e.g., `"1.4.2"`).

- source_format:

  Source file format description as a single non-blank string or a
  [`measure_term()`](https://jameshwade.github.io/measure/dev/reference/measure_term.md).

- instrument_family:

  Optional instrument or vendor software family as a single non-blank
  string, a
  [`measure_term()`](https://jameshwade.github.io/measure/dev/reference/measure_term.md),
  or `NULL`.

- profile:

  Target native bundle profile: `"measure-record"`, `"measure-nd"`, or
  `"measure-acquisition"`.

- profile_version:

  Target profile version string (currently `"1"`).

- source_digests:

  Optional source file SHA-256 digests as either a named character
  vector (`c(source_id = "<64-hex>")`) or a two-column data frame with
  `source_id` and `source_sha256`.

- omitted_fields:

  Optional character vector naming source fields not carried over into
  the bundle.

- assumptions:

  Optional character vector describing values derived or assumed by the
  parser.

- declared_at:

  Optional non-blank timestamp string (e.g., ISO-8601 UTC).

- x:

  A `measure_parser_declaration` to print.

- ...:

  Additional arguments; currently unused.

## Value

An S3 list of class `measure_parser_declaration`.

## Details

`source_format` and `instrument_family` accept either non-blank UTF-8
free text or a validated
[`measure_term()`](https://jameshwade.github.io/measure/dev/reference/measure_term.md)
from a registered analytical vocabulary. Passing a structural
conformance check establishes bundle validity only; it does not certify
that the parser interpreted the instrument file correctly.

## See also

[`measure_parser()`](https://jameshwade.github.io/measure/dev/reference/measure_parser.md),
[`measure_set_parser()`](https://jameshwade.github.io/measure/dev/reference/measure_parser.md),
[`check_measure_bundle()`](https://jameshwade.github.io/measure/dev/reference/check_measure_bundle.md)

## Examples

``` r
decl <- measure_parser_declaration(
  parser_name = "lab-jcamp-exporter",
  parser_version = "0.2.0",
  source_format = measure_term(
    "local",
    "local:vendor-ir-export",
    label = "Vendor IR ASCII export"
  ),
  instrument_family = "Spectrometer Family X",
  profile = "measure-record",
  source_digests = c(
    "file-01" = paste(rep("a", 64), collapse = "")
  ),
  omitted_fields = c("instrument_serial", "operator_initials"),
  assumptions = c("Converted %T to fractional transmittance by dividing by 100")
)
decl
#> <measure_parser_declaration>
#>   Parser: lab-jcamp-exporter 0.2.0
#>   Profile: measure-record v1
#>   Source format: Vendor IR ASCII export [local: local:vendor-ir-export]
#>   Instrument family: Spectrometer Family X
#>   Source digests: 1
#>   Omitted fields: 2
#>   Assumptions: 1
```
