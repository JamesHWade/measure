# Check a native measurement bundle for structural conformance

Validates a bundle directory produced by `measure` or by an externally
maintained parser in any language against the native `measure-record`,
`measure-nd`, or `measure-acquisition` profile specification. Every
detected violation is returned with the table, key, and rule involved.

## Usage

``` r
check_measure_bundle(
  path,
  profile = c("auto", "measure-record", "measure-nd", "measure-acquisition"),
  require_parser = FALSE,
  max_bytes = 100 * 1024^2
)

# S3 method for class 'measure_bundle_check'
print(x, ...)

# S3 method for class 'measure_bundle_check'
summary(object, ...)
```

## Arguments

- path:

  Directory path containing the native bundle to check.

- profile:

  Expected profile: `"auto"` (detect from `manifest.dcf`),
  `"measure-record"`, `"measure-nd"`, or `"measure-acquisition"`.

- require_parser:

  Logical. If `TRUE`, reports a `"missing_parser_declaration"` violation
  when the bundle does not carry a valid parser declaration sidecar.

- max_bytes:

  Positive whole-number cumulative byte limit across all bundle files
  read.

- x:

  A `measure_bundle_check` object to print.

- ...:

  Additional arguments; currently unused.

- object:

  A `measure_bundle_check` object to summarize.

## Value

An S3 list of class `measure_bundle_check` with components:

- `valid`: logical scalar (`TRUE` when `violations` has zero `"error"`
  rows).

- `path`: normalized bundle path (or original `path` if missing).

- `profile`: detected or requested profile name (`NA_character_` if
  undetermined).

- `profile_version`: declared version string (`NA_character_` if
  missing).

- `supported_versions`: character vector of versions supported for
  `profile`.

- `has_annotations`: logical scalar indicating whether valid annotations
  were present.

- `has_parser_declaration`: logical scalar indicating whether a valid
  parser declaration was present.

- `parser`: parsed
  [`measure_parser_declaration()`](https://jameshwade.github.io/measure/dev/reference/measure_parser_declaration.md)
  or `NULL`.

- `violations`: tibble with columns `severity`, `table`, `key`, `rule`,
  and `message`.

## Details

Passing `check_measure_bundle()` establishes **structural validity
only**. It verifies manifests, byte limits, SHA-256 payload digests,
column schemas, keys, foreign-key references, numeric encodings,
vocabulary annotations, and parser declarations. It does not establish
whether an external parser read the original instrument file accurately.

## See also

[`measure_parser_declaration()`](https://jameshwade.github.io/measure/dev/reference/measure_parser_declaration.md),
[`measure_bundle_checker_script()`](https://jameshwade.github.io/measure/dev/reference/measure_bundle_checker_script.md),
[`read_measure_record()`](https://jameshwade.github.io/measure/dev/reference/record-bundle.md),
[`read_measure_nd()`](https://jameshwade.github.io/measure/dev/reference/measure-nd-bundle.md),
[`read_measure_acquisition()`](https://jameshwade.github.io/measure/dev/reference/measure-acquisition-bundle.md)

## Examples

``` r
fixture <- system.file(
  "extdata",
  "conformance",
  "valid-scalar",
  package = "measure"
)
if (nzchar(fixture)) {
  check_measure_bundle(fixture, require_parser = TRUE)
}
#> <measure_bundle_check [PASS]>
#>   Path: /home/runner/work/_temp/Library/measure/extdata/conformance/valid-scalar
#>   Profile: measure-record v1
#>   Annotations: present
#>   Parser: reference-fixture-parser 1.0.0
#>   Violations: 0
```
