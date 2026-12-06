# External parser declaration sidecar profile, version 1

This specification defines the optional parser declaration sidecar written by
externally maintained parsers targeting any `measure` native bundle profile
(`measure-record`, `measure-nd`, or `measure-acquisition`).

## Design decisions

1. **Separate sidecar table rather than extending `sources`**: Core `sources`
   uses a fixed v1 schema (`source_id`, `source_name`, `source_sha256`).
   Storing the parser declaration in a dedicated sidecar (`parser.csv`/`.tsv` +
   `parser-manifest.dcf`) keeps core v1 `manifest.dcf` and tables unchanged so
   older readers continue to work.
2. **External parser discovery stays out of `measure_packs()`**:
   `measure_packs()` tracks loaded R technique packs registered via `.onLoad()`.
   External parsers are frequently implemented in Python, Rust, C#, Julia, or
   vendor scripting environments; each bundle carries its own parser
   declaration directly so provenance travels with the data.
3. **Profile version negotiation**: Each parser declaration names its target
   `profile` (`measure-record`, `measure-nd`, `measure-acquisition`) and
   `profile_version` (currently `"1"`). `check_measure_bundle()` compares the
   bundle's declared `Version` against the supported versions for that profile
   and reports `unsupported_profile_version` when they do not match.

## Sidecar files

- `parser.csv` (or `parser.tsv`, matching the bundle `Delimiter`)
- `parser-manifest.dcf`

### Manifest (`parser-manifest.dcf`)

ASCII single-record DCF with exact fields:

| Field | Value |
| --- | --- |
| `Format` | `measure-parser-declaration` |
| `Version` | `1` |
| `Delimiter` | `csv` or `tsv` (must match primary `manifest.dcf`) |
| `Parser-Rows` | Positive integer row count |
| `Parser-Columns` | `3` |
| `Parser-SHA256` | 64 lowercase hex SHA-256 of `parser.<ext>` |

### Payload table (`parser.<ext>`)

Exact ordered columns: `field,key,value` (UTF-8, double-quoted, LF line
endings).

| `field` | Cardinality | `key` | `value` |
| --- | --- | --- | --- |
| `parser_name` | Required (1) | `""` | Non-blank parser name |
| `parser_version` | Required (1) | `""` | Non-blank parser version |
| `profile` | Required (1) | `""` | `measure-record`, `measure-nd`, or `measure-acquisition` |
| `profile_version` | Required (1) | `""` | Supported profile version (`1`) |
| `source_format` | Required (1) | `""` | Format name or label |
| `source_format_vocabulary` | Optional (0..1) | `""` | Registered vocabulary key (#231) |
| `source_format_term_id` | Optional (0..1) | `""` | Validated term identifier (#231) |
| `source_format_vocabulary_version` | Optional (0..1) | `""` | Checked vocabulary release (#231) |
| `source_format_label` | Optional (0..1) | `""` | Optional preferred label |
| `source_format_note` | Optional (0..1) | `""` | Optional clarifying term note |
| `instrument_family` | Optional (0..1) | `""` | Instrument or software family |
| `instrument_family_vocabulary` | Optional (0..1) | `""` | Registered vocabulary key (#231) |
| `instrument_family_term_id` | Optional (0..1) | `""` | Validated term identifier (#231) |
| `instrument_family_vocabulary_version` | Optional (0..1) | `""` | Checked vocabulary release (#231) |
| `instrument_family_label` | Optional (0..1) | `""` | Optional preferred label |
| `instrument_family_note` | Optional (0..1) | `""` | Optional clarifying term note |
| `declared_at` | Optional (0..1) | `""` | ISO-8601 UTC timestamp |
| `source_digest` | Optional (0..N) | `source_id` | 64-hex lowercase SHA-256 of source file |
| `omitted_field` | Optional (0..N) | `1`, `2`, ... | Source field not carried over |
| `assumption` | Optional (0..N) | `1`, `2`, ... | Value derived or assumed by parser |

When a `source_digest` row shares a `source_id` with a non-missing
`sources.source_sha256` entry in the bundle, both digests must match exactly.

## Conformance boundary

Passing `check_measure_bundle()` verifies structural validity only: manifests,
digests, schemas, keys, numeric encodings, vocabulary syntax, and parser
declaration completeness. It does **not** certify that the parser read the
instrument file accurately or scientifically.
