# Native scalar measurement record profile, version 1

This profile stores one scalar `measure_record` (samples, injections, channels,
sources, and independent one-dimensional curves) as fixed UTF-8 flat files. Its
identifier is `Format: measure-record`, `Version: 1`.

The R interface is `write_measure_record(x, path, delim = c(",", "\t"))` and
`read_measure_record(path, max_bytes = 100 * 1024^2)`. Conformance can be
checked from R or the command line with `check_measure_bundle()`.

## Bundle files and manifest

A bundle is a single directory containing `manifest.dcf` and six fixed regular,
non-symlink CSV or TSV payload files:

| Prefix | CSV | TSV |
| --- | --- | --- |
| `Sources` | `sources.csv` | `sources.tsv` |
| `Samples` | `samples.csv` | `samples.tsv` |
| `Injections` | `injections.csv` | `injections.tsv` |
| `Channels` | `channels.csv` | `channels.tsv` |
| `Curves` | `curves.csv` | `curves.tsv` |
| `Points` | `points.csv` | `points.tsv` |

`manifest.dcf` is an ASCII single-record Debian Control File with exactly these
21 fields (in any order):

- `Format`: `measure-record`
- `Version`: `1`
- `Delimiter`: `csv` or `tsv`
- For each of `Sources`, `Samples`, `Injections`, `Channels`, `Curves`, and
  `Points`:
  - `{Prefix}-Rows`: non-negative canonical decimal integer row count
  - `{Prefix}-Columns`: exact fixed column count
  - `{Prefix}-SHA256`: 64 lowercase hexadecimal characters covering exact bytes

## Exact ordered table headers

```text
Sources:    source_id,source_name,source_sha256
Samples:    sample_id
Injections: injection_id,sample_id
Channels:   channel_id,channel_name
Curves:     curve_id,injection_id,channel_id,source_id,axis_name,axis_unit,value_name,value_unit
Points:     curve_id,point_index,location,value,source_row
```

## Text, key, ordering, unit, and missing-value rules

- **Encoding and quoting**: UTF-8 without NUL bytes; LF line endings; double-
  quoted fields with `""` escaping embedded quotes.
- **Missing text vs. literal `"NA"`**: An empty cell (`""`) in a nullable text
  column means missing (`NA_character_`). Literal `"NA"` remains the string
  `"NA"`. Required ID columns must never be empty or whitespace-only.
- **Keys and foreign keys**:
  - `sample_id`, `injection_id`, `channel_id`, `source_id`, and `curve_id` are
    unique within their tables.
  - `injections.sample_id` must exist in `samples.sample_id`.
  - `curves.injection_id` must exist in `injections.injection_id`.
  - `curves.channel_id` must exist in `channels.channel_id`.
  - Non-empty `curves.source_id` must exist in `sources.source_id`.
  - Each `(injection_id, channel_id)` pair may appear at most once in `curves`.
  - Non-empty `sources.source_sha256` must be 64 lowercase hexadecimal chars.
- **Points and ordering**:
  - Every `curves.curve_id` must have at least one row in `points`.
  - `point_index` is unique and contiguous `1..N` within each `curve_id` and
    defines point order regardless of physical row order.
  - `location` must be finite decimal doubles (no `NA`, `NaN`, `Inf`, or `-0`),
    strictly increasing or strictly decreasing within each curve.
  - `value` must be finite decimal doubles or missing (blank cell or `NA`).
  - `source_row` is an optional positive integer parsed-record ordinal unique
    within each curve (blank cell or `NA` when unknown).
- **Units**: `axis_name`, `axis_unit`, `value_name`, and `value_unit` are
  opaque declarations; readers never infer or convert units. For machine-
  readable vocabulary terms, attach an optional `annotations-manifest.dcf` +
  `annotations.<ext>` sidecar (`inst/specs/measure-vocabularies-v1.md`).
- **External parser declaration**: Producers maintained outside `measure`
  should write a `parser-manifest.dcf` + `parser.<ext>` sidecar
  (`inst/specs/measure-parser-declaration-v1.md`).
