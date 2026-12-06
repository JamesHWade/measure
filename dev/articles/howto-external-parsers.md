# How-to: write an external parser for native measure bundles

Laboratories frequently maintain instrument parsers outside R—in Python,
Rust, C#, Julia, or vendor-specific scripts—for proprietary formats that
open tools cannot read. Rather than shipping every vendor reader inside
`measure`, this guide documents the native bundle profiles from a
**producer’s perspective** so any external parser can write a conforming
bundle, verify it with one command, and hand it directly to `measure`
workflows with full provenance.

> **Important scope boundary:** Passing
> [`check_measure_bundle()`](https://jameshwade.github.io/measure/dev/reference/check_measure_bundle.md)
> establishes **structural validity only**. It verifies manifests,
> SHA-256 payload digests, column headers, key integrity, numeric
> encodings, vocabulary syntax, and the parser declaration block. It
> says **nothing** about whether an external parser read or interpreted
> the underlying instrument file correctly. Scientific verification
> against independent reference exports remains the parser maintainer’s
> responsibility.

## Choose a native profile

`measure` defines three independent version-1 flat-file bundle profiles.
Every profile is a directory containing one ASCII `manifest.dcf` plus
fixed UTF-8 CSV or TSV tables with double-quoted fields and LF line
endings.

| Profile (`Format`) | Version | Use when producing | Fixed payload tables | Full specification |
|:---|:---|:---|:---|:---|
| `measure-record` | `1` | 1D curves (spectra, chromatograms, thermal traces) | `sources`, `samples`, `injections`, `channels`, `curves`, `points` | `inst/specs/measure-record-v1.md` |
| `measure-nd` | `1` | 2D–1024D coordinate/value arrays (EEM, LC-DAD, 2D NMR) | `members`, `axes`, `points` | `inst/specs/measure-nd-v1.md` |
| `measure-acquisition` | `1` | Linked scalar curves + ragged MS scans + 2D arrays | 12 tables (`samples`..`array_points`) | `inst/specs/measure-acquisition-v1.md` |

### Key writer rules across all profiles

1.  **Write UTF-8 CSV or TSV with exact ordered headers.** Quote fields
    with `"` (escaping internal quotes as `""`) and emit `\n` line
    endings.
2.  **Follow the missing-value contract.** In nullable text columns, an
    empty cell (`""`) means missing; literal `"NA"` remains text. In
    scalar `points`, missing `value` is blank (or `NA`); `location` must
    be finite and strictly monotonic with no `-0`. In nD and acquisition
    numeric tables, `NA`, `NaN`, `Inf`, `-Inf`, and `-0` are explicit
    tokens.
3.  **Emit explicit ordering keys.** `point_index` is contiguous `1..N`
    per curve, scan, or array; `row_index` (in acquisitions) is
    contiguous `1..N` per metadata table.
4.  **Never guess units or identities.** Keep instrument-declared
    `axis_unit` and `value_unit` verbatim; leave unknown units blank.
5.  **Write `manifest.dcf` last.** Compute lowercase 64-hex SHA-256
    hashes over the exact bytes of each payload file and publish
    `manifest.dcf` only after every payload file is in place.

## Add a parser declaration sidecar

Every external parser should write two sidecar files alongside the
bundle using the same delimiter (`csv` or `tsv`) as `manifest.dcf`:

- `parser.csv` (or `parser.tsv`) with exact header `field,key,value`
- `parser-manifest.dcf` with `Format: measure-parser-declaration`,
  `Version: 1`, `Delimiter`, `Parser-Rows`, `Parser-Columns: 3`, and
  `Parser-SHA256`

Required `field` rows: `parser_name`, `parser_version`, `profile`,
`profile_version`, and `source_format`. Optional rows record
`instrument_family`, vocabulary term identifiers (`*_vocabulary`,
`*_term_id`, `*_vocabulary_version` per
`inst/specs/measure-vocabularies-v1.md`), `source_digest` (keyed by
`source_id`), `omitted_field` (`key = 1, 2, ...`), and `assumption`
(`key = 1, 2, ...`). See `inst/specs/measure-parser-declaration-v1.md`
for the full table.

Because the parser declaration and vocabulary annotations live in
dedicated sidecars, core v1 `manifest.dcf` remains unchanged and older
readers stay compatible. External parser discovery stays out of
[`measure_packs()`](https://jameshwade.github.io/measure/dev/reference/measure_packs.md),
which is reserved for R technique packs loaded via `.onLoad()`.

### Profile version negotiation

Each profile checks `Version` in `manifest.dcf` (and `profile_version`
in `parser.<ext>`) against its supported versions (`"1"` today). When a
bundle targets an unsupported or future version,
[`check_measure_bundle()`](https://jameshwade.github.io/measure/dev/reference/check_measure_bundle.md)
fails with rule `unsupported_profile_version` naming both the declared
version and the supported set.

## Check conformance from R or the command line

`measure` ships minimal valid and deliberately invalid reference bundles
under `inst/extdata/conformance/` so external parser test suites can
compare against them directly.

``` r

library(measure)
#> Loading required package: recipes
#> Loading required package: dplyr
#> 
#> Attaching package: 'dplyr'
#> The following objects are masked from 'package:stats':
#> 
#>     filter, lag
#> The following objects are masked from 'package:base':
#> 
#>     intersect, setdiff, setequal, union
#> 
#> Attaching package: 'recipes'
#> The following object is masked from 'package:stats':
#> 
#>     step

conformance_root <- system.file(
  "extdata",
  "conformance",
  package = "measure",
  mustWork = TRUE
)

valid_scalar <- file.path(conformance_root, "valid-scalar")
chk <- check_measure_bundle(valid_scalar, require_parser = TRUE)
chk
#> <measure_bundle_check [PASS]>
#>   Path: /home/runner/work/_temp/Library/measure/extdata/conformance/valid-scalar
#>   Profile: measure-record v1
#>   Annotations: present
#>   Parser: reference-fixture-parser 1.0.0
#>   Violations: 0
summary(chk)
#> # A tibble: 1 × 8
#>   valid profile        profile_version has_annotations has_parser_declaration
#>   <lgl> <chr>          <chr>           <lgl>           <lgl>                 
#> 1 TRUE  measure-record 1               TRUE            TRUE                  
#> # ℹ 3 more variables: n_violations <int>, n_errors <int>, n_warnings <int>
```

Invalid bundles fail with machine-readable rule names identifying the
table and key involved:

``` r

bad_hash <- check_measure_bundle(file.path(conformance_root, "invalid-bad-hash"))
tidy(bad_hash)
#> # A tibble: 1 × 5
#>   severity table  key           rule                  message                   
#>   <chr>    <chr>  <chr>         <chr>                 <chr>                     
#> 1 error    Points Points-SHA256 payload_hash_mismatch SHA-256 mismatch for poin…

bad_version <- check_measure_bundle(
  file.path(conformance_root, "invalid-unsupported-version")
)
tidy(bad_version)
#> # A tibble: 1 × 5
#>   severity table        key     rule                        message             
#>   <chr>    <chr>        <chr>   <chr>                       <chr>               
#> 1 error    manifest.dcf Version unsupported_profile_version Declared Version '9…
```

From any non-R build or CI pipeline, invoke the installed command-line
checker with `Rscript`:

``` bash
SCRIPT=$(Rscript -e 'cat(measure::measure_bundle_checker_script())')
Rscript "$SCRIPT" path/to/bundle --require-parser --json
```

Exit code `0` means structurally conforming; `1` means one or more
conformance violations were detected; `2` means invalid CLI flags.

## Trace parser provenance into processed results

When a conforming bundle is read into R and processed through a
`recipes` workflow, pass `source_record` to
[`measure_results()`](https://jameshwade.github.io/measure/dev/reference/measure_results.md)
so the parser identity, version, source digests, omitted fields, and
assumptions are carried into the reported results and report sections:

``` r

rec <- read_measure_record(valid_scalar)
measure_parser(rec)
#> <measure_parser_declaration>
#>   Parser: reference-fixture-parser 1.0.0
#>   Profile: measure-record v1
#>   Source format: Reference LC CSV [local: local:reference-lc-csv]
#>   Instrument family: Reference LC System
#>   Source digests: 1
#>   Omitted fields: 1
#>   Assumptions: 1

baked <- tibble::tibble(
  sample_id = rec$samples$sample_id,
  signal = rec$curves$.measures
)
res <- measure_results(
  baked,
  measures = "signal",
  id_cols = "sample_id",
  source_record = rec
)
measure_parser(res)
#> <measure_parser_declaration>
#>   Parser: reference-fixture-parser 1.0.0
#>   Profile: measure-record v1
#>   Source format: Reference LC CSV [local: local:reference-lc-csv]
#>   Instrument family: Reference LC System
#>   Source digests: 1
#>   Omitted fields: 1
#>   Assumptions: 1
names(measure_report_sections(res))
#> [1] "Sample summary"    "Measurements"      "Parser provenance"
```
