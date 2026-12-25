# Read a raw Bruker 1D complex NMR FID into a `measure_record`

Imports a Bruker 1D acquisition directory (`acqus` + binary `fid`) into
a validated
[`measure_record()`](https://jameshwade.github.io/measure/dev/reference/measure_record.md)
with separate real (`<channel_id>-real`) and imaginary
(`<channel_id>-imag`) time-domain curves on the exact dwell-time axis in
seconds. Attaches a validated
[`measure_parser_declaration()`](https://jameshwade.github.io/measure/dev/reference/measure_parser_declaration.md)
recording parser version, Bruker format, source SHA-256 digests for both
`fid` and `acqus`, explicitly omitted vendor files, and binary decoding
assumptions.

## Usage

``` r
measure_read_bruker_fid(
  path,
  sample_id,
  injection_id,
  channel_id = "nmr-fid",
  source_id,
  curve_id = channel_id,
  max_bytes = 64 * 1024^2
)
```

## Arguments

- path:

  Path to a Bruker 1D experiment directory containing `acqus` and `fid`.

- sample_id, injection_id, source_id:

  Single, nonblank character identifiers for the sample, injection, and
  source base ID.

- channel_id:

  Base channel identifier prefix; real and imaginary curves are stored
  under `paste0(channel_id, "-real")` and `paste0(channel_id, "-imag")`.
  Defaults to `"nmr-fid"`.

- curve_id:

  Optional base curve identifier prefix; defaults to `channel_id`.

- max_bytes:

  Maximum binary `fid` file size in bytes. Defaults to 64 MiB.

## Value

A validated `measure_record` with an attached
[`measure_parser_declaration()`](https://jameshwade.github.io/measure/dev/reference/measure_parser_declaration.md)
(inspect via
[`measure_parser()`](https://jameshwade.github.io/measure/dev/reference/measure_parser.md)).

## Details

This reader intentionally targets Bruker 1D `fid` acquisitions only; 2D
`ser` files and non-Bruker formats (JEOL, Varian/Agilent) are rejected
explicitly rather than guessed.

## See also

[`measure_read_bruker_acqus()`](https://jameshwade.github.io/measure/dev/reference/measure_read_bruker_acqus.md),
[`measure_process_nmr_fid()`](https://jameshwade.github.io/measure/dev/reference/measure_process_nmr_fid.md),
[`measure_parser()`](https://jameshwade.github.io/measure/dev/reference/measure_parser.md)

## Examples

``` r
fid_dir <- system.file("extdata", "aspirin-bruker-1h", package = "measure")
rec <- measure_read_bruker_fid(
  fid_dir,
  sample_id = "aspirin",
  injection_id = "scan-01",
  channel_id = "1h-fid",
  source_id = "bruker-aspirin"
)
rec
#> <measure_record>
#>   Samples: 1
#>   Injections: 1
#>   Channels: 2
#>   Curves: 2
#>   Sources: 2
#>   Parser: measure-bruker-1d-fid 0.0.1.9004
measure_parser(rec)
#> <measure_parser_declaration>
#>   Parser: measure-bruker-1d-fid 0.0.1.9004
#>   Profile: measure-record v1
#>   Source format: Bruker 1D binary FID (acqus + fid)
#>   Instrument family: Bruker TopSpin / Avance
#>   Source digests: 2
#>   Omitted fields: 5
#>   Assumptions: 4
```
