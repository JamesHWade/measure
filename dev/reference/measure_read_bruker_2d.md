# Read a processed Bruker 2D NMR plane into `measure_acquisition` and `measure_nd_tbl`

Imports a Bruker processed 2D real spectrum (`acqus`, `acqu2s`, `procs`,
`proc2s`, and `2rr` or `2rr.gz`), un-tiles `XDIM` submatrices, scales by
`2^NC_proc`, builds canonical descending `F2` (direct) and `F1`
(indirect) chemical-shift axes in ppm, attaches a validated
[`measure_parser_declaration()`](https://jameshwade.github.io/measure/dev/reference/measure_parser_declaration.md)
(`#232`), and wraps the 2D `measure_nd_tbl` plane and linked 1D skyline
projections inside a validated
[`measure_acquisition()`](https://jameshwade.github.io/measure/dev/reference/measure_acquisition.md)
(`#162`).

## Usage

``` r
measure_read_bruker_2d(
  path,
  sample_id,
  injection_id,
  source_id,
  experiment = c("HSQC", "COSY", "HMBC", "NOESY"),
  sign_convention = c("auto", "unsigned", "phase_sensitive", "edited_ch_pos_ch2_neg",
    "edited_ch_neg_ch2_pos"),
  channel_id = NULL,
  max_bytes = 64 * 1024^2
)

# S3 method for class 'measure_nmr_2d'
print(x, ...)
```

## Arguments

- path:

  Path to a Bruker 2D experiment directory (either flat containing
  `acqus`, `acqu2s`, `procs`, `proc2s`, and `2rr`/`2rr.gz`, or standard
  Bruker `<exp>/pdata/1/` layout).

- sample_id, injection_id, source_id:

  Single nonblank character IDs for the sample, injection, and source
  base ID.

- experiment:

  Routine 2D NMR experiment kind: `"HSQC"`, `"COSY"`, `"HMBC"`, or
  `"NOESY"`.

- sign_convention:

  Explicit sign convention (see
  [`measure_nmr_2d_spec()`](https://jameshwade.github.io/measure/dev/reference/measure_nmr_2d_spec.md)).
  When `"auto"`, assigns `"phase_sensitive"` if the plane contains
  negative intensities and `"unsigned"` otherwise; multiplicity-edited
  HSQC sign polarity (`"edited_ch_pos_ch2_neg"` or
  `"edited_ch_neg_ch2_pos"`) is never inferred from peak amplitude and
  must be declared explicitly.

- channel_id:

  Base channel identifier for the 2D stream. Defaults to
  `tolower(experiment)`.

- max_bytes:

  Maximum binary file size in bytes. Defaults to 64 MiB.

- x:

  A `measure_nmr_2d` object.

- ...:

  Unused.

## Value

An S3 list of class `measure_nmr_2d` containing:

- `acquisition`: validated
  [`measure_acquisition()`](https://jameshwade.github.io/measure/dev/reference/measure_acquisition.md)
  carrying the 2D
  [`new_measure_nd_tbl()`](https://jameshwade.github.io/measure/dev/reference/new_measure_nd_tbl.md)
  array (`location_1 = F2`, `location_2 = F1`), linked 1D skyline
  projection curves in `acquisition$record$curves`, SHA-256 source
  digests, and attached
  [`measure_parser_declaration()`](https://jameshwade.github.io/measure/dev/reference/measure_parser_declaration.md).

- `spec`: validated
  [`measure_nmr_2d_spec()`](https://jameshwade.github.io/measure/dev/reference/measure_nmr_2d_spec.md).

- `f2_ppm`, `f1_ppm`: numeric chemical-shift vectors in ppm
  (descending).

- `matrix`: numeric `length(f1_ppm) x length(f2_ppm)` intensity matrix.

- `projections`: named list with `f2` and `f1`
  [`new_measure_tbl()`](https://jameshwade.github.io/measure/dev/reference/new_measure_tbl.md)
  skyline projections.

- `digests`: named character vector of SHA-256 digests (including
  uncompressed `2rr_uncompressed` when read from `.gz`).

## See also

[`measure_nmr_2d_spec()`](https://jameshwade.github.io/measure/dev/reference/measure_nmr_2d_spec.md),
[`measure_nmr_2d_slice()`](https://jameshwade.github.io/measure/dev/reference/measure_nmr_2d_slice.md),
[`measure_nmr_2d_projections()`](https://jameshwade.github.io/measure/dev/reference/measure_nmr_2d_projections.md),
[`measure_nmr_2d_peaks()`](https://jameshwade.github.io/measure/dev/reference/measure_nmr_2d_peaks.md)

## Examples

``` r
hsqc_dir <- system.file("extdata", "ibuprofen-bruker-hsqc", package = "measure")
pl <- measure_read_bruker_2d(
  hsqc_dir,
  sample_id = "ibuprofen-cdcl3",
  injection_id = "exp-04",
  source_id = "bruker-ibuprofen-hsqc",
  experiment = "HSQC",
  sign_convention = "edited_ch_neg_ch2_pos"
)
pl
#> <measure_nmr_2d>
#>   Experiment: HSQC (edited_ch_neg_ch2_pos) | Solvent: CDCl3 | Grid: 512 (F1) x 512 (F2)
#>   F2 (1H): 9.507 to -0.487 ppm | F1 (13C): 152.83 to -12.52 ppm
#>   Intensity range: -4.67e+07 to 1.79e+07
```
