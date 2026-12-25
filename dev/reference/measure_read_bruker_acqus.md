# Read a Bruker 1D acquisition parameter file (`acqus`)

Parses a Bruker TopSpin/XWIN-NMR `acqus` JCAMP-DX parameter file and
returns typed 1D acquisition parameters (observe nucleus, spectrometer
frequencies, spectral width, dwell time, digital-filter parameters,
solvent, pulse sequence, receiver gain, and byte/word encoding) together
with the file SHA-256 digest and raw key-value table.

## Usage

``` r
measure_read_bruker_acqus(path, max_bytes = 4 * 1024^2)

# S3 method for class 'measure_bruker_acqus'
print(x, ...)
```

## Arguments

- path:

  Path to a Bruker `acqus` file or to an experiment directory containing
  `acqus`.

- max_bytes:

  Maximum input size in bytes. Defaults to 4 MiB.

- x:

  A `measure_bruker_acqus` object.

- ...:

  Unused.

## Value

A named list of class `measure_bruker_acqus` containing typed scalar
acquisition fields (`nucleus`, `solvent`, `pulprog`, `sfo1_mhz`,
`bf1_mhz`, `o1_hz`, `sw_ppm`, `sw_hz`, `td`, `n_complex`, `dwell_s`,
`decim`, `dspfvs`, `grpdly`, `bytorda`, `dtypa`, `ns`, `rg`, `te_k`,
`title`, `acqus_sha256`, `acqus_path`, and `raw_params`).

## See also

[`measure_read_bruker_fid()`](https://jameshwade.github.io/measure/dev/reference/measure_read_bruker_fid.md),
[`measure_process_nmr_fid()`](https://jameshwade.github.io/measure/dev/reference/measure_process_nmr_fid.md)

## Examples

``` r
fid_dir <- system.file("extdata", "aspirin-bruker-1h", package = "measure")
acqus <- measure_read_bruker_acqus(fid_dir)
acqus$nucleus
#> [1] "1H"
acqus$sfo1_mhz
#> [1] 300.1323
```
