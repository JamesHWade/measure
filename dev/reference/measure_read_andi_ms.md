# Import an MS run from an ANDI-MS NetCDF-3 (`.cdf`) file

Read an ASTM E2077 / AIA ANDI-MS classic NetCDF-3 (`CDF\x01` or
`CDF\x02`) GC-MS or LC-MS run from a trusted local file without external
C or Bioconductor dependencies. Supply experimental identifiers
explicitly.

## Usage

``` r
measure_read_andi_ms(
  path,
  sample_id,
  injection_id,
  channel_id,
  stream_id,
  source_id,
  technique = NULL,
  max_bytes = 64 * 1024^2
)
```

## Arguments

- path:

  Path to a local ANDI-MS `.cdf` / `.CDF` NetCDF-3 file.

- sample_id, injection_id, channel_id, stream_id, source_id:

  Single nonblank character identifiers for the sample, injection,
  detector, stream, and source file.

- technique:

  Optional declared analytical technique for stream context metadata
  (for example, `"gc-ms"` or `"lc-ms"`). Leave `NULL` to keep technique
  undeclared rather than inferring it from ionization mode.

- max_bytes:

  Maximum input file size in bytes. Defaults to 64 MiB. The reader also
  enforces a ten-million-point ceiling.

## Value

A
[`measure_acquisition()`](https://jameshwade.github.io/measure/dev/reference/measure_acquisition.md)
with the SHA-256 of the input bytes, a
[`measure_parser()`](https://jameshwade.github.io/measure/dev/reference/measure_parser.md)
declaration, and (when non-empty stream context is declared) attached
[`measure_ms_metadata()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_metadata.md).
Source rows give one-based indices into the file's `mass_values` /
`intensity_values` arrays. Saturation stays unknown.

## Details

Supports classic NetCDF-3 (`CDF\x01`) and 64-bit-offset NetCDF-3
(`CDF\x02`) files conforming to the ASTM E2077 / AIA ANDI-MS schema
(`scan_acquisition_time`, `scan_index`, `point_count`, `mass_values`,
and `intensity_values`, with optional `actual_scan_number`). Both fixed
and unlimited (interleaved record) `point_number` layouts are supported,
along with `scale_factor` and `add_offset` attributes when declared.
NetCDF `_FillValue` (or the NetCDF-3 type default when undeclared) and
`missing_value` sentinels are detected on raw stored values before
scaling is applied; missing intensities are preserved as ordinary `NA`
(propagating as `"missing_intensity"` in
[`measure_ms_trace()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_trace.md)),
while missing m/z coordinates or scan metadata are rejected.

Per ASTM E2077, `scan_acquisition_time` is stored in seconds (`"s"`).
Intensity units are preserved verbatim from `intensity_values@units` (or
`NA_character_` if undeclared) rather than relabeled as `"counts"`.
Global attributes (`experiment_type`, `test_ionization_polarity`,
`test_scan_function`, `test_ionization_mode`, and instrument metadata)
are mapped explicitly without guessing missing fields.

NetCDF-4/HDF5 files, multi-dimensional vendor extensions, and `mzXML`
are outside this reader's scope; use an optional `Spectra`/`mzR`
adapter.

## References

ASTM E2077-00, Standard Specification for Analytical Data Interchange
Protocol for Mass Spectrometric Data.

## See also

[`measure_read_mzml()`](https://jameshwade.github.io/measure/dev/reference/measure_read_mzml.md),
[`measure_ms_trace()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_trace.md),
[`measure_retention_index()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_index.md),
[`measure_get_ms_metadata()`](https://jameshwade.github.io/measure/dev/reference/measure_get_ms_metadata.md)

## Examples

``` r
path <- system.file("extdata", "gcms-ei.cdf", package = "measure")
run <- measure_read_andi_ms(
  path,
  sample_id = "alkane-mix",
  injection_id = "inj-1",
  channel_id = "gcms",
  stream_id = "ei-1",
  source_id = "file-1",
  technique = "gc-ms"
)
measure_get_ms_metadata(run)
#> <measure_ms_metadata>
#>   Stream context rows: 1
#>   Precursor rows: 0
measure_ms_trace(run, "ei-1", "positive", 1L, c(90.5, 91.5))
#> # A tibble: 8 × 9
#>   scan_id scan_index source_scan_id retention_time value status  selected_points
#>   <chr>        <int> <chr>                   <dbl> <dbl> <chr>             <int>
#> 1 scan=1           1 scan=1                    110     0 empty_…               0
#> 2 scan=2           2 scan=2                    120     0 empty_…               0
#> 3 scan=3           3 scan=3                    150     0 empty_…               0
#> 4 scan=4           4 scan=4                    175   300 calcul…               1
#> 5 scan=5           5 scan=5                    180  1500 calcul…               1
#> 6 scan=6           6 scan=6                    185   320 calcul…               1
#> 7 scan=7           7 scan=7                    240     0 empty_…               0
#> 8 scan=8           8 scan=8                    260     0 empty_…               0
#> # ℹ 2 more variables: saturation_unknown <lgl>, .point_indices <list>
```
