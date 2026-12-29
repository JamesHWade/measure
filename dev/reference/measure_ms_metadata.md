# Create MS stream context and MS/MS precursor metadata

Construct a validated `measure_ms_metadata` object holding optional
stream-level acquisition context (such as ionization mode, detector time
offsets for paired DAD/MS runs, and instrument/method identifiers) and
scan-level MS/MS precursor metadata (precursor scan reference, selected
ion, isolation window offsets, activation method, and collision energy).

## Usage

``` r
measure_ms_metadata(stream_context = NULL, precursors = NULL)

# S3 method for class 'measure_ms_metadata'
print(x, ...)
```

## Arguments

- stream_context:

  Optional data frame with required column `stream_id` (unique) and
  optional columns `technique`, `ionization_mode`, `ionization_energy`,
  `ionization_energy_unit`, `mass_resolution_mode` (`"nominal"` or
  `"high_resolution"`), `detector_offset`, `detector_offset_unit`,
  `instrument_model`, `analyzer`, and `method_id`. `NULL` creates a
  typed empty table.

- precursors:

  Optional data frame with required column `scan_id` and optional
  columns `precursor_index` (defaults to `1L` within each scan when
  omitted and unique per scan), `precursor_scan_id`, `selected_ion_mz`,
  `selected_ion_intensity`, `selected_ion_charge`,
  `isolation_target_mz`, `isolation_lower_offset`,
  `isolation_upper_offset`, `activation_method`, `collision_energy`, and
  `collision_energy_unit`. `NULL` creates a typed empty table.

- x:

  A `measure_ms_metadata` object.

- ...:

  Additional arguments; currently unused.

## Value

An S3 list of class `measure_ms_metadata` with components
`stream_context` and `precursors`.

## Details

Attach the metadata to a
[`measure_acquisition()`](https://jameshwade.github.io/measure/dev/reference/measure_acquisition.md)
with
[`measure_set_ms_metadata()`](https://jameshwade.github.io/measure/dev/reference/measure_get_ms_metadata.md)
and inspect it with
[`measure_get_ms_metadata()`](https://jameshwade.github.io/measure/dev/reference/measure_get_ms_metadata.md).
When saved with
[`write_measure_acquisition()`](https://jameshwade.github.io/measure/dev/reference/measure-acquisition-bundle.md),
non-empty metadata is stored in an optional `measure-ms-metadata` v1
sidecar, leaving the twelve core v1 tables unchanged.

Nothing is inferred: omitted fields stay typed missing values. Physical
quantities with units (`ionization_energy`, `detector_offset`, and
`collision_energy`) require a nonblank matching unit column whenever a
numeric value is supplied. Unknown columns and duplicate keys are
rejected.

`stream_context$stream_id` may refer to either an `"ms"` stream or an
`"nd"` stream (for example, to record a declared detector delay between
a paired DAD array stream and an MS stream). `precursors$scan_id` must
refer to a scan in the acquisition when attached; `precursor_scan_id` is
opaque text and need not appear in `scans$scan_id` so windowed MS2
subsets retain their parent reference.

## See also

[`measure_acquisition()`](https://jameshwade.github.io/measure/dev/reference/measure_acquisition.md),
[`measure_get_ms_metadata()`](https://jameshwade.github.io/measure/dev/reference/measure_get_ms_metadata.md),
[`measure_set_ms_metadata()`](https://jameshwade.github.io/measure/dev/reference/measure_get_ms_metadata.md)

## Examples

``` r
meta <- measure_ms_metadata(
  stream_context = tibble::tibble(
    stream_id = c("dad", "ms1"),
    technique = c("lc-dad", "lc-ms"),
    ionization_mode = c(NA_character_, "esi"),
    detector_offset = c(0, 0.08),
    detector_offset_unit = c("min", "min")
  ),
  precursors = tibble::tibble(
    scan_id = "scan=2",
    precursor_index = 1L,
    precursor_scan_id = "scan=1",
    selected_ion_mz = 415.211,
    selected_ion_charge = 1L,
    isolation_target_mz = 415.2,
    isolation_lower_offset = 0.5,
    isolation_upper_offset = 0.5,
    activation_method = "CID",
    collision_energy = 20,
    collision_energy_unit = "eV"
  )
)
meta
#> <measure_ms_metadata>
#>   Stream context rows: 2
#>   Precursor rows: 1
```
