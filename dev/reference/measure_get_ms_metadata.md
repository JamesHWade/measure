# Retrieve or attach MS metadata on an acquisition

`measure_get_ms_metadata()` returns the validated
[`measure_ms_metadata()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_metadata.md)
attached to a
[`measure_acquisition()`](https://jameshwade.github.io/measure/dev/reference/measure_acquisition.md),
or `NULL` when none is attached. `measure_set_ms_metadata()` validates
`metadata` against `x` and attaches it (or removes it when `metadata` is
`NULL` or empty).

## Usage

``` r
measure_get_ms_metadata(x)

measure_set_ms_metadata(x, metadata)
```

## Arguments

- x:

  A
  [`measure_acquisition()`](https://jameshwade.github.io/measure/dev/reference/measure_acquisition.md).

- metadata:

  A
  [`measure_ms_metadata()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_metadata.md)
  object, or `NULL` to clear attached MS metadata.

## Value

`measure_get_ms_metadata()` returns a `measure_ms_metadata` object or
`NULL`. `measure_set_ms_metadata()` returns the updated
`measure_acquisition`.

## See also

[`measure_ms_metadata()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_metadata.md),
[`measure_acquisition()`](https://jameshwade.github.io/measure/dev/reference/measure_acquisition.md)

## Examples

``` r
rec <- measure_record(
  samples = tibble::tibble(sample_id = "s1"),
  injections = tibble::tibble(injection_id = "inj1", sample_id = "s1"),
  channels = tibble::tibble(channel_id = "ms")
)
acq <- measure_acquisition(
  rec,
  streams = tibble::tibble(
    stream_id = "ms1", injection_id = "inj1", channel_id = "ms",
    kind = "ms", time_unit = "s", mz_unit = "m/z"
  ),
  scans = tibble::tibble(
    scan_id = "scan=1", stream_id = "ms1", scan_index = 1L,
    scan_status = "acquired", retention_time = 10,
    polarity = "positive", ms_level = 1L, spectrum_type = "centroid",
    .measures = list(new_measure_tbl(100, 50))
  )
)
meta <- measure_ms_metadata(
  stream_context = tibble::tibble(
    stream_id = "ms1",
    technique = "gc-ms",
    ionization_mode = "ei",
    ionization_energy = 70,
    ionization_energy_unit = "eV",
    mass_resolution_mode = "nominal"
  )
)
acq <- measure_set_ms_metadata(acq, meta)
measure_get_ms_metadata(acq)
#> <measure_ms_metadata>
#>   Stream context rows: 1
#>   Precursor rows: 0
```
