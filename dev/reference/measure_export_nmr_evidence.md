# Export a digest-pinned NMR evidence bundle for `measure-service`

Serializes measured 1D NMR spectra (from
[`measure_process_nmr_fid()`](https://jameshwade.github.io/measure/dev/reference/measure_process_nmr_fid.md)
or `measure_tbl`) and/or measured 2D NMR planes (from
[`measure_read_bruker_2d()`](https://jameshwade.github.io/measure/dev/reference/measure_read_bruker_2d.md))
into a versioned `measure-nmr-evidence/1` JSON handoff bundle whose
payloads map directly to `measure-service` MCP registration requests
(`measurement_nmr_register_1d_spectrum` and
`measurement_nmr_register_2d_plane`), preserving `specimen_id`,
`solvent`, `source_sha256`, `decision_sha256`, `parser_declaration`, and
2D sign conventions without manual transcription.

## Usage

``` r
measure_export_nmr_evidence(
  specimen_id,
  spectrum_1h = NULL,
  spectrum_13c = NULL,
  planes_2d = NULL,
  solvent = NULL,
  frequency_1h_mhz = NULL,
  frequency_13c_mhz = NULL,
  aliquot_id = NULL,
  material_label = NULL,
  excluded_1h_intervals = NULL,
  excluded_13c_intervals = NULL,
  peaks_2d_threshold = 0.05,
  downsample_max_points = 32768L,
  path = NULL
)

# S3 method for class 'measure_nmr_evidence_bundle'
print(x, ...)
```

## Arguments

- specimen_id:

  Non-empty character scalar identifying the physical specimen (enforced
  across every linked 1D and 2D artifact).

- spectrum_1h:

  Optional
  [`measure_process_nmr_fid()`](https://jameshwade.github.io/measure/dev/reference/measure_process_nmr_fid.md)
  result or `measure_tbl` for 1D 1H NMR.

- spectrum_13c:

  Optional
  [`measure_process_nmr_fid()`](https://jameshwade.github.io/measure/dev/reference/measure_process_nmr_fid.md)
  result or `measure_tbl` for 1D 13C NMR.

- planes_2d:

  Optional `measure_nmr_2d` object (from
  [`measure_read_bruker_2d()`](https://jameshwade.github.io/measure/dev/reference/measure_read_bruker_2d.md))
  or list of `measure_nmr_2d` objects.

- solvent:

  Optional solvent override (e.g., `"CDCl3"`, `"DMSO-d6"`). Defaults to
  the solvent parsed from the Bruker `acqus` / 2D metadata.

- frequency_1h_mhz, frequency_13c_mhz:

  Optional spectrometer frequencies in MHz for `spectrum_1h` and
  `spectrum_13c`. Defaults to `acqus$sfo1_mhz` for
  [`measure_process_nmr_fid()`](https://jameshwade.github.io/measure/dev/reference/measure_process_nmr_fid.md)
  results; required when supplying a bare `measure_tbl` or data frame
  without acquisition metadata.

- aliquot_id:

  Optional aliquot identifier recorded on 2D planes.

- material_label:

  Optional descriptive label (never substitutes for `specimen_id`
  pairing).

- excluded_1h_intervals, excluded_13c_intervals:

  Optional list or data frame of excluded solvent intervals (`lo_ppm`,
  `hi_ppm`, `label`).

- peaks_2d_threshold:

  Relative peak-picking threshold in the open interval `(0, 1)` passed
  to
  [`measure_nmr_2d_peaks()`](https://jameshwade.github.io/measure/dev/reference/measure_nmr_2d_peaks.md)
  when exporting 2D planes. Defaults to `0.05`.

- downsample_max_points:

  Maximum points per exported 1D spectrum (defaults to `32768L`,
  matching `measure-service` bounded MCP limits).

- path:

  Optional file path to write the JSON bundle.

- x:

  A `measure_nmr_evidence_bundle` object.

- ...:

  Unused.

## Value

A list of class `measure_nmr_evidence_bundle` containing `schema`,
`specimen_id`, `spectra_1d`, `planes_2d`, and `bundle_sha256`. When
`path` is supplied, the bundle is also written to disk as JSON.
