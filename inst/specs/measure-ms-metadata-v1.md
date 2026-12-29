# Native MS acquisition metadata sidecar profile, version 1

This specification defines an optional, backward-compatible sidecar profile
(`Format: measure-ms-metadata`, `Version: 1`) for `measure_acquisition` native
v1 bundles. It stores explicit stream-level acquisition context (ionization
mode, nominal vs. high-resolution mode, declared detector time offsets for
paired DAD/MS runs, instrument/analyzer identifiers, and external method links)
and scan-level MS/MS precursor metadata (precursor scan reference, selected
ion, isolation window offsets, activation method, and collision energy).

## Design invariants

1. **Zero change to `measure-acquisition` v1 core tables:** The twelve fixed
   core tables and primary `manifest.dcf` remain byte-identical. Acquisitions
   without MS metadata emit zero sidecar files.
2. **Older v1 readers keep working:** Existing `measure-acquisition` v1 readers
   ignore unselected directory entries and still load the core acquisition.
3. **Atomic completeness on read:** If `ms-metadata-manifest.dcf`,
   `ms_stream_context.<ext>`, or `ms_precursors.<ext>` is present in a bundle
   directory, all three files must be present, match the bundle delimiter, stay
   within cumulative `max_bytes`, pass exact SHA-256 and row/column checks, and
   satisfy every schema and foreign-key invariant.
4. **Explicit declarations only:** No ionization mode, detector offset,
   precursor link, charge state, or chemical identity is inferred. Unknown
   values stay missing (`NA`). Numeric physical quantities with units
   (`ionization_energy`, `detector_offset`, `collision_energy`) require a
   nonblank unit string whenever a value is supplied.

## Sidecar files

When a `measure_acquisition` carries non-empty `measure_ms_metadata`,
`write_measure_acquisition()` writes three additional files using the same
delimiter (`csv` or `tsv`) as the primary bundle:

- `ms-metadata-manifest.dcf`
- `ms_stream_context.csv` (or `.tsv`)
- `ms_precursors.csv` (or `.tsv`)

### Manifest (`ms-metadata-manifest.dcf`)

Single-record ASCII DCF with exact fields (order not significant):

| Field | Value |
| --- | --- |
| `Format` | `measure-ms-metadata` |
| `Version` | `1` |
| `Delimiter` | `csv` or `tsv` (must match primary `manifest.dcf`) |
| `StreamContext-Rows` | Non-negative canonical integer row count |
| `StreamContext-Columns` | `12` |
| `StreamContext-SHA256` | 64 lowercase hex SHA-256 of `ms_stream_context.<ext>` |
| `Precursors-Rows` | Non-negative canonical integer row count |
| `Precursors-Columns` | `13` |
| `Precursors-SHA256` | 64 lowercase hex SHA-256 of `ms_precursors.<ext>` |

### Payload tables

Both payloads use UTF-8, double-quoted CSV/TSV fields, and LF line endings.
Missing values (nullable text, nullable doubles, nullable positive integers)
are encoded as empty cells (`""`). Finite doubles use the exact round-trip
record codec (with `-0` normalized to `0`). `row_index` is a positive
contiguous key (`1..N`) that restores canonical row order independently of
physical line order.

#### `ms_stream_context.<ext>` (12 columns)

```text
row_index,stream_id,technique,ionization_mode,ionization_energy,ionization_energy_unit,mass_resolution_mode,detector_offset,detector_offset_unit,instrument_model,analyzer,method_id
```

- `stream_id`: required unique nonblank UTF-8 string referencing
  `streams$stream_id` (valid for both `"ms"` and `"nd"` streams, enabling
  paired DAD + MS acquisitions with declared detector offsets).
- `technique`: nullable nonblank UTF-8 text (e.g., `"lc-ms"`, `"gc-ms"`,
  `"ce-ms"`, `"lc-dad"`).
- `ionization_mode`: nullable nonblank UTF-8 text (e.g., `"esi"`, `"ei"`,
  `"apci"`, `"appi"`, `"ci"`, `"maldi"`).
- `ionization_energy`: nullable finite positive double (e.g., `70`).
- `ionization_energy_unit`: nullable nonblank UTF-8 text (e.g., `"eV"`);
  required when `ionization_energy` is non-missing.
- `mass_resolution_mode`: nullable enum: `"nominal"`, `"high_resolution"`, or
  missing.
- `detector_offset`: nullable finite signed double giving the stream's declared
  time offset relative to the reference clock / injection.
- `detector_offset_unit`: nullable nonblank UTF-8 text (e.g., `"s"`, `"min"`);
  required when `detector_offset` is non-missing.
- `instrument_model`: nullable nonblank UTF-8 text.
- `analyzer`: nullable nonblank UTF-8 text.
- `method_id`: nullable nonblank UTF-8 opaque identifier linking an external
  method or gradient/oven program.

#### `ms_precursors.<ext>` (13 columns)

```text
row_index,scan_id,precursor_index,precursor_scan_id,selected_ion_mz,selected_ion_intensity,selected_ion_charge,isolation_target_mz,isolation_lower_offset,isolation_upper_offset,activation_method,collision_energy,collision_energy_unit
```

- `scan_id`: required nonblank UTF-8 string referencing `scans$scan_id`.
- `precursor_index`: required positive integer, unique within each `scan_id`
  (retains file order when a scan declares multiple precursors).
- `precursor_scan_id`: nullable opaque UTF-8 text (e.g., mzML `spectrumRef`);
  need not appear in `scans$scan_id` so time-windowed MS2 subsets preserve
  their original parent reference.
- `selected_ion_mz`: nullable finite positive double.
- `selected_ion_intensity`: nullable finite nonnegative double.
- `selected_ion_charge`: nullable positive integer (`>= 1`; polarity is stored
  on the scan).
- `isolation_target_mz`: nullable finite positive double.
- `isolation_lower_offset`: nullable finite nonnegative double (`MS:1000828`
  offset below `isolation_target_mz`).
- `isolation_upper_offset`: nullable finite nonnegative double (`MS:1000829`
  offset above `isolation_target_mz`).
- `activation_method`: nullable nonblank UTF-8 text (e.g., `"CID"`, `"HCD"`,
  `"ETD"`, or PSI-MS activation term name).
- `collision_energy`: nullable finite nonnegative double.
- `collision_energy_unit`: nullable nonblank UTF-8 text (e.g., `"eV"`, `"%"`);
  required when `collision_energy` is non-missing.

## Conformance boundary

`check_measure_bundle()` accepts this sidecar only on `measure-acquisition`
bundles and rejects it on `measure-record` or `measure-nd` bundles. Passing
structural conformance checks manifests, digests, schemas, numeric codecs, unit
pairing, and foreign keys; it does not certify chemical identity or instrument
calibration.
