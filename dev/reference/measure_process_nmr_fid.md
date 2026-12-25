# Replayably process a raw 1D complex NMR FID into a referenced spectrum

Transforms a time-domain complex 1D FID stored in a
[`measure_record()`](https://jameshwade.github.io/measure/dev/reference/measure_record.md)
(for example from
[`measure_read_bruker_fid()`](https://jameshwade.github.io/measure/dev/reference/measure_read_bruker_fid.md))
into a referenced frequency-domain spectrum through explicit,
deterministic processing steps: Bruker digital-filter group-delay
removal, apodization windowing, zero filling, complex FFT with
frequency/ppm axis calibration, 0th- and 1st-order phase correction
(automatic or manual analyst override with optional pivot), optional
baseline correction, and chemical-shift referencing.

## Usage

``` r
measure_process_nmr_fid(
  record,
  acqus,
  remove_digital_filter = TRUE,
  truncate_grpdly = TRUE,
  grpdly = NULL,
  window = c("exponential", "gaussian", "sine_bell", "none"),
  lb_hz = 0.3,
  gb = 0,
  ssb = 2,
  zf_size = NULL,
  phase_method = c("auto", "manual", "none"),
  ph0 = NULL,
  ph1 = NULL,
  pivot_ppm = NULL,
  baseline_method = c("none", "median", "polynomial"),
  reference_shift_ppm = 0,
  reference_observed_ppm = NULL,
  reference_target_ppm = NULL,
  real_channel_id = NULL,
  imag_channel_id = NULL,
  output_channel_id = "1h-spectrum",
  output_curve_id = output_channel_id
)

# S3 method for class 'measure_nmr_fid_result'
print(x, ...)

# S3 method for class 'measure_nmr_fid_result'
tidy(x, ...)
```

## Arguments

- record:

  A `measure_record` containing real and imaginary 1D FID curves.

- acqus:

  Either a `measure_bruker_acqus` object from
  [`measure_read_bruker_acqus()`](https://jameshwade.github.io/measure/dev/reference/measure_read_bruker_acqus.md)
  or a path to a Bruker `acqus` file / experiment directory.

- remove_digital_filter:

  Logical; if `TRUE` (default), remove the Bruker digital-filter group
  delay prior to apodization and FFT.

- truncate_grpdly:

  Logical; if `TRUE` (default), truncate `grpdly` to an integer before
  frequency-shifting (matches `nmrglue.bruker.remove_digital_filter`).

- grpdly:

  Optional nonnegative numeric override for group delay in complex
  points.

- window:

  Apodization window: `"exponential"` (default), `"gaussian"`,
  `"sine_bell"`, or `"none"`.

- lb_hz:

  Exponential/Gaussian line broadening in Hz. Defaults to `0.3`.

- gb:

  Gaussian maximum position as a fraction of acquisition time (used when
  `window = "gaussian"`). Defaults to `0`.

- ssb:

  Sine-bell shift parameter (`>= 1`, used when `window = "sine_bell"`).
  Defaults to `2` (cosine-bell).

- zf_size:

  Optional target FFT size in complex points (must be `>=` post-filter
  FID length). Defaults to the next power of 2 at least twice the FID
  length.

- phase_method:

  Phase correction mode: `"auto"` (default, deterministic ACME-style
  minimum-entropy phasing), `"manual"` (explicit `ph0`/`ph1` analyst
  overrides), or `"none"` (unphased; emits warning).

- ph0:

  Zero-order phase correction in degrees (required when
  `phase_method = "manual"`).

- ph1:

  First-order phase correction in degrees across the full spectral width
  (defaults to `0` when `phase_method = "manual"`).

- pivot_ppm:

  Optional pivot chemical shift in ppm around which `ph1` rotates
  (defaults to the left/downfield edge `ppm[1]`, matching
  `nmrglue.proc_base.ps()`).

- baseline_method:

  Post-FFT baseline correction: `"none"` (default), `"median"` (subtract
  edge-region median), or `"polynomial"` (subtract linear fit across the
  outer 5% spectral margins).

- reference_shift_ppm:

  Explicit additive chemical-shift offset in ppm applied to the
  calibrated axis (`ppm + reference_shift_ppm`). Defaults to `0`.

- reference_observed_ppm, reference_target_ppm:

  Optional pair of observed and target chemical shifts in ppm (e.g.,
  observed CHCl3 peak and `7.26`). When both are supplied,
  `reference_shift_ppm` is computed as
  `reference_target_ppm - reference_observed_ppm`.

- real_channel_id, imag_channel_id:

  Optional channel IDs in `record` for the real and imaginary FID
  curves. Auto-detected from `*-real` / `*-imag` channel suffixes when
  `NULL`.

- output_channel_id:

  Channel ID for the resulting real frequency-domain spectrum. Defaults
  to `"1h-spectrum"`.

- output_curve_id:

  Curve ID for the resulting real frequency-domain spectrum. Defaults to
  `output_channel_id`.

- x:

  A `measure_nmr_fid_result` object.

- ...:

  Unused.

## Value

An S3 list of class `measure_nmr_fid_result` containing:

- `record`: validated `measure_record` holding the processed real and
  imaginary frequency-domain spectra, input source SHA-256 digests, and
  attached `measure_parser_declaration`.

- `spectrum`: `measure_tbl` (`location` in ppm, `value` real intensity).

- `acqus`: parsed `measure_bruker_acqus` parameters.

- `decisions`: named list of all applied processing parameters and
  quality metrics.

- `provenance`: tibble of ordered processing stages and parameters.

- `decision_sha256`: deterministic SHA-256 digest of `$decisions`.

## Details

Every processing decision is returned in `$decisions` and `$provenance`
together with a deterministic `decision_sha256` digest so changing a
phase angle, line broadening, or referencing shift replays
deterministically and leaves an auditable record.

## See also

[`measure_read_bruker_fid()`](https://jameshwade.github.io/measure/dev/reference/measure_read_bruker_fid.md),
[`measure_read_bruker_acqus()`](https://jameshwade.github.io/measure/dev/reference/measure_read_bruker_acqus.md)

## Examples

``` r
fid_dir <- system.file("extdata", "aspirin-bruker-1h", package = "measure")
raw_rec <- measure_read_bruker_fid(
  fid_dir,
  sample_id = "aspirin",
  injection_id = "scan-01",
  channel_id = "1h-fid",
  source_id = "bruker-aspirin"
)
res <- measure_process_nmr_fid(raw_rec, acqus = fid_dir, zf_size = 32768L)
res
#> <measure_nmr_fid_result>
#>   Nucleus: 1H | Solvent: CDCl3 | Points: 32768 (15.478 to -0.479 ppm)
#>   Phase: auto (ph0=-45.30 deg, ph1=-59.29 deg) | Window: exponential (lb=0.3 Hz)
#>   Decision SHA-256: 8d9900880608b3826d6828b240995180c29fd39ae754a313bf8b1f5e0c6c6865
```
