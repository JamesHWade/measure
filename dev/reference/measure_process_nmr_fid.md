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
  digital_filter_method = c("bruker_fsh", "exact_phase"),
  truncate_grpdly = TRUE,
  grpdly = NULL,
  first_point_scale = 1,
  window = c("exponential", "gaussian", "sine_bell", "none"),
  lb_hz = 0.3,
  gb = 0,
  ssb = 2,
  zf_size = NULL,
  phase_method = c("auto", "manual", "none"),
  ph0 = NULL,
  ph1 = NULL,
  pivot_ppm = NULL,
  baseline_method = c("none", "median", "polynomial", "poly_robust", "arpls"),
  baseline_lambda = 1e+06,
  baseline_poly_degree = 3L,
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

- digital_filter_method:

  Digital-filter group-delay compensation strategy:

  - `"bruker_fsh"` (default): circular frequency-shift + FIR pre-echo
    foldback matching `nmrglue.bruker.remove_digital_filter()`.

  - `"exact_phase"`: strictly causal integer sample shift
    (`ceiling(grpdly)`, zero circular wraparound) paired with exact
    post-FFT analytical fractional linear phase correction \\\exp(-i
    2\pi \delta_t f_k / \mathrm{SW}\_h)\\, where \\\delta_t = \lceil d
    \rceil - d \in \[0, 1)\\.

- truncate_grpdly:

  Logical; if `TRUE` (default), truncate `grpdly` to an integer before
  frequency-shifting when `digital_filter_method = "bruker_fsh"`
  (matches `nmrglue.bruker.remove_digital_filter`). Ignored by
  `"exact_phase"`, which always compensates the exact fractional group
  delay analytically.

- grpdly:

  Optional nonnegative numeric override for group delay in complex
  points.

- first_point_scale:

  Multiplicative scaling factor in `(0, 1]` applied to the first complex
  FID point (`t = 0`) prior to FFT. Defaults to `1` for compatibility
  with `nmrglue.proc_base.fft()`; set to `0.5` for exact causal
  trapezoidal FT quadrature that eliminates the constant \\+\frac{1}{2}
  s\[0\]\\ DC baseline offset.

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
  edge-region median), `"polynomial"` (subtract linear fit across the
  outer 5% spectral margins), `"poly_robust"` (iteratively sigma-clipped
  polynomial fit to signal-free baseline regions), or `"arpls"`
  (asymmetrically reweighted penalized least squares).

- baseline_lambda:

  Smoothness parameter passed to arPLS when `baseline_method = "arpls"`.
  Defaults to `1e6`.

- baseline_poly_degree:

  Polynomial degree (`>= 1`) used when
  `baseline_method = "poly_robust"`. Defaults to `3L`.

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
#>   Decision SHA-256: 8284796bd7bd250cd16fb721d3276f866358e3abb1d641601e250f4866a479dc
```
