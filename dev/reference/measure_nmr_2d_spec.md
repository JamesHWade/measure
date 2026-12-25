# Declare conventions for a routine 2D NMR correlation plane

Creates a validated `measure_nmr_2d_spec` object capturing the
experiment kind (`COSY`, `HSQC`, `HMBC`, or `NOESY`), direct (`F2`) and
indirect (`F1`) observe nuclei, spectrometer frequencies (MHz), solvent,
axis directions, sign/phase convention (for example
`edited_ch_pos_ch2_neg` or `edited_ch_neg_ch2_pos` in
multiplicity-edited HSQC), and per-axis processing metadata.

## Usage

``` r
measure_nmr_2d_spec(
  experiment = c("COSY", "HSQC", "HMBC", "NOESY"),
  f2_nucleus,
  f1_nucleus,
  f2_freq_mhz,
  f1_freq_mhz,
  solvent = NA_character_,
  sign_convention = c("unsigned", "phase_sensitive", "edited_ch_pos_ch2_neg",
    "edited_ch_neg_ch2_pos"),
  f2_axis_direction = c("descending", "ascending"),
  f1_axis_direction = c("descending", "ascending"),
  pulse_program = NA_character_,
  f2_processing = list(),
  f1_processing = list()
)

# S3 method for class 'measure_nmr_2d_spec'
print(x, ...)
```

## Arguments

- experiment:

  Routine 2D NMR experiment kind: `"COSY"`, `"HSQC"`, `"HMBC"`, or
  `"NOESY"`.

- f2_nucleus, f1_nucleus:

  Nonblank observe nucleus labels for the direct (`F2`) and indirect
  (`F1`) dimensions (for example `"1H"` and `"13C"`).

- f2_freq_mhz, f1_freq_mhz:

  Positive spectrometer base/observe frequencies in MHz for `F2` and
  `F1`.

- solvent:

  Optional solvent declaration (e.g., `"CDCl3"`).

- sign_convention:

  Explicit intensity sign convention:

  - `"unsigned"`: magnitude-mode plane (e.g., magnitude COSY or HMBC)

  - `"phase_sensitive"`: signed phase-sensitive plane (e.g., NOESY /
    ROESY)

  - `"edited_ch_pos_ch2_neg"`: multiplicity-edited HSQC with `CH`/`CH3`
    positive (`+1`) and `CH2` negative (`-1`)

  - `"edited_ch_neg_ch2_pos"`: multiplicity-edited HSQC with `CH`/`CH3`
    negative (`-1`) and `CH2` positive (`+1`)

- f2_axis_direction, f1_axis_direction:

  Declared coordinate ordering: `"descending"` (standard IUPAC
  high-to-low ppm, default) or `"ascending"`.

- pulse_program:

  Optional vendor pulse sequence name (e.g., `"hsqcedetgpsisp2.3"`).

- f2_processing, f1_processing:

  Optional named lists of per-axis processing parameters (`si`,
  `offset_ppm`, `sw_ppm`, `sf_mhz`, `lb_hz`, `wdw`, `nc_proc`).

- x:

  A `measure_nmr_2d_spec` object.

- ...:

  Unused.

## Value

A validated S3 list of class `measure_nmr_2d_spec`.

## Details

In `measure`, 2D NMR planes stored in
[`new_measure_nd_tbl()`](https://jameshwade.github.io/measure/dev/reference/new_measure_nd_tbl.md)
always place the direct dimension (`F2`) in `location_1`
(`dim_names[1] = paste0("F2_", f2_nucleus)`) and the indirect dimension
(`F1`) in `location_2` (`dim_names[2] = paste0("F1_", f1_nucleus)`),
both in `"ppm"`.

## See also

[`measure_read_bruker_2d()`](https://jameshwade.github.io/measure/dev/reference/measure_read_bruker_2d.md),
[`measure_nmr_2d_slice()`](https://jameshwade.github.io/measure/dev/reference/measure_nmr_2d_slice.md),
[`measure_nmr_2d_peaks()`](https://jameshwade.github.io/measure/dev/reference/measure_nmr_2d_peaks.md)

## Examples

``` r
spec <- measure_nmr_2d_spec(
  experiment = "HSQC",
  f2_nucleus = "1H",
  f1_nucleus = "13C",
  f2_freq_mhz = 600.13,
  f1_freq_mhz = 150.903,
  solvent = "CDCl3",
  sign_convention = "edited_ch_neg_ch2_pos"
)
spec
#> <measure_nmr_2d_spec>
#>   Experiment: HSQC (edited_ch_neg_ch2_pos) | Solvent: CDCl3
#>   F2 (direct):   F2_1H (600.130 MHz, descending ppm)
#>   F1 (indirect): F1_13C (150.903 MHz, descending ppm)
```
