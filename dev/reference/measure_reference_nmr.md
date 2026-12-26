# Rigidly reference a 1D FT-NMR chemical-shift axis

Applies a strictly rigid scalar chemical-shift offset (\\\delta' =
\delta + \Delta\delta_0\\) to a 1D NMR spectrum
([measure_nmr_fid_result](https://jameshwade.github.io/measure/dev/reference/measure_process_nmr_fid.md),
[`measure_record()`](https://jameshwade.github.io/measure/dev/reference/measure_record.md),
or
[`new_measure_tbl()`](https://jameshwade.github.io/measure/dev/reference/new_measure_tbl.md)).
Unlike nonlinear time-warping alignment, rigid referencing preserves all
inter-line frequency differences (\\J\\-couplings in Hz), Lorentzian
lineshapes, and peak integrals identically.

## Usage

``` r
measure_reference_nmr(
  x,
  solvent = NULL,
  nucleus = NULL,
  target_ppm = NULL,
  observed_ppm = NULL,
  search_window_ppm = NULL,
  shift_ppm = NULL
)
```

## Arguments

- x:

  A `measure_nmr_fid_result` (from
  [`measure_process_nmr_fid()`](https://jameshwade.github.io/measure/dev/reference/measure_process_nmr_fid.md)),
  a `measure_record`, or a `measure_tbl`.

- solvent:

  Optional solvent or internal reference name (e.g. `"CDCl3"`,
  `"DMSO-d6"`, `"TMS"`). Defaults to `x$acqus$solvent` when `x` is a
  `measure_nmr_fid_result` and neither `shift_ppm` nor `target_ppm` is
  supplied.

- nucleus:

  Nucleus (`"1H"` or `"13C"`). Inferred from `x$acqus$nucleus` when
  available; defaults to `"1H"`.

- target_ppm:

  Optional explicit target chemical shift (in ppm) for the reference
  signal (overrides `solvent` table lookup).

- observed_ppm:

  Optional explicit observed chemical shift (in ppm) of the reference
  peak. When omitted and `shift_ppm` is `NULL`, the strongest local peak
  within `target_ppm ± search_window_ppm` is located and refined by
  parabolic sub-bin interpolation.

- search_window_ppm:

  Half-width in ppm around `target_ppm` searched for the reference peak
  when `observed_ppm` is `NULL`. Defaults to `0.35` ppm for `"1H"` and
  `2.0` ppm for `"13C"`.

- shift_ppm:

  Optional explicit additive shift in ppm applied directly without
  searching (`ppm_new = ppm_old + shift_ppm`).

## Value

An object of the same class as `x` with the rigidly shifted chemical
shift axis and an attached `reference_info` attribute (and updated
`$decisions`, `$provenance`, and `$decision_sha256` when `x` is a
`measure_nmr_fid_result`).

## Details

The shift \\\Delta\delta_0\\ can be determined in three ways:

1.  Explicit additive offset via `shift_ppm`.

2.  Explicit observed-to-target peak lock via `observed_ppm` and
    `target_ppm` (\\\Delta\delta_0 = \text{target} - \text{observed}\\).

3.  Automatic lock-peak search around a standard residual solvent or TMS
    resonance (`solvent`, e.g., `"CDCl3"`, `"DMSO-d6"`, `"TMS"`) or
    custom `target_ppm` within `±search_window_ppm`, refined by
    parabolic sub-bin apex interpolation.

## See also

[`measure_nmr_solvent_shifts()`](https://jameshwade.github.io/measure/dev/reference/measure_nmr_solvent_shifts.md),
[`measure_process_nmr_fid()`](https://jameshwade.github.io/measure/dev/reference/measure_process_nmr_fid.md),
[`measure_nmr_extract_multiplets()`](https://jameshwade.github.io/measure/dev/reference/measure_nmr_extract_multiplets.md)

## Examples

``` r
fid_dir <- system.file("extdata", "aspirin-bruker-1h", package = "measure")
raw_rec <- measure_read_bruker_fid(
  fid_dir, "aspirin", "scan-01", "1h-fid", "bruker-aspirin"
)
res <- measure_process_nmr_fid(raw_rec, acqus = fid_dir, zf_size = 32768L)
ref <- measure_reference_nmr(res, solvent = "CDCl3")
attr(ref, "reference_info")
#> $method
#> [1] "lock_peak_search"
#> 
#> $solvent
#> [1] "CDCl3"
#> 
#> $nucleus
#> [1] "1H"
#> 
#> $observed_ppm
#> [1] 7.280432
#> 
#> $target_ppm
#> [1] 7.26
#> 
#> $shift_ppm
#> [1] -0.020432
#> 
```
