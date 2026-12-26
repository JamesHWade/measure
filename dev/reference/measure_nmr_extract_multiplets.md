# Extract FT-NMR multiplets, scalar J-couplings, and quantitative integrals

Performs physical frequency-domain peak picking, Hz-space multiplet
grouping, first-order scalar coupling (\\J\\, Hz) estimation, and
quantitative trapezoidal integration on a processed 1D FT-NMR spectrum
([measure_nmr_fid_result](https://jameshwade.github.io/measure/dev/reference/measure_process_nmr_fid.md),
[`measure_record()`](https://jameshwade.github.io/measure/dev/reference/measure_record.md),
or
[`new_measure_tbl()`](https://jameshwade.github.io/measure/dev/reference/new_measure_tbl.md)).

## Usage

``` r
measure_nmr_extract_multiplets(
  x,
  frequency_mhz = NULL,
  nucleus = NULL,
  solvent = NULL,
  exclude_intervals = NULL,
  snr_threshold = 10,
  min_relative_height = 0.02,
  cluster_hz = NULL,
  integration_pad_hz = NULL,
  reference_protons = NULL
)
```

## Arguments

- x:

  A `measure_nmr_fid_result`, `measure_record`, or `measure_tbl`.

- frequency_mhz:

  Spectrometer observe frequency in MHz (`SFO1`/`BF1`). Inferred
  automatically from `x$acqus$bf1_mhz` for `measure_nmr_fid_result`;
  required when `x` has no acquisition metadata.

- nucleus:

  Observe nucleus: `"1H"` or `"13C"`. Inferred from `x$acqus$nucleus`
  when available; defaults to `"1H"`.

- solvent:

  Optional solvent name used when `exclude_intervals = "auto"`.

- exclude_intervals:

  Optional excluded spectral intervals: `NULL` (no exclusions), `"auto"`
  (exclude standard residual solvent + TMS windows), or a data frame /
  list of `list(lo_ppm = ..., hi_ppm = ...)`.

- snr_threshold:

  Minimum peak signal-to-noise ratio above baseline noise (estimated via
  MAD of first differences). Defaults to `10`.

- min_relative_height:

  Minimum peak height as a fraction of the tallest non-excluded peak.
  Defaults to `0.02`.

- cluster_hz:

  Maximum separation in Hz between adjacent lines assigned to the same
  multiplet (for `"1H"`). Defaults to `22` Hz. For `"13C"`, lines are
  not merged into spin multiplets by default (`cluster_hz = 0`).

- integration_pad_hz:

  Half-width padding in Hz added on each side of a multiplet's outermost
  lines when computing its local integral bounds. Defaults to `12` Hz
  for `"1H"` and `5` Hz for `"13C"`.

- reference_protons:

  Optional known total proton count used to scale `rel_integral` across
  all extracted multiplets. When `NULL`, `rel_integral` is normalized so
  the median multiplet area equals `1.0`.

## Value

A tibble with one row per extracted multiplet/peak and columns:

- `multiplet_id`: Integer index (ordered downfield to upfield).

- `center_ppm`: Intensity-weighted multiplet center in ppm.

- `lo_ppm`, `hi_ppm`: Integration bounds in ppm.

- `n_lines`: Number of resolved fine-structure lines.

- `multiplicity`: Estimated first-order multiplicity (`"s"`, `"d"`,
  `"t"`, `"q"`, `"dd"`, `"td"`, `"quint"`, `"sext"`, `"sept"`, `"m"`).

- `j_hz`: List-column of estimated scalar couplings in Hz.

- `j_hz_label`: Formatted coupling summary (e.g. `"7.8, 1.6"` or `NA`).

- `area`: Local endpoint-baseline-corrected trapezoidal area.

- `rel_integral`: Relative quantitative integral.

- `max_height`: Maximum peak intensity in the multiplet.

- `snr`: Peak signal-to-noise ratio.

- `lines`: List-column of per-line tibbles (`ppm`, `height`, `snr`).

## Details

Grouping and coupling calculations operate in exact frequency units
(\\\Delta\nu = \Delta\delta \cdot \nu_0\\ in Hz) rather than index or
warped coordinates, preserving field-invariant \\J\\-couplings across
spectrometers.

## See also

[`measure_process_nmr_fid()`](https://jameshwade.github.io/measure/dev/reference/measure_process_nmr_fid.md),
[`measure_reference_nmr()`](https://jameshwade.github.io/measure/dev/reference/measure_reference_nmr.md),
[`measure_export_nmr_evidence()`](https://jameshwade.github.io/measure/dev/reference/measure_export_nmr_evidence.md)

## Examples

``` r
fid_dir <- system.file("extdata", "aspirin-bruker-1h", package = "measure")
raw_rec <- measure_read_bruker_fid(
  fid_dir, "aspirin", "scan-01", "1h-fid", "bruker-aspirin"
)
res <- measure_process_nmr_fid(
  raw_rec, acqus = fid_dir, zf_size = 32768L,
  digital_filter_method = "exact_phase",
  first_point_scale = 0.5,
  baseline_method = "arpls"
)
measure_nmr_extract_multiplets(res, exclude_intervals = "auto")
#> # A tibble: 6 × 13
#>   multiplet_id center_ppm lo_ppm hi_ppm n_lines multiplicity j_hz   j_hz_label
#>          <int>      <dbl>  <dbl>  <dbl>   <int> <chr>        <list> <chr>     
#> 1            1       8.25   8.21   8.29       1 s            <dbl>  NA        
#> 2            2       8.04   7.98   8.09       4 dd           <dbl>  7.83, 1.70
#> 3            3       7.52   7.46   7.60       6 td           <dbl>  7.60, 1.74
#> 4            4       7.30   7.26   7.35       2 d            <dbl>  1.16      
#> 5            5       7.07   7.01   7.12       4 dd           <dbl>  8.07, 1.03
#> 6            6       2.29   2.25   2.33       1 s            <dbl>  NA        
#> # ℹ 5 more variables: area <dbl>, rel_integral <dbl>, max_height <dbl>,
#> #   snr <dbl>, lines <list>
```
