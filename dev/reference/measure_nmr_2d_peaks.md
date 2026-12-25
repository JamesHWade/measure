# Pick 2D NMR cross-peaks with sign classification, 1D linkage, and artifact flags

Detects strict 2D local extrema (both positive and negative when the
plane is signed/multiplicity-edited), maps sign to multiplicity class
(`CH/CH3` vs `CH2`) according to `x$spec$sign_convention`, links
coordinates back to optional 1D `F2` and `F1` peak regions, and flags
edge folding/aliasing, `t1`-noise or dispersive phase-ringing ridges,
and competing assignments.

## Usage

``` r
measure_nmr_2d_peaks(
  x,
  threshold_fraction = 0.05,
  neighborhood = 3L,
  sign_mode = c("auto", "both", "positive", "negative"),
  f2_1d_regions = NULL,
  f1_1d_regions = NULL,
  f2_tol_ppm = 0.08,
  f1_tol_ppm = 1,
  edge_alias_fraction = 0.02,
  t1_noise_ratio = 6
)
```

## Arguments

- x:

  A `measure_nmr_2d` object.

- threshold_fraction:

  Relative intensity threshold as a fraction of the plane's peak
  magnitude (`max(abs(matrix))`). Defaults to `0.05`.

- neighborhood:

  Half-width in grid cells of the square local-extremum window
  `(2 * neighborhood + 1) x (2 * neighborhood + 1)`. Defaults to `3L`.

- sign_mode:

  Which extremum signs to detect: `"auto"` (uses
  `x$spec$sign_convention`), `"both"`, `"positive"`, or `"negative"`.

- f2_1d_regions, f1_1d_regions:

  Optional data frames of 1D peak regions with column `region_id` and
  either `lo_ppm`/`hi_ppm` or `shift_ppm`.

- f2_tol_ppm, f1_tol_ppm:

  Matching tolerances in ppm when linking 2D cross-peaks to 1D peak
  regions. Defaults to `0.08` ppm (`F2`) and `1.0` ppm (`F1`).

- edge_alias_fraction:

  Fraction of spectral width near either axis edge that triggers
  `flag_edge_aliased`. Defaults to `0.02`.

- t1_noise_ratio:

  Column-maximum-to-peak amplitude ratio above which a weaker peak at
  the same `F2` shift is flagged as potential `t1` noise or dispersive
  ringing. Defaults to `6.0`.

## Value

A tibble of picked 2D cross-peaks ordered by `desc(abs(intensity))` with
columns `peak_id`, `f2_ppm`, `f1_ppm`, `intensity`, `rel_intensity`,
`sign`, `multiplicity_class`, `linked_f2_region`, `linked_f1_region`,
`flag_edge_aliased`, `flag_t1_noise`, `flag_competing_assignment`, and
`f1_row`, `f2_col`.

## See also

[`measure_read_bruker_2d()`](https://jameshwade.github.io/measure/dev/reference/measure_read_bruker_2d.md),
[`measure_nmr_2d_slice()`](https://jameshwade.github.io/measure/dev/reference/measure_nmr_2d_slice.md)

## Examples

``` r
hsqc_dir <- system.file("extdata", "ibuprofen-bruker-hsqc", package = "measure")
pl <- measure_read_bruker_2d(
  hsqc_dir, "ibu", "exp4", "src",
  experiment = "HSQC",
  sign_convention = "edited_ch_neg_ch2_pos"
)
measure_nmr_2d_peaks(pl, threshold_fraction = 0.05)
#> # A tibble: 7 × 14
#>   peak_id f2_ppm f1_ppm  intensity rel_intensity  sign multiplicity_class
#>   <chr>    <dbl>  <dbl>      <dbl>         <dbl> <int> <chr>             
#> 1 xp-01    0.921   22.4 -46705539.         1        -1 CH/CH3            
#> 2 xp-02    7.24   127.  -20094786.         0.430    -1 CH/CH3            
#> 3 xp-03    1.53    18.2 -18983032.         0.406    -1 CH/CH3            
#> 4 xp-04    7.12   130.  -18643969          0.399    -1 CH/CH3            
#> 5 xp-05    2.47    45.1  17900402          0.383     1 CH2               
#> 6 xp-06    3.74    45.1  -8046858.         0.172    -1 CH/CH3            
#> 7 xp-07    1.86    30.2  -6242301.         0.134    -1 CH/CH3            
#> # ℹ 7 more variables: linked_f2_region <chr>, linked_f1_region <chr>,
#> #   flag_edge_aliased <lgl>, flag_t1_noise <lgl>,
#> #   flag_competing_assignment <lgl>, f1_row <int>, f2_col <int>
```
