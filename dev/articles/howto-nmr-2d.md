# Represent and verify routine 2D NMR correlation planes

One-dimensional NMR spectra routinely suffer from accidental signal
overlap. In the 150 MHz ¹³C NMR spectrum of **Ibuprofen** (`C13H18O2`)
in `CDCl3`, both the benzylic `CH2` carbon and the alpha-methine
`CH(Me)COOH` carbon collapse into a single 1D line near `45.0 ppm`. A
**multiplicity-edited 2D HSQC** plane splits those two carbons along the
direct `F2` (`¹H`) axis *and* gives them opposite intensity signs (`CH2`
versus `CH`/`CH3`).

This guide imports a measured 600.13 MHz × 150.90 MHz Bruker
`hsqcedetgpsisp2.3` plane of Ibuprofen
(`inst/extdata/ibuprofen-bruker-hsqc/`, MIT-licensed from
`cheminfo/bruker-data-test` commit `89a722d0`), stores it in a
bundle-conformant `measure_acquisition` (`measure_nd_tbl` + `#232`
parser declaration), slices a bounded `(F2, F1)` window around the
`44.9 ppm` overlap, projects both axes, and verifies every cross-peak
and artifact flag against the independent `nmrglue` reference
(`tools/nmr/reference-2d.py`).

``` r

library(measure)
library(dplyr)
library(ggplot2)
```

## 1. Conventions and Bruker 2D import

In `measure`, routine 2D NMR correlation planes (`COSY`, `HSQC`, `HMBC`,
`NOESY`) always map the direct dimension (`F2`) to `location_1` and the
indirect dimension (`F1`) to `location_2` inside `measure_nd_tbl`, with
explicit spectrometer frequencies, descending IUPAC ppm directions, and
an explicit sign convention.

Notice a classic real-world spectrometer detail on this Bruker
`hsqcedetgpsisp2.3` plane: the vendor processing phased it so **`CH2`
peaks are positive (`+1`)** and **`CH`/`CH3` peaks are negative
(`-1`)**. Recording `sign_convention = "edited_ch_neg_ch2_pos"` prevents
silent CH/CH2 inversion.

``` r

hsqc_dir <- system.file("extdata", "ibuprofen-bruker-hsqc", package = "measure")
pl <- measure_read_bruker_2d(
  hsqc_dir,
  sample_id = "ibuprofen-cdcl3",
  injection_id = "exp-04",
  source_id = "bruker-ibuprofen-hsqc",
  experiment = "HSQC",
  sign_convention = "edited_ch_neg_ch2_pos"
)
pl
#> <measure_nmr_2d>
#>   Experiment: HSQC (edited_ch_neg_ch2_pos) | Solvent: CDCl3 | Grid: 512 (F1) x 512 (F2)
#>   F2 (1H): 9.507 to -0.487 ppm | F1 (13C): 152.83 to -12.52 ppm
#>   Intensity range: -4.67e+07 to 1.79e+07
pl$spec
#> <measure_nmr_2d_spec>
#>   Experiment: HSQC (edited_ch_neg_ch2_pos) | Solvent: CDCl3
#>   F2 (direct):   F2_1H (600.130 MHz, descending ppm)
#>   F1 (indirect): F1_13C (150.903 MHz, descending ppm)
measure_parser(pl$acquisition)
#> <measure_parser_declaration>
#>   Parser: measure-bruker-2d-pdata 0.0.1.9004
#>   Profile: measure-acquisition v1
#>   Source format: Bruker 2D processed real plane (acqus/acqu2s/procs/proc2s + 2rr)
#>   Instrument family: Bruker TopSpin / Avance
#>   Source digests: 5
#>   Omitted fields: 3
#>   Assumptions: 4
```

## 2. Full multiplicity-edited HSQC contour plane

Extract the active chemical-shift window (`F2: 0.4–7.8 ppm`,
`F1: 12–136 ppm`) using
[`measure_nmr_2d_slice()`](https://jameshwade.github.io/measure/dev/reference/measure_nmr_2d_slice.md)
(within a bounded point budget) and plot signed positive (`CH2`,
crimson) and negative (`CH`/`CH3`, navy) contours on reversed IUPAC
chemical-shift axes.

``` r

win_all <- measure_nmr_2d_slice(
  pl,
  f2_range = c(0.4, 7.8),
  f1_range = c(12, 136),
  max_points = 200000L
)
# Subsample 2x2 for crisp, fast contour rendering while preserving exact coordinates
r_sub <- seq.int(1L, nrow(win_all$matrix), by = 2L)
c_sub <- seq.int(1L, ncol(win_all$matrix), by = 2L)
grid_df <- tibble::tibble(
  f2_ppm = rep(win_all$f2_ppm[c_sub], each = length(r_sub)),
  f1_ppm = rep(win_all$f1_ppm[r_sub], times = length(c_sub)),
  z_rel = as.vector(win_all$matrix[r_sub, c_sub]) / max(abs(pl$matrix))
)

pks <- measure_nmr_2d_peaks(pl, threshold_fraction = 0.05)

pks_lbl <- pks |>
  mutate(
    x_lab = case_when(
      peak_id == "xp-01" ~ f2_ppm + 0.10,
      peak_id == "xp-02" ~ f2_ppm - 0.55,
      peak_id == "xp-04" ~ f2_ppm - 0.55,
      peak_id == "xp-07" ~ f2_ppm - 0.55,
      TRUE ~ f2_ppm
    ),
    y_lab = case_when(
      peak_id == "xp-01" ~ f1_ppm + 9.0,
      peak_id == "xp-02" ~ f1_ppm - 7.0,
      peak_id == "xp-04" ~ f1_ppm + 8.5,
      peak_id == "xp-05" ~ f1_ppm + 9.0,
      peak_id == "xp-07" ~ f1_ppm + 8.5,
      TRUE ~ f1_ppm - 7.5
    )
  )

ggplot(grid_df, aes(x = f2_ppm, y = f1_ppm)) +
  geom_contour(
    aes(z = z_rel),
    breaks = c(-0.6, -0.3, -0.15, -0.07),
    color = "#1d4ed8",
    linewidth = 0.45
  ) +
  geom_contour(
    aes(z = z_rel),
    breaks = c(0.07, 0.15, 0.3),
    color = "#dc2626",
    linewidth = 0.55
  ) +
  geom_point(
    data = pks,
    aes(x = f2_ppm, y = f1_ppm, color = multiplicity_class),
    shape = 1,
    size = 3.2,
    stroke = 0.8
  ) +
  geom_text(
    data = pks_lbl,
    aes(
      x = x_lab,
      y = y_lab,
      label = sprintf("%s (%s)", peak_id, multiplicity_class),
      color = multiplicity_class
    ),
    size = 2.8,
    show.legend = FALSE
  ) +
  scale_color_manual(values = c("CH/CH3" = "#1d4ed8", "CH2" = "#dc2626")) +
  scale_x_reverse(limits = c(7.9, 0.2)) +
  scale_y_reverse(limits = c(144, 6)) +
  labs(
    title = "Measured 600 MHz edited HSQC of Ibuprofen in CDCl3",
    subtitle = "Blue negative contours = CH / CH3; red positive contours = CH2 (hsqcedetgpsisp2.3)",
    x = "F2 1H chemical shift (ppm)",
    y = "F1 13C chemical shift (ppm)",
    color = "Edited phase class"
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")
```

![Measured 600 MHz multiplicity-edited 2D HSQC contour plot of Ibuprofen
in CDCl3 with reversed F2 1H ppm horizontal axis and reversed F1 13C ppm
vertical axis: six CH and CH3 cross-peaks appear in navy blue (negative
phase) and the single benzylic CH2 cross-peak at F2 2.45 ppm, F1 44.9
ppm appears in crimson red (positive
phase).](howto-nmr-2d_files/figure-html/plot-full-hsqc-1.png)

## 3. Bounded window zoom on the 45.08 ppm CH / CH2 overlap

Slice a tight window (`F2: 2.0–4.2 ppm`, `F1: 37–53 ppm`) around the
overlapped `45.04 ppm` 1D ¹³C resonance. Both cross-peaks share the
exact same `F1` row (`45.08 ppm`) yet separate by `1.27 ppm` along `F2`
(`¹H`) with opposite multiplicity-edited signs.

``` r

win_ov <- measure_nmr_2d_slice(
  pl,
  f2_range = c(2.0, 4.2),
  f1_range = c(37, 53),
  max_points = 50000L
)
ov_df <- tibble::as_tibble(win_ov$nd_tbl) |>
  mutate(z_rel = value / max(abs(pl$matrix)))

ggplot(ov_df, aes(x = location_1, y = location_2)) +
  geom_hline(yintercept = 45.08, linetype = "dashed", color = "#64748b", linewidth = 0.35) +
  geom_contour(
    aes(z = z_rel),
    breaks = c(-0.15, -0.10, -0.06, -0.03),
    color = "#1d4ed8",
    linewidth = 0.5
  ) +
  geom_contour(
    aes(z = z_rel),
    breaks = c(0.04, 0.10, 0.20, 0.30),
    color = "#dc2626",
    linewidth = 0.55
  ) +
  annotate(
    "text",
    x = 3.74,
    y = 43.4,
    label = "alpha-CH (-1)\n3.74 / 45.08 ppm",
    color = "#1d4ed8",
    size = 3.3
  ) +
  annotate(
    "text",
    x = 2.47,
    y = 43.4,
    label = "benzylic CH2 (+1)\n2.47 / 45.08 ppm",
    color = "#dc2626",
    size = 3.3
  ) +
  scale_x_reverse(limits = c(4.15, 2.05)) +
  scale_y_reverse(limits = c(46.4, 42.5)) +
  labs(
    title = "Bounded 2D slice resolving Ibuprofen's overlapped 45.1 ppm 13C shift",
    subtitle = "Both resonances fall on F1 = 45.08 ppm (dashed line) with opposite edited-HSQC sign",
    x = "F2 1H chemical shift (ppm)",
    y = "F1 13C chemical shift (ppm)"
  ) +
  theme_minimal(base_size = 11)
#> Warning: Contour data has duplicated x, y coordinates.
#> ℹ 4071 duplicated rows have been dropped.
#> Warning: Removed 121 rows containing non-finite outside the scale range
#> (`stat_contour()`).
#> Warning: Contour data has duplicated x, y coordinates.
#> ℹ 4071 duplicated rows have been dropped.
#> Warning: Removed 121 rows containing non-finite outside the scale range
#> (`stat_contour()`).
```

![Zoomed 2D edited-HSQC contour window (F2 2.0 to 4.2 ppm, F1 37 to 53
ppm) showing how two Ibuprofen carbons sharing the exact 45.08 ppm 13C
chemical shift separate cleanly along 1H into a positive red benzylic
CH2 cross-peak at 2.47 ppm and a negative blue alpha-methine CH
cross-peak at 3.74
ppm.](howto-nmr-2d_files/figure-html/plot-zoom-overlap-1.png)

## 4. Linked 1D projections, 1D region mapping, and artifact flags

[`measure_nmr_2d_peaks()`](https://jameshwade.github.io/measure/dev/reference/measure_nmr_2d_peaks.md)
links every cross-peak back to 1D `F2` (`¹H`) and `F1` (`¹³C`) peak
tables and flags three failure modes explicitly:

1.  `flag_edge_aliased`: cross-peaks near the spectral-width edge
    (potential folding/aliasing).
2.  `flag_t1_noise`: weaker ridges along an intense `F2` column or
    opposite-sign dispersive phase-ringing side-lobes (here caught at
    the `3%` threshold!).
3.  `flag_competing_assignment`: cross-peaks matching multiple 1D
    regions or sharing an overlapped 1D `F1` carbon shift (such as
    `xp-05` and `xp-06` at `45.04 ppm`).

``` r

f2_1d <- tibble::tribble(
  ~region_id, ~shift_ppm,
  "Ar-H(2,6)", 7.248,
  "Ar-H(3,5)", 7.129,
  "alpha-CH", 3.733,
  "benzylic-CH2", 2.471,
  "iBu-CH", 1.867,
  "alpha-CH3", 1.524,
  "iBu-CH3", 0.922
)
f1_1d <- tibble::tribble(
  ~region_id, ~shift_ppm,
  "C(3,5)-Ar", 129.42,
  "C(2,6)-Ar", 127.30,
  "C-45ppm-overlap", 45.04,
  "C-iBu-CH", 30.21,
  "C-iBu-CH3", 22.42,
  "C-alpha-CH3", 18.11
)

pks_all <- measure_nmr_2d_peaks(
  pl,
  threshold_fraction = 0.03,
  f2_1d_regions = f2_1d,
  f1_1d_regions = f1_1d
)

pks_all |>
  transmute(
    peak_id,
    f2_ppm = round(f2_ppm, 3),
    f1_ppm = round(f1_ppm, 2),
    sign,
    class = multiplicity_class,
    f2_1d = linked_f2_region,
    f1_1d = linked_f1_region,
    t1_noise = flag_t1_noise,
    competing = flag_competing_assignment
  )
#> # A tibble: 10 × 9
#>    peak_id f2_ppm f1_ppm  sign class  f2_1d        f1_1d      t1_noise competing
#>    <chr>    <dbl>  <dbl> <int> <chr>  <chr>        <chr>      <lgl>    <lgl>    
#>  1 xp-01    0.921   22.4    -1 CH/CH3 iBu-CH3      C-iBu-CH3  FALSE    FALSE    
#>  2 xp-02    7.24   127.     -1 CH/CH3 Ar-H(2,6)    C(2,6)-Ar  FALSE    FALSE    
#>  3 xp-03    1.53    18.2    -1 CH/CH3 alpha-CH3    C-alpha-C… FALSE    FALSE    
#>  4 xp-04    7.12   130.     -1 CH/CH3 Ar-H(3,5)    C(3,5)-Ar  FALSE    FALSE    
#>  5 xp-05    2.47    45.1     1 CH2    benzylic-CH2 C-45ppm-o… FALSE    TRUE     
#>  6 xp-06    3.74    45.1    -1 CH/CH3 alpha-CH     C-45ppm-o… FALSE    TRUE     
#>  7 xp-07    1.86    30.2    -1 CH/CH3 iBu-CH       C-iBu-CH   FALSE    FALSE    
#>  8 xp-08    0.96    22.4     1 CH2    iBu-CH3      C-iBu-CH3  TRUE     FALSE    
#>  9 xp-09    7.12   127.     -1 CH/CH3 Ar-H(3,5)    C(2,6)-Ar  TRUE     FALSE    
#> 10 xp-10    7.16   130.      1 CH2    Ar-H(3,5)    C(3,5)-Ar  TRUE     FALSE
```

Plot the signed `F2` (`¹H`) skyline projection directly alongside the
detected peaks so the positive `CH2` resonance at `2.45 ppm`, the six
negative `CH`/`CH3` resonances, and the weak flagged ringing wings are
immediately visible.

``` r

proj_f2 <- tibble::as_tibble(measure_nmr_2d_projections(pl, "skyline_signed")$f2) |>
  filter(location >= 0.4, location <= 7.8)

pk_marks <- pks_all |>
  mutate(status = ifelse(flag_t1_noise, "Flagged t1 / ringing side-lobe", "Verified C-H cross-peak"))

ggplot(proj_f2, aes(x = location, y = value / 1e7)) +
  geom_hline(yintercept = 0, color = "#cbd5e1", linewidth = 0.35) +
  geom_line(color = "#0f172a", linewidth = 0.45) +
  geom_point(
    data = pk_marks,
    aes(x = f2_ppm, y = intensity / 1e7, color = status, shape = status),
    size = 2.6
  ) +
  scale_x_reverse() +
  scale_color_manual(values = c(
    "Verified C-H cross-peak" = "#0f766e",
    "Flagged t1 / ringing side-lobe" = "#d97706"
  )) +
  scale_shape_manual(values = c(
    "Verified C-H cross-peak" = 16,
    "Flagged t1 / ringing side-lobe" = 17
  )) +
  labs(
    title = "Signed F2 (1H) skyline projection with verified peaks and artifact flags",
    subtitle = "Measured Ibuprofen edited HSQC: CH2 projects upward (+), CH/CH3 downward (-)",
    x = "F2 1H chemical shift (ppm)",
    y = "Signed skyline intensity (x 10^7, arbitrary units)",
    color = NULL,
    shape = NULL
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")
```

![Signed F2 1H skyline projection of the 600 MHz Ibuprofen edited HSQC
plane showing the positive benzylic CH2 peak at 2.45 ppm pointing upward
and the six CH and CH3 resonances pointing downward, with genuine
cross-peaks marked by circles and weak t1-noise or dispersive side-lobes
marked by orange
triangles.](howto-nmr-2d_files/figure-html/plot-projection-1.png)
