# Import and replayably process a raw 1D NMR FID

Before an NMR spectrum ever becomes a chemical-shift table, it begins as
a complex time-domain free induction decay (FID). Processing
choices—removing the spectrometer’s digital-filter group delay, picking
an apodization window, zero-filling, phasing, baseline-correcting, and
referencing—directly govern line shapes, peak positions, and integrals.

This guide imports a measured Bruker 300.13 MHz ¹H raw FID of
**Aspirin** (`C9H8O4`) in `CDCl3` (`inst/extdata/aspirin-bruker-1h/`,
MIT-licensed from `cheminfo/bruker-data-test` commit `89a722d0`),
preserves its source SHA-256 digests behind a
[`measure_parser_declaration()`](https://jameshwade.github.io/measure/dev/reference/measure_parser_declaration.md),
processes it deterministically into a referenced frequency-domain
spectrum, and demonstrates exact analyst phase replay.

``` r

library(measure)
library(dplyr)
library(ggplot2)
```

## 1. Inspect acquisition metadata and raw complex FID

Read the Bruker `acqus` parameter file and binary `fid` directory.
[`measure_read_bruker_fid()`](https://jameshwade.github.io/measure/dev/reference/measure_read_bruker_fid.md)
targets Bruker 1D `fid` acquisitions explicitly and attaches a
[`measure_parser_declaration()`](https://jameshwade.github.io/measure/dev/reference/measure_parser_declaration.md)
recording the binary decoding assumptions (`BYTORDA`, `DTYPA`, dwell
time, and digital-filter parameters) together with the SHA-256 digests
of both `fid` and `acqus`.

``` r

fid_dir <- system.file("extdata", "aspirin-bruker-1h", package = "measure")
acqus <- measure_read_bruker_acqus(fid_dir)
acqus
#> <measure_bruker_acqus>
#>   Nucleus: 1H | Solvent: CDCl3 | Pulse program: zg30
#>   SFO1: 300.132251 MHz | BF1: 300.130000 MHz | SW: 15.9572 ppm (4789.27 Hz)
#>   TD: 16384 (8192 complex pts) | Dwell: 0.0002088 s | DECIM: 24 | DSPFVS: 10 | GRPDLY: NA

raw_rec <- measure_read_bruker_fid(
  fid_dir,
  sample_id = "aspirin-cdcl3",
  injection_id = "scan-01",
  channel_id = "1h-fid",
  source_id = "bruker-aspirin-1h"
)
raw_rec
#> <measure_record>
#>   Samples: 1
#>   Injections: 1
#>   Channels: 2
#>   Curves: 2
#>   Sources: 2
#>   Parser: measure-bruker-1d-fid 0.0.1.9004
measure_parser(raw_rec)
#> <measure_parser_declaration>
#>   Parser: measure-bruker-1d-fid 0.0.1.9004
#>   Profile: measure-record v1
#>   Source format: Bruker 1D binary FID (acqus + fid)
#>   Instrument family: Bruker TopSpin / Avance
#>   Source digests: 2
#>   Omitted fields: 5
#>   Assumptions: 4
```

Plot the first 120 ms of the measured real and imaginary FID channels.
Notice the brief lead-in near $`t = 0`$ caused by the Bruker digital
filter (`DECIM = 24`, `DSPFVS = 10`, group delay `61.02` complex points,
~12.7 ms): if left uncorrected, that time delay creates severe
sinusoidal first-order phase roll across the spectrum.

``` r

fid_re <- tibble::as_tibble(raw_rec$curves$.measures[[1L]]) |>
  mutate(channel = "Real (measured FID)")
fid_im <- tibble::as_tibble(raw_rec$curves$.measures[[2L]]) |>
  mutate(channel = "Imaginary (measured FID)")

bind_rows(fid_re, fid_im) |>
  filter(location <= 0.12) |>
  ggplot(aes(x = location * 1000, y = value / 1e6, color = channel)) +
  geom_line(linewidth = 0.35, alpha = 0.85) +
  geom_vline(
    xintercept = 61 * acqus$dwell_s * 1000,
    linetype = "dashed",
    color = "#b45309"
  ) +
  annotate(
    "text",
    x = 61 * acqus$dwell_s * 1000 + 4,
    y = 0.88,
    label = "Group delay (~61 pts / 12.7 ms)",
    hjust = 0,
    size = 3.2,
    color = "#b45309"
  ) +
  scale_color_manual(values = c("#1d4ed8", "#0f766e")) +
  labs(
    title = "Measured Bruker 1D 1H raw FID (Aspirin in CDCl3, 300.13 MHz)",
    subtitle = "First 120 ms of raw time-domain quadrature channels before digital-filter removal",
    x = "Acquisition time (ms)",
    y = "Raw ADC signal (x 10^6, arbitrary units)",
    color = NULL
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")
```

![Measured 300 MHz Bruker 1H raw free induction decay of Aspirin in
CDCl3 over the first 120 milliseconds, showing both real and imaginary
quadrature channels and the initial 12.7 millisecond digital-filter
group-delay onset.](howto-nmr-fid_files/figure-html/plot-fid-1.png)

## 2. Digital-filter removal, FFT, phasing, and baseline correction

[`measure_process_nmr_fid()`](https://jameshwade.github.io/measure/dev/reference/measure_process_nmr_fid.md)
executes the seven-stage pipeline—Bruker digital-filter group-delay
removal, exponential apodization (`lb_hz = 0.3 Hz`), zero-filling to
`32,768` complex points, complex FFT with exact Bruker ppm axis
calibration, ACME-style minimum-entropy auto-phasing, polynomial edge
baseline subtraction, and optional chemical-shift referencing—recording
every decision in `$provenance` and hashing them into
`$decision_sha256`.

``` r

res_unphased <- suppressWarnings(
  measure_process_nmr_fid(
    raw_rec,
    acqus = acqus,
    window = "exponential",
    lb_hz = 0.3,
    zf_size = 32768L,
    phase_method = "none"
  )
)

res_auto <- measure_process_nmr_fid(
  raw_rec,
  acqus = acqus,
  window = "exponential",
  lb_hz = 0.3,
  zf_size = 32768L,
  phase_method = "auto",
  baseline_method = "polynomial"
)
res_auto
#> <measure_nmr_fid_result>
#>   Nucleus: 1H | Solvent: CDCl3 | Points: 32768 (15.478 to -0.479 ppm)
#>   Phase: auto (ph0=-45.30 deg, ph1=-59.29 deg) | Window: exponential (lb=0.3 Hz)
#>   Decision SHA-256: 3e4b671256878268d61d65f3247e17be0ca6f0c860c03a6c84f8185ccca07839
tidy(res_auto)
#> # A tibble: 7 × 3
#>   step_order stage                      summary                                 
#>        <int> <chr>                      <chr>                                   
#> 1          1 digital_filter_removal     remove=TRUE, method=bruker_fsh, grpdly=…
#> 2          2 apodization                window=exponential, lb_hz=0.3, first_po…
#> 3          3 zero_filling               zf_size=32768 (from 8129 post-filter co…
#> 4          4 fft_and_axis_calibration   SFO1=300.132251 MHz, BF1=300.130000 MHz…
#> 5          5 phase_correction           method=auto, ph0=-45.3033 deg, ph1=-59.…
#> 6          6 baseline_correction        method=polynomial                       
#> 7          7 chemical_shift_referencing shift=+0.000000 ppm
```

Compare the unphased FFT (dispersive wings and inverted peaks) against
the automatically phased, baseline-corrected 300 MHz ¹H spectrum across
the aromatic region (`6.8` to `8.4` ppm), where Aspirin’s four aromatic
multiplets (`H-6` doublet, `H-4` triplet, `H-5` triplet overlapping
residual `CHCl3`, and `H-3` doublet) resolve cleanly.

``` r

lbl_unphased <- "Unphased FFT (phase_method = 'none')"
lbl_phased <- sprintf(
  "Auto-phased + polynomial baseline (ph0 = %.1f deg, ph1 = %.1f deg)",
  res_auto$decisions$ph0_deg,
  res_auto$decisions$ph1_deg
)

spec_comp <- bind_rows(
  tibble::as_tibble(res_unphased$spectrum) |>
    mutate(stage = lbl_unphased),
  tibble::as_tibble(res_auto$spectrum) |>
    mutate(stage = lbl_phased)
) |>
  mutate(stage = factor(stage, levels = c(lbl_unphased, lbl_phased))) |>
  filter(location >= 6.85, location <= 8.35)

ggplot(spec_comp, aes(x = location, y = value / 1e8)) +
  geom_hline(yintercept = 0, color = "#cbd5e1", linewidth = 0.3) +
  geom_line(color = "#0f172a", linewidth = 0.45) +
  facet_wrap(~stage, ncol = 1, scales = "free_y") +
  scale_x_reverse() +
  labs(
    title = "Aspirin 1H aromatic region: unphased vs phased FFT",
    subtitle = "300.13 MHz Bruker FID processed with digital-filter removal, 0.3 Hz LB, and 32k zero-fill",
    x = "Chemical shift (ppm)",
    y = "Real intensity (x 10^8, arbitrary units)"
  ) +
  theme_minimal(base_size = 11)
```

![Two-panel comparison of the aromatic 6.85 to 8.35 ppm region of the
300 MHz 1H NMR spectrum of Aspirin in CDCl3: top panel shows the
unphased real FFT with dispersive wings and negative lobes, bottom panel
shows the automatically phased and polynomial-baseline-corrected
absorption spectrum resolving the H-6 doublet, H-4 triplet, H-5 plus
CHCl3 multiplet, and H-3
doublet.](howto-nmr-fid_files/figure-html/plot-aromatic-1.png)

## 3. Replayable manual analyst phase override and region integrals

Every analyst adjustment—such as entering an explicit manual
`(ph0, ph1)` pair or anchoring the pivot to the acetyl `CH3` singlet at
`2.294 ppm`—replays deterministically and emits a distinct
`decision_sha256` digest so reviewers can tell immediately which
spectrum came from which phase decision.

``` r

res_manual_ref <- measure_process_nmr_fid(
  raw_rec,
  acqus = acqus,
  window = "exponential",
  lb_hz = 0.3,
  zf_size = 32768L,
  phase_method = "manual",
  ph0 = -44.72,
  ph1 = -60.05,
  baseline_method = "polynomial"
)

res_manual_tilted <- measure_process_nmr_fid(
  raw_rec,
  acqus = acqus,
  window = "exponential",
  lb_hz = 0.3,
  zf_size = 32768L,
  phase_method = "manual",
  ph0 = -24.72,
  ph1 = -60.05,
  baseline_method = "polynomial"
)

tibble::tibble(
  run = c("Auto phase", "Manual replay (nmrglue oracle)", "Manual override (+20 deg ph0)"),
  ph0_deg = c(
    res_auto$decisions$ph0_deg,
    res_manual_ref$decisions$ph0_deg,
    res_manual_tilted$decisions$ph0_deg
  ),
  ph1_deg = c(
    res_auto$decisions$ph1_deg,
    res_manual_ref$decisions$ph1_deg,
    res_manual_tilted$decisions$ph1_deg
  ),
  decision_sha256 = substr(
    c(
      res_auto$decision_sha256,
      res_manual_ref$decision_sha256,
      res_manual_tilted$decision_sha256
    ),
    1L,
    12L
  )
)
#> # A tibble: 3 × 4
#>   run                            ph0_deg ph1_deg decision_sha256
#>   <chr>                            <dbl>   <dbl> <chr>          
#> 1 Auto phase                       -45.3   -59.3 3e4b67125687   
#> 2 Manual replay (nmrglue oracle)   -44.7   -60.0 a7a907080798   
#> 3 Manual override (+20 deg ph0)    -24.7   -60.0 5e39166c0f84
```

``` r

lbl_ref <- paste0("Manual replay (", substr(res_manual_ref$decision_sha256, 1, 8), ")")
lbl_tilt <- paste0("+20 deg ph0 override (", substr(res_manual_tilted$decision_sha256, 1, 8), ")")

ch3_df <- bind_rows(
  tibble::as_tibble(res_manual_ref$spectrum) |> mutate(run = lbl_ref),
  tibble::as_tibble(res_manual_tilted$spectrum) |> mutate(run = lbl_tilt)
) |>
  mutate(run = factor(run, levels = c(lbl_ref, lbl_tilt))) |>
  filter(location >= 2.20, location <= 2.38)

ggplot(ch3_df, aes(x = location, y = value / 1e9, color = run)) +
  geom_hline(yintercept = 0, color = "#cbd5e1", linewidth = 0.3) +
  geom_line(linewidth = 0.6) +
  scale_x_reverse() +
  scale_color_manual(values = c("#1d4ed8", "#dc2626")) +
  labs(
    title = "Replayable manual phase override on the Aspirin acetyl CH3 singlet",
    subtitle = "Each phase decision replays identically and changes decision_sha256",
    x = "Chemical shift (ppm)",
    y = "Real intensity (x 10^9, arbitrary units)",
    color = NULL
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")
```

![Overlay of the Aspirin acetyl CH3 singlet near 2.29 ppm comparing the
correctly phased manual replay (symmetric absorption lineshape) against
an explicit +20 degree ph0 override showing dispersive asymmetry, with
both 12-character decision SHA-256 digests
noted.](howto-nmr-fid_files/figure-html/plot-replay-1.png)

Finally, verify relative proton stoichiometry by normalizing
endpoint-baseline trapezoidal integrals to the `3.00 H` acetyl `CH3`
singlet (`2.18`–`2.42` ppm). The independent Python `nmrglue` oracle
(`tools/nmr/reference-fid.py`) matches these values to four decimal
places:

``` r

trap_ep <- function(spec, lo, hi) {
  sub <- spec |> filter(location >= lo, location <= hi) |> arrange(location)
  bl <- sub$value[1L] +
    (sub$value[nrow(sub)] - sub$value[1L]) *
      (sub$location - sub$location[1L]) /
      (sub$location[nrow(sub)] - sub$location[1L])
  y <- sub$value - bl
  sum(0.5 * (y[-1L] + y[-length(y)]) * diff(sub$location))
}

regions <- tibble::tribble(
  ~region, ~lo_ppm, ~hi_ppm, ~assignment,
  "H-6", 7.95, 8.15, "1H doublet ortho to COOH",
  "H-4", 7.44, 7.62, "1H triplet para to OAc",
  "H-5 + CHCl3", 7.18, 7.38, "1H triplet + residual CDCl3",
  "H-3", 6.98, 7.16, "1H doublet ortho to OAc",
  "Acetyl CH3", 2.18, 2.42, "3H singlet (normalization anchor)"
)

regions |>
  rowwise() |>
  mutate(raw_area = trap_ep(res_manual_ref$spectrum, lo_ppm, hi_ppm)) |>
  ungroup() |>
  mutate(relative_h = round(3 * raw_area / raw_area[region == "Acetyl CH3"], 3)) |>
  select(region, lo_ppm, hi_ppm, relative_h, assignment)
#> # A tibble: 5 × 5
#>   region      lo_ppm hi_ppm relative_h assignment                       
#>   <chr>        <dbl>  <dbl>      <dbl> <chr>                            
#> 1 H-6           7.95   8.15      0.916 1H doublet ortho to COOH         
#> 2 H-4           7.44   7.62      0.954 1H triplet para to OAc           
#> 3 H-5 + CHCl3   7.18   7.38      1.04  1H triplet + residual CDCl3      
#> 4 H-3           6.98   7.16      0.942 1H doublet ortho to OAc          
#> 5 Acetyl CH3    2.18   2.42      3     3H singlet (normalization anchor)
```

Note that the `7.18`–`7.38` ppm region integrates slightly above
`1.00 H` (`1.037 H`) because residual `CHCl3` at `7.26 ppm` overlaps the
`H-5` triplet—a real physical overlap that downstream structure
verification should inspect explicitly rather than drop silently.
