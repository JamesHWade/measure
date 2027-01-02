# How-to: report a referenced 1D NMR spectrum

How far off is the chemical-shift axis of a measured 400 MHz ¹H NMR
spectrum, what are the coupling spacings of its acyl α-CH₂ triplet, and
how do its relative integrals compare across functional regions? In the
public-domain potato-chip extract spectrum (`PCRF.jdx`, CDCl₃, 399.7822
MHz), the tetramethylsilane (TMS) signal sits at **−0.016397 ppm**
before referencing. Shifting the axis by **+0.016397 ppm (+6.56 Hz)**
puts TMS at 0.000000 ppm, centers the acyl α-CH₂ triplet at **2.309
ppm** ($`J = 7.60`$ and $`7.20`$ Hz), and gives a baseline-corrected
α-CH₂ / glycerol *sn*-1,3 CH₂ integral ratio of **1.497** (theoretical
6H / 4H triglyceride ratio = 1.500). The workflow below reproduces every
number directly from the JCAMP-DX acquisition file.

``` r

library(measure)
library(recipes)
library(dplyr)
library(ggplot2)
```

## Read the measured 1D ¹H NMR spectrum

The package includes `PCRF.jdx` from `readJDX` 0.6.4, a public-domain
400 MHz JEOL `DELTA2_NMR` ¹H NMR spectrum of a reduced-fat potato chip
lipid extract in deuterated chloroform (`CHLOROFORM-D`), recorded on
November 22, 2016 by Bryan Hanson (DePauw NMR). The file stores the real
and imaginary channels in a JCAMP-DX 6.00 `NTUPLES` block using IUPAC
ASDF (`SQZ`/`DIF`/`DUP`) compression across 7,014 points in descending
ppm order (6.189 down to −0.826 ppm). [Original JCAMP-DX
file](https://github.com/cran/readJDX/blob/826b309044ab504da1b93538910fd5472c0244f2/inst/extdata/PCRF.jdx)

``` r

path <- system.file("extdata", "PCRF.jdx", package = "measure", mustWork = TRUE)
record <- measure_read_jcamp(
  path,
  sample_id = "pcrf-extract",
  injection_id = "nmr-2016-11-22",
  channel_id = "1h-nmr",
  curve_id = "pcrf-1h-real",
  source_id = "PCRF.jdx"
)
digest <- record$sources$source_sha256[[1]]
stopifnot(digest == "ec4bab2b5f8fdd1949918162af4bf46ecf9a4377735f1aafed7fe79e1fe70bea")

headers <- measure_jcamp_headers(path)
freq_mhz <- as.numeric(headers$value[headers$label == ".OBSERVE FREQUENCY"])
headers |>
  filter(
    label %in%
      c(
        "TITLE",
        "OWNER",
        ".OBSERVE NUCLEUS",
        ".OBSERVE FREQUENCY",
        ".SOLVENT NAME"
      )
  )
```

    ## # A tibble: 5 × 2
    ##   label              value                          
    ##   <chr>              <chr>                          
    ## 1 TITLE              Reduced Fat Potato Chip Extract
    ## 2 OWNER              Public Domain                  
    ## 3 .OBSERVE FREQUENCY 3.9978219837825E+02            
    ## 4 .OBSERVE NUCLEUS   ^1H                            
    ## 5 .SOLVENT NAME      CHLOROFORM-D

## Reference the chemical-shift axis to TMS and mask an excluded region

Locate the TMS reference peak inside the declared search window
`[-0.15, 0.15]` ppm, then shift the entire axis with
[`step_measure_calibrate_x()`](https://jameshwade.github.io/measure/dev/reference/step_measure_calibrate_x.md).
Mask the `[1.52, 1.68]` ppm region (overlapping residual moisture and
β-CH₂ envelope) using `step_measure_exclude(..., mode = "mask")`. Unlike
`mode = "remove"`, masking keeps the exact coordinates with `NA_real_`
values so downstream integration refuses to silently bridge across the
excluded interval.

``` r

find_reference_shift <- function(signal, window = c(-0.15, 0.15), target = 0) {
  sub <- signal[
    signal$location >= window[1L] &
      signal$location <= window[2L] &
      is.finite(signal$value),
  ]
  if (nrow(sub) == 0L) {
    return(NA_real_)
  }
  target - sub$location[which.max(sub$value)]
}

raw_spectrum <- record$curves$.measures[[1L]]
shift_ppm <- find_reference_shift(raw_spectrum)
excluded_window <- c(1.52, 1.68)

sample_df <- tibble(
  sample_id = record$samples$sample_id,
  spectrum = record$curves$.measures
)

nmr_recipe <- recipe(~., data = sample_df) |>
  update_role(sample_id, new_role = "id") |>
  step_measure_calibrate_x(
    calibration = function(x) x + shift_ppm,
    measures = "spectrum"
  ) |>
  step_measure_exclude(
    ranges = list(excluded_window),
    mode = "mask",
    measures = "spectrum"
  ) |>
  prep()

processed <- bake(nmr_recipe, new_data = NULL)
spectrum <- processed$spectrum[[1L]]

c(
  tms_before_ppm = -shift_ppm,
  shift_applied_ppm = shift_ppm,
  shift_applied_hz = shift_ppm * freq_mhz
)
```

    ##    tms_before_ppm shift_applied_ppm  shift_applied_hz 
    ##       -0.01639661        0.01639661        6.55507282

Inspect the TMS peak before and after applying the declared shift on a
common reversed ppm axis. Look for the dashed unreferenced apex to the
right of zero moving onto the vertical reference line at `0.000 ppm`.

``` r

tms_compare <- bind_rows(
  as_tibble(raw_spectrum) |>
    filter(between(location, -0.07, 0.07)) |>
    mutate(stage = "Before referencing"),
  as_tibble(spectrum) |>
    filter(between(location, -0.07, 0.07)) |>
    mutate(stage = "After referencing (TMS = 0 ppm)")
)

tms_plot <- ggplot(
  tms_compare,
  aes(location, value, colour = stage, linetype = stage)
) +
  geom_vline(xintercept = 0, colour = "#555555", linewidth = 0.4) +
  geom_line(linewidth = 0.75) +
  scale_x_reverse() +
  scale_colour_manual(
    values = c(
      "Before referencing" = "#AA4619",
      "After referencing (TMS = 0 ppm)" = "#006A78"
    )
  ) +
  scale_linetype_manual(
    values = c(
      "Before referencing" = "dashed",
      "After referencing (TMS = 0 ppm)" = "solid"
    )
  ) +
  labs(
    x = "Chemical shift (ppm, 1H, 399.78 MHz)",
    y = "Measured intensity (arbitrary units)",
    colour = NULL,
    linetype = NULL,
    title = "TMS chemical-shift referencing (+0.0164 ppm)"
  ) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")
tms_plot
```

![Measured 1H NMR intensity around 0 ppm on a reversed chemical-shift
axis. The dashed unreferenced TMS peak at minus 0.0164 ppm shifts by
plus 0.0164 ppm so the solid referenced peak aligns with the vertical
line at 0 ppm.](howto-nmr-1d_files/figure-html/tms-plot-1.png)

## Inspect the full spectrum, regions, and masked gap

Look across the referenced spectrum from 6.2 down to −0.8 ppm. The three
teal-shaded windows mark the glycerol *sn*-1,3 CH₂ doublets of doublets
(4.06–4.38 ppm), the bis-allylic CH₂ triplet (2.68–2.86 ppm), and the
acyl α-CH₂ triplet (2.22–2.40 ppm). The warm-shaded band at 1.52–1.68
ppm leaves an explicit gap in the plotted line where observations were
masked to `NA`.

``` r

regions <- list(
  glycerol_ch2 = c(4.06, 4.38),
  bis_allylic = c(2.68, 2.86),
  alpha_ch2 = c(2.22, 2.40)
)
region_boxes <- tibble(
  region = names(regions),
  xmin = vapply(regions, `[[`, numeric(1), 1L),
  xmax = vapply(regions, `[[`, numeric(1), 2L)
)

overview_plot <- ggplot(as_tibble(spectrum), aes(location, value)) +
  annotate(
    "rect",
    xmin = excluded_window[1L],
    xmax = excluded_window[2L],
    ymin = -Inf,
    ymax = Inf,
    fill = "#F3D6C9",
    alpha = 0.75
  ) +
  geom_rect(
    data = region_boxes,
    aes(xmin = xmin, xmax = xmax, ymin = -Inf, ymax = Inf),
    inherit.aes = FALSE,
    fill = "#B8DCD8",
    alpha = 0.55
  ) +
  geom_line(colour = "#006A78", linewidth = 0.5, na.rm = FALSE) +
  scale_x_reverse() +
  labs(
    x = "Chemical shift (ppm, 1H, CDCl3)",
    y = "Measured intensity (arbitrary units)",
    title = "Referenced 1H NMR spectrum with integration windows and masked interval",
    subtitle = "Teal: integrated windows; sand: masked [1.52, 1.68] ppm exclusion gap"
  ) +
  theme_minimal(base_size = 11)
overview_plot
```

![Full referenced 1H NMR spectrum from 6.2 down to minus 0.8 ppm on a
reversed axis. Three teal integration windows isolate peaks at 4.06 to
4.38, 2.68 to 2.86, and 2.22 to 2.40 ppm, while a masked region from
1.52 to 1.68 ppm leaves a visible break in the
trace.](howto-nmr-1d_files/figure-html/overview-1.png)

## Compute region integrals and multiplet spacings

In each declared window, sort observations by increasing ppm so the
trapezoidal rule is invariant to acquisition direction, subtract the
straight line connecting the first and last observed readings, and
integrate via
[`step_measure_integrals()`](https://jameshwade.github.io/measure/dev/reference/step_measure_integrals.md).
Because `PCRF.jdx` sits on a slight negative offset (near −0.0005
arbitrary units), subtracting the endpoint baseline lifts the baseline
to zero and produces a larger, more accurate net integral than raw
integration.

``` r

extract_window <- function(signal, limits) {
  sub <- as_tibble(signal) |>
    filter(between(location, limits[1L], limits[2L])) |>
    arrange(location)
  if (nrow(sub) < 2L || anyNA(sub$value)) {
    return(NULL)
  }
  sub$baseline <- with(
    sub,
    approx(range(location), c(first(value), last(value)), location)$y
  )
  sub$corrected <- sub$value - sub$baseline
  sub
}

measure_region <- function(signal, limits) {
  trace <- extract_window(signal, limits)
  if (is.null(trace)) {
    return(tibble(
      n_points = NA_integer_,
      apex_ppm = NA_real_,
      net_area = NA_real_,
      n_peaks = NA_integer_,
      spacings_hz = NA_character_
    ))
  }
  corr <- new_measure_tbl(trace$location, trace$corrected)
  df_w <- tibble(signal = new_measure_list(list(corr)))

  area <- recipe(~., data = df_w) |>
    step_measure_integrals(
      regions = list(win = limits),
      measures = "signal",
      prefix = "area_"
    ) |>
    prep() |>
    bake(new_data = df_w) |>
    pull(area_win)

  pks <- recipe(~., data = df_w) |>
    step_measure_peaks_detect(
      measures = "signal",
      min_height = 0.015,
      min_prominence = 0.008
    ) |>
    prep() |>
    bake(new_data = df_w) |>
    pull(.peaks) |>
    (\(x) x[[1L]])()

  spacings <- if (nrow(pks) >= 2L) {
    paste(sprintf("%.2f", diff(sort(pks$location)) * freq_mhz), collapse = ", ")
  } else {
    NA_character_
  }

  tibble(
    n_points = nrow(trace),
    apex_ppm = trace$location[which.max(trace$value)],
    net_area = area[[1L]],
    n_peaks = nrow(pks),
    spacings_hz = spacings
  )
}

region_table <- bind_rows(
  lapply(names(regions), function(nm) {
    bind_cols(
      tibble(
        region = nm,
        low_ppm = regions[[nm]][1L],
        high_ppm = regions[[nm]][2L]
      ),
      measure_region(spectrum, regions[[nm]])
    )
  })
) |>
  mutate(
    rel_to_glycerol_4h = 4 * net_area / net_area[region == "glycerol_ch2"]
  )

region_table
```

    ## # A tibble: 3 × 9
    ##   region       low_ppm high_ppm n_points apex_ppm net_area n_peaks spacings_hz  
    ##   <chr>          <dbl>    <dbl>    <int>    <dbl>    <dbl>   <int> <chr>        
    ## 1 glycerol_ch2    4.06     4.38      320     4.29  0.00212       8 6.00, 6.00, …
    ## 2 bis_allylic     2.68     2.86      180     2.77  0.00178       3 6.00, 6.40   
    ## 3 alpha_ch2       2.22     2.4       180     2.31  0.00318       3 7.60, 7.20   
    ## # ℹ 1 more variable: rel_to_glycerol_4h <dbl>

Normalizing the glycerol *sn*-1,3 CH₂ region (`4.06–4.38 ppm`) to 4
protons yields **5.99 H** for the acyl α-CH₂ triplet (`2.22–2.40 ppm`,
expected 6 H in a triglyceride) and **3.35 H** for the bis-allylic CH₂
triplet (`2.68–2.86 ppm`, reflecting polyunsaturated fatty-acid chains).

## Deconvolve the overlapping acyl α-CH₂ triplet

Zoom into `2.22–2.40 ppm` and fit three Lorentzian components using
`step_measure_peaks_deconvolve(model = "lorentzian")`. The measured
points follow the summed Lorentzian model closely ($`R^2 = 0.985`$); the
small residual on the inner shoulders reflects overlapping *sn*-1,3 and
*sn*-2 acyl chains in this natural lipid extract.

``` r

alpha_trace <- extract_window(spectrum, regions$alpha_ch2)
alpha_df <- tibble(
  signal = new_measure_list(list(
    new_measure_tbl(alpha_trace$location, alpha_trace$corrected)
  ))
)
alpha_pks <- recipe(~., data = alpha_df) |>
  step_measure_peaks_detect(
    measures = "signal",
    min_height = 0.02,
    min_prominence = 0.01
  ) |>
  step_measure_peaks_deconvolve(model = "lorentzian", measures = "signal") |>
  prep() |>
  bake(new_data = alpha_df) |>
  pull(.peaks) |>
  (\(x) x[[1L]])()

lorentz_model <- lorentzian_peak_model()
grid_ppm <- alpha_trace$location
components <- bind_rows(lapply(seq_len(nrow(alpha_pks)), function(i) {
  tibble(
    location = grid_ppm,
    fitted = peak_model_value(lorentz_model, grid_ppm, alpha_pks$fit_params[[i]]),
    component = sprintf("Lorentzian %d (%.3f ppm)", i, alpha_pks$location[i])
  )
}))
summed_fit <- components |>
  group_by(location) |>
  summarise(fitted = sum(fitted), .groups = "drop")

deconv_plot <- ggplot(alpha_trace, aes(location, corrected)) +
  geom_point(colour = "#222222", size = 0.9, alpha = 0.7) +
  geom_line(
    data = components,
    aes(y = fitted, group = component),
    colour = "#AA4619",
    linetype = "dashed",
    linewidth = 0.55
  ) +
  geom_line(
    data = summed_fit,
    aes(y = fitted),
    colour = "#006A78",
    linewidth = 0.85
  ) +
  scale_x_reverse() +
  labs(
    x = "Chemical shift (ppm, 1H, referenced to TMS)",
    y = "Baseline-corrected intensity (arbitrary units)",
    title = "Acyl alpha-CH2 triplet (J = 7.60, 7.20 Hz; Lorentzian R^2 = 0.985)",
    subtitle = "Points: measured readings; solid teal: summed fit; dashed: individual Lorentzian lines"
  ) +
  theme_minimal(base_size = 11)
deconv_plot
```

![Zoomed 1H NMR acyl alpha-CH2 triplet between 2.40 and 2.22 ppm on a
reversed axis. Dark measured readings match the solid teal summed
Lorentzian model closely, with three dashed individual Lorentzian
components centered at 2.327, 2.309, and 2.290
ppm.](howto-nmr-1d_files/figure-html/deconv-1.png)

``` r

alpha_pks |>
  select(peak_id, location, height, area, fit_r_squared, purity) |>
  mutate(rel_area = area / area[1L])
```

    ## # A tibble: 3 × 7
    ##   peak_id location height     area fit_r_squared purity rel_area
    ##     <int>    <dbl>  <dbl>    <dbl>         <dbl>  <dbl>    <dbl>
    ## 1       1     2.29 0.0566 0.000633         0.985  0.858     1   
    ## 2       2     2.31 0.108  0.00133          0.985  0.951     2.09
    ## 3       3     2.33 0.0572 0.000640         0.985  0.857     1.01

## Verify against the independent oracle and edge cases

An independent 60-digit Python calculation (`tools/nmr/reference-1d.py`)
decodes `PCRF.jdx` directly from raw file bytes and checks the TMS
shift, peak positions, and endpoint-baseline integrals. The assertions
below confirm agreement within `1e-12`, verify ascending/descending
order invariance, confirm that a missing reference peak returns `NA`,
verify that integrating across the masked `[1.52, 1.68]` ppm interval
returns `NA` instead of silently bridging the gap, and verify that a
clipped flat-topped peak is counted once at its midpoint.

``` r

# 1. Exact agreement with the 60-digit Python oracle
stopifnot(
  abs(shift_ppm - 0.016396610080) < 1e-11,
  abs(region_table$net_area[region_table$region == "alpha_ch2"] - 0.003177626096829) < 1e-12,
  abs(region_table$net_area[region_table$region == "bis_allylic"] - 0.001778720058202) < 1e-12,
  abs(region_table$net_area[region_table$region == "glycerol_ch2"] - 0.002122012174032) < 1e-12
)

# 2. Replay the prepped recipe on an ascending-ppm copy of the spectrum
ascending_df <- tibble(
  sample_id = "pcrf-ascending",
  spectrum = new_measure_list(list(
    new_measure_tbl(rev(raw_spectrum$location), rev(raw_spectrum$value))
  ))
)
ascending_spec <- bake(nmr_recipe, new_data = ascending_df)$spectrum[[1L]]
stopifnot(
  abs(
    measure_region(ascending_spec, regions$alpha_ch2)$net_area -
      region_table$net_area[region_table$region == "alpha_ch2"]
  ) < 1e-12
)

# 3. Missing reference peak fails explicitly as NA
no_tms <- new_measure_tbl(
  raw_spectrum$location[raw_spectrum$location >= 1.0],
  raw_spectrum$value[raw_spectrum$location >= 1.0]
)
stopifnot(is.na(find_reference_shift(no_tms)))

# 4. Excluded interval overlapping an integration window returns NA_real_
bridged_area <- recipe(~., data = processed) |>
  update_role(sample_id, new_role = "id") |>
  step_measure_integrals(
    regions = list(over_masked_gap = c(1.45, 1.75)),
    measures = "spectrum",
    prefix = "area_"
  ) |>
  prep() |>
  bake(new_data = NULL) |>
  pull(area_over_masked_gap)
stopifnot(is.na(bridged_area))

# 5. Clipped flat-topped peak is counted once at its midpoint
clipped <- alpha_trace$corrected
apex_i <- which.max(clipped)
clipped[(apex_i - 1L):(apex_i + 1L)] <- clipped[apex_i] * 0.85
clipped_df <- tibble(
  signal = new_measure_list(list(new_measure_tbl(alpha_trace$location, clipped)))
)
clipped_pks <- recipe(~., data = clipped_df) |>
  step_measure_peaks_detect(
    measures = "signal",
    min_height = 0.02,
    min_prominence = 0.01
  ) |>
  prep() |>
  bake(new_data = clipped_df) |>
  pull(.peaks) |>
  (\(x) x[[1L]])()
stopifnot(nrow(clipped_pks) == 3L)
```

## Export the measurement with provenance

Bundle the processed spectrum, source SHA-256 provenance, region table,
and plots using
[`measure_results()`](https://jameshwade.github.io/measure/dev/reference/measure_results.md)
and
[`render_measure_report()`](https://jameshwade.github.io/measure/dev/reference/render_measure_report.md).

``` r

results <- measure_results(
  processed,
  measures = "spectrum",
  id_cols = "sample_id",
  source_record = record
)
class(results) <- c("nmr_1d_results", class(results))
results$tms_plot <- tms_plot
results$overview_plot <- overview_plot
results$deconv_plot <- deconv_plot
results$regions <- region_table
results$summary <- tibble::tribble(
  ~Field, ~Value,
  "Source", basename(path),
  "SHA-256", digest,
  "Nucleus / solvent / frequency", sprintf("1H / CDCl3 / %.4f MHz", freq_mhz),
  "Reference convention", "TMS set to 0.000000 ppm (search [-0.15, 0.15] ppm)",
  "Shift applied", sprintf("%+.6f ppm (%+.2f Hz)", shift_ppm, shift_ppm * freq_mhz),
  "Masked exclusion interval", sprintf("%.2f–%.2f ppm (mode = 'mask', NA retained)", excluded_window[1L], excluded_window[2L]),
  "Integral ratio (alpha-CH2 / glycerol-CH2)", sprintf("%.4f (theoretical 6H/4H = 1.5000)", region_table$net_area[region_table$region == "alpha_ch2"] / region_table$net_area[region_table$region == "glycerol_ch2"])
)

measure_report_sections.nmr_1d_results <- function(x, ...) {
  list(
    Summary = x$summary,
    `Region integrals` = x$regions,
    `TMS referencing` = x$tms_plot,
    `Full spectrum` = x$overview_plot,
    `Triplet deconvolution` = x$deconv_plot
  )
}
```

To save the report, install the `quarto` R package and the Quarto CLI.

``` r

render_measure_report(
  results,
  "pcrf-1h-nmr-report.html",
  title = "Referenced 1H NMR analysis of PCRF.jdx",
  open = FALSE
)
```

## Which NMR files can I use with measure?

The JEOL instrument exported `PCRF.jdx` as a processed 1D spectrum.
[`measure_read_jcamp()`](https://jameshwade.github.io/measure/dev/reference/measure_read_jcamp.md)
reads that export. All the NMR functions in this guide and the two
Bruker examples below come with `measure`. You don’t need a technique
pack.

- For a **processed 1D spectrum**, look up residual solvent shifts with
  [`measure_nmr_solvent_shifts()`](https://jameshwade.github.io/measure/dev/reference/measure_nmr_solvent_shifts.md).
  To group lines into multiplets and estimate first-order couplings in
  Hz, use
  [`measure_nmr_extract_multiplets()`](https://jameshwade.github.io/measure/dev/reference/measure_nmr_extract_multiplets.md).
  It chooses integration bounds around each group. Here we used
  [`step_measure_integrals()`](https://jameshwade.github.io/measure/dev/reference/step_measure_integrals.md)
  to compare three fixed regions.
- For a **raw Bruker 1D free induction decay (FID)**, read `fid` and
  `acqus` with
  [`measure_read_bruker_fid()`](https://jameshwade.github.io/measure/dev/reference/measure_read_bruker_fid.md).
  The [aspirin FID
  guide](https://jameshwade.github.io/measure/dev/articles/howto-nmr-fid.md)
  uses
  [`measure_process_nmr_fid()`](https://jameshwade.github.io/measure/dev/reference/measure_process_nmr_fid.md)
  to apply a window, Fourier transform the signal and replay phase
  corrections. The reader does not accept raw JEOL or Varian/Agilent
  files.
- For a **processed Bruker 2D plane**,
  [`measure_read_bruker_2d()`](https://jameshwade.github.io/measure/dev/reference/measure_read_bruker_2d.md)
  reads `2rr` or `2rr.gz` with the acquisition and processing
  parameters. The [ibuprofen HSQC
  guide](https://jameshwade.github.io/measure/dev/articles/howto-nmr-2d.md)
  shows how to inspect projections and cross-peaks. The reader does not
  process raw 2D `ser` data.

The 1.497 ratio compares two regions of the extract. It cannot establish
sample purity, and the multiplet estimates still need an analyst to
assign them to a structure. The [NMR
roadmap](https://github.com/JamesHWade/measure/issues/54) tracks
reviewed assignments, raw 2D processing and quantitative NMR (qNMR). The
[`measure.nmr` pack](https://github.com/JamesHWade/measure.nmr)
registers with `measure`. Its workflow for estimating purity by ¹H qNMR
with an internal standard is under development.
