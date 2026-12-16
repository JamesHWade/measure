
<!-- README.md is generated from README.Rmd. Please edit that file -->

# measure <img src="man/figures/logo.png" align="right" height="139" alt="measure hex logo" />

<!-- badges: start -->

[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![R-CMD-check](https://github.com/JamesHWade/measure/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/JamesHWade/measure/actions/workflows/R-CMD-check.yaml)
[![Codecov test
coverage](https://codecov.io/gh/JamesHWade/measure/graph/badge.svg)](https://app.codecov.io/gh/JamesHWade/measure)
<!-- badges: end -->

measure brings analytical instrument data (spectroscopy, chromatography,
mass spectrometry, and other curve-based measurements) into
[tidymodels](https://www.tidymodels.org/).

Instead of preprocessing spectra in ad-hoc scripts before modeling, you
add `step_measure_*()` steps to a
[recipes](https://recipes.tidymodels.org/) pipeline. Parameters learned
from the training set stay inside resampling splits, tunable steps work
directly with [tune](https://tune.tidymodels.org/), and the output comes
back as an ordinary data frame for modeling or reporting.

## Installation

Install the development version from GitHub:

``` r
# install.packages("pak")
pak::pak("JamesHWade/measure")
```

## Example

The built-in `meats_long` dataset contains 215 near-infrared (NIR)
spectra of meat samples paired with measured water, fat, and protein
content (the signal column is named `transmittance` for compatibility
with `modeldata::meats`, though the values are absorbance).

``` r
library(measure)
library(recipes)

data(meats_long)
head(meats_long)
#> # A tibble: 6 × 6
#>      id water   fat protein channel transmittance
#>   <int> <dbl> <dbl>   <dbl>   <int>         <dbl>
#> 1     1  60.5  22.5    16.7       1          2.62
#> 2     1  60.5  22.5    16.7       2          2.62
#> 3     1  60.5  22.5    16.7       3          2.62
#> 4     1  60.5  22.5    16.7       4          2.62
#> 5     1  60.5  22.5    16.7       5          2.62
#> 6     1  60.5  22.5    16.7       6          2.62
```

Convert the long-format curves into measure’s internal representation,
take a smoothed first derivative, apply Standard Normal Variate (SNV)
scaling, and pivot the processed curves back to wide predictor columns:

``` r
rec <- recipe(water + fat + protein ~ ., data = meats_long) |>
  update_role(id, new_role = "id") |>
  step_measure_input_long(transmittance, location = vars(channel)) |>
  step_measure_derivative_gap(gap = 3, segment = 3) |>
  step_measure_snv() |>
  step_measure_output_wide(prefix = "nir_")

prepped <- prep(rec)
#> Dropping 1 list column for wide output: channel
processed <- bake(prepped, new_data = NULL)
processed[1:5, 1:8]
#> # A tibble: 5 × 8
#>      id water   fat protein  nir_06  nir_07  nir_08  nir_09
#>   <int> <dbl> <dbl>   <dbl>   <dbl>   <dbl>   <dbl>   <dbl>
#> 1     1  60.5  22.5    16.7 -0.125  -0.110  -0.0929 -0.0739
#> 2     2  46    40.1    13.5  0.0335  0.0526  0.0750  0.101 
#> 3     3  71     8.4    20.5  0.113   0.121   0.131   0.142 
#> 4     4  72.8   5.9    20.7  0.0782  0.0851  0.0931  0.102 
#> 5     5  58.3  25.5    15.5 -0.130  -0.116  -0.0990 -0.0797
```

Stopping before `step_measure_output_wide()` keeps each processed
spectrum in the `.measures` list column, which makes it easy to inspect
how the pipeline changed the curves:

``` r
library(dplyr)
library(tidyr)
library(ggplot2)

rec_viz <- recipe(water + fat + protein ~ ., data = meats_long) |>
  update_role(id, new_role = "id") |>
  step_measure_input_long(transmittance, location = vars(channel)) |>
  step_measure_derivative_gap(gap = 3, segment = 3) |>
  step_measure_snv()

processed_long <- bake(prep(rec_viz), new_data = NULL)

sample_ids <- unique(meats_long$id)[1:10]

raw_plot <- meats_long |>
  filter(id %in% sample_ids) |>
  transmute(
    sample_id = id,
    location = channel,
    value = transmittance,
    stage = "Raw absorbance"
  )

processed_plot <- processed_long |>
  filter(id %in% sample_ids) |>
  transmute(sample_id = id, .measures) |>
  unnest(.measures) |>
  mutate(stage = "Gap 1st derivative + SNV")

plot_data <- bind_rows(raw_plot, processed_plot) |>
  mutate(
    stage = factor(
      stage,
      levels = c("Raw absorbance", "Gap 1st derivative + SNV")
    )
  )

ggplot(plot_data, aes(location, value, group = sample_id)) +
  geom_line(colour = "#0072B2", alpha = 0.55, linewidth = 0.4) +
  facet_wrap(vars(stage), ncol = 1, scales = "free_y") +
  labs(x = "Spectrometer channel", y = NULL) +
  theme_minimal(base_size = 12) +
  theme(
    plot.background = element_rect(fill = "white", colour = NA),
    panel.grid.minor = element_blank()
  )
```

<div class="figure">

<img src="man/figures/README-visualization-1.png" alt="Two stacked line plots of spectrometer channel versus signal for ten meat samples. The top panel shows raw absorbance curves with broad baseline offsets; the bottom panel shows the gap first derivatives after SNV scaling, centered around zero with sharper spectral features." width="100%" />
<p class="caption">

Ten NIR spectra from meats_long before and after a gap first derivative
and SNV scaling.
</p>

</div>

## What’s in the package

measure includes over 100 recipe steps and analysis functions. The
[function
reference](https://jameshwade.github.io/measure/dev/reference/index.html)
lists everything; here is how the package is organized:

- Signal preprocessing: baseline correction (ALS, polynomial, SNIP,
  rolling ball, airPLS, arPLS, morphological), smoothing and derivatives
  (moving average, Gaussian, median, Savitzky-Golay, wavelet, Fourier,
  gap derivatives), scatter correction (SNV, MSC, EMSC, OSC), sample
  normalization, variable scaling, region trimming and resampling, and
  chromatogram alignment (shift, DTW, PTW, COW).
- Peaks and features: peak detection, integration, filtering, and
  deconvolution (`step_measure_peaks_*()`), plus region integrals, peak
  ratios, moments, and binning.
- Calibration, QC, and method validation: weighted calibration curves
  (`measure_calibration_fit()`), single-analyte LC/GC batch quantitation
  (`measure_quantify_batch()`), drift and batch correction, LOD/LOQ,
  precision and accuracy, Bland-Altman, Deming and Passing-Bablok
  regression, ISO GUM uncertainty budgets, control charts, and ICH Q2 /
  bioanalytical acceptance criteria.
- Structured records and multi-dimensional signals: `measure_record()`,
  `measure_acquisition()`, and n-dimensional measurement tables for
  keeping raw 1D curves, 2D arrays (such as LC-DAD or EEM), and ragged
  MS scans tied to sample metadata and source files, along with JCAMP-DX
  import and export.

### LC method development

Which peak is tallest? In these two simulated HPLC runs, it’s the second
peak in sample 9 and the fourth in sample 17.

``` r
traces <- hplc_chromatograms |>
  filter(sample_id %in% c(9, 17))

chromatograms <- ggplot(traces, aes(time_min, absorbance_mAU)) +
  geom_line(linewidth = 0.6) +
  facet_wrap(~sample_id, ncol = 1, labeller = as_labeller(\(x) paste("Sample", x))) +
  labs(x = "Retention time (minutes)", y = "Absorbance (mAU)")
chromatograms
```

<img src="man/figures/README-chromatograms-1.png" alt="Two simulated HPLC chromatograms show absorbance in mAU over 15 minutes. The same five peaks appear in each. The tallest is theobromine at 4.2 minutes in sample 9 and epicatechin at 9.1 minutes in sample 17." width="100%" />

Theobromine still comes off the column at about 4.2 minutes and
epicatechin at about 9.1 minutes. Change the solvent gradient, though,
and even the order can change.

You can use scouting runs to predict when each compound will reach the
detector and how wide its peak will be. [Will these peaks
separate?](https://jameshwade.github.io/measure/dev/articles/lc-separation.html)
walks through a gradient where we predicted the order of all seven peaks
correctly and still got the separation wrong.

## Practice datasets

The package ships with small datasets for examples and testing:

| Dataset | Technique | Samples | Description |
|----|----|----|----|
| `meats_long` | NIR | 215 | Meat composition spectra (long format of `modeldata::meats`) |
| `bioreactors_small` / `bioreactors_large` | Raman | 210 / 42 | Bioreactor glucose monitoring (`data(glucose_bioreactors)`) |
| `hplc_chromatograms` | HPLC-UV | 20 | Simulated chromatograms with five compounds |
| [MoSeS scouting runs](https://jameshwade.github.io/measure/dev/articles/lc-separation.html) | LC-UV | 50 | Gradient programs, peak assignments and widths for seven compounds |
| `sec_chromatograms` / `sec_calibration` | SEC/GPC | 10 / 5 | Simulated polymer chromatograms and MW standards |
| `maldi_spectra` | MALDI-TOF | 16 | Simulated mass spectra across four groups |

## Learn more

- [Getting started with spectral
  preprocessing](https://jameshwade.github.io/measure/dev/articles/tutorial-getting-started.html)
- [Choosing a baseline correction
  method](https://jameshwade.github.io/measure/dev/articles/howto-baseline.html)
- [Integrating measure with tidymodels and
  tune](https://jameshwade.github.io/measure/dev/articles/howto-tidymodels.html)
- [Quantifying a scalar LC
  batch](https://jameshwade.github.io/measure/dev/articles/howto-lc-batch.html)
- [Measuring an infrared band from
  JCAMP-DX](https://jameshwade.github.io/measure/dev/articles/howto-ir-band.html)
- [Working with multidimensional
  data](https://jameshwade.github.io/measure/dev/articles/multidimensional-measurements.html)
  and [DAD/MS
  acquisitions](https://jameshwade.github.io/measure/dev/articles/acquisition-ms.html)
- [Analytical validation
  reference](https://jameshwade.github.io/measure/dev/articles/reference-validation.html)

## Companion tools and related packages

- [measure.sec](https://jameshwade.github.io/measure.sec/) adds SEC/GPC
  detector processing and molecular-weight distribution calculations
  through measure’s technique pack registry.
- [measure-service](https://jameshwade.github.io/measure-service/)
  exposes measure and measure.sec workflows over MCP for automated and
  assistant-driven lab pipelines.
- The [Python
  package](https://github.com/JamesHWade/measure/tree/main/python) in
  this repository implements SNV, MSC, and Savitzky-Golay steps for
  `mlfeatures`.

If you work with spectral data in R outside tidymodels,
[prospectr](https://github.com/l-ramirez-lopez/prospectr),
[ChemoSpec](https://bryanhanson.github.io/ChemoSpec/), and
[mdatools](https://mdatools.com/) are also worth a look.

## Contributing

Bug reports, feature requests, and pull requests are welcome. See the
[contributing
guide](https://jameshwade.github.io/measure/CONTRIBUTING.html) to get
started.

Please note that measure is released with a [Contributor Code of
Conduct](https://jameshwade.github.io/measure/CODE_OF_CONDUCT.html). By
contributing to this project, you agree to abide by its terms.
