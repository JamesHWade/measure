# How-to: separate overlapping peaks in LC-DAD data

A diode-array detector (DAD, also PDA) records a whole spectrum at every
scan. When two peaks overlap, their spectra can tell them apart, but
only if the spectra differ. This guide separates a measured
four-compound mixture, then shows a pair that cannot be separated and
how the result says so.

``` r

library(measure)
library(ggplot2)
```

`measure` has its own engine, which needs no Python. It can also run
[MOCCA2](https://github.com/bayer-group/MOCCA), an optional Python
package, and gives the result in the same form. This guide runs both
where MOCCA2 is installed.

``` r

engines <- measure_dad_engines(check = TRUE)
unique(engines[c("engine", "method", "version", "available")])
```

    ## # A tibble: 3 × 4
    ##   engine method     version    available
    ##   <chr>  <chr>      <chr>      <lgl>    
    ## 1 native parametric 0.0.1.9005 TRUE     
    ## 2 native mcr_als    0.0.1.9005 TRUE     
    ## 3 mocca2 parametric 0.1.18     TRUE

``` r

has_mocca2 <- any(engines$available[engines$engine == "mocca2"])
```

## Read a measured mixture

The package includes 16 injections of a standard mixture of four coffee
compounds: kahweol, cafestol and their palmitates. They were measured by
[Erny, Moeenfard and Alves
(2021)](https://doi.org/10.5281/zenodo.5412345) and are shared under CC
BY 4.0. Each injection has known concentrations. There is no blank and
no pure standard.

``` r

folder <- system.file("extdata", "dad-coffee-standards", package = "measure")
counts <- read.csv(file.path(folder, "counts.csv.gz"))
manifest <- read.csv(file.path(folder, "manifest.csv"))
wavelengths <- as.numeric(sub("nm", "", names(counts)[-(1:3)]))

get_run <- function(id) {
  rows <- counts$run == manifest$run[manifest$run_id == id]
  list(
    data = as.matrix(counts[rows, -(1:3)]),
    times = counts$time[rows],
    wavelengths = wavelengths
  )
}
```

Put every choice in one settings object. A preview of one injection and
the full batch then use the same settings.

``` r

settings_for <- function(engine) {
  measure_dad_settings(
    prepare = list(
      units = c(time = "min", wavelength = "nm", value = "counts"),
      time_grid = 0.02, # fewer scans, so that this page builds quickly
      wavelength_grid = seq(210, 330, by = 8),
      baseline = "linear"
    ),
    windows = data.frame(window_id = "group", start = 18.1, end = 21.8),
    deconvolve = list(
      engine = engine,
      max_components = 5,
      noise_time_range = c(21.5, 22), # a stretch without peaks
      response_wavelength = 226
    )
  )
}
native <- measure_dad_process(
  get_run("std4a"), settings_for("native"), run_id = "std4a"
)
```

Start with the data. Look for bands of signal that start and end at
different times. The white box marks the window to be separated.

``` r

mixture <- native$results$group
autoplot(mixture, type = "raw")
```

![Heat map of the measured detector counts by time from 17.5 to 22
minutes and wavelength from 210 to 330 nm. Four bands follow one another
between 18.7 and 20.6 minutes. The first and third are strongest near
290 nm, the second and fourth near 226 nm. A white box marks 18.1 to
21.8 minutes.](howto-lc-dad_files/figure-html/raw-1.png)

The result keeps these counts unchanged, and lists every step between
them and the fit:

``` r

mixture$signal$operations[c("step", "operation", "detail")]
```

    ## # A tibble: 4 × 3
    ##    step operation         detail                           
    ##   <int> <chr>             <chr>                            
    ## 1     1 read              676 scans by 31 wavelengths      
    ## 2     2 resample          676 by 31 to 226 by 16, linear   
    ## 3     3 subtract baseline linear at each wavelength, native
    ## 4     4 window            time 18.1 to 21.8

## Separate the peaks

Read the status first. Only `resolved` and `single_component` are
usable.

``` r

mixture
```

    ## <measure_dad_deconvolution>
    ##   Status:      resolved
    ##                components separated, and the count is supported
    ##   Engine:      native 0.0.1.9005, parametric (bemg)
    ##   Components:  4 shown; the data support 4
    ##   Fit:         residual 3.09 times the noise, R2 0.99992 (not proof of purity)
    ##   Notes:
    ##   * saturation_not_assessed: Saturation is not assessed for any readings
    ##   * possible_minor_component: Up to 5 spectrally distinct components are
    ##     possible at this noise level.
    ##   * area_depends_on_shape: Without a peak shape, the area of C2, C3 could
    ##     move by up to 12%. The split relies on the fitted shape.
    ##   * shape_misses_data: The residual is 3.09 times the noise, so the peak
    ##     shape is not exact. The areas carry an error that `area_se` covers only
    ##     in part.
    ## # A tibble: 4 × 8
    ##   component_id apex_time response_wavelength  height   area area_low area_high
    ##   <chr>            <dbl>               <dbl>   <dbl>  <dbl>    <dbl>     <dbl>
    ## 1 C1                18.9                 226   3791.  1351.       0      1669.
    ## 2 C2                19.4                 226  90482. 34091.   33773.    38317.
    ## 3 C3                19.9                 226  11105.  4211.       0      4583.
    ## 4 C4                20.4                 226 126977. 50175.   49803.    54401.
    ## # ℹ 1 more variable: area_se <dbl>
    ##   Components are terms in a model, not identified compounds.

The fit found the four components without being told how many there are.
In the next plot, check that the black sum runs through the measured
points and that each colored profile is a plausible peak.

``` r

autoplot(mixture)
```

![Measured counts at one wavelength as gray points with the fitted sum
as a black line running through them. Four colored solid component peaks
lie underneath, with apexes near 18.9, 19.4, 19.9 and 20.4 minutes. Each
peak overlaps its
neighbors.](howto-lc-dad_files/figure-html/profiles-1.png)

Then look at what the fit left behind. Random speckle would be noise.
The lobes under the peaks show that the peak shape is not exact, which
is why the result has the note `shape_misses_data`. The dark band at the
left edge is signal from before the window, which no component
describes.

``` r

autoplot(mixture, type = "residuals")
```

![Heat map of residuals divided by noise, by time and wavelength, for
the measured mixture. Alternating positive and negative vertical lobes
stand at the times of the four peaks. A strong positive band sits at the
left edge below 250 nm.](howto-lc-dad_files/figure-html/residuals-1.png)

A component is a term in a model. Its spectrum can support an identity,
but the fit does not identify anything.

``` r

autoplot(mixture, type = "spectra")
```

![Four component spectra from 210 to 330 nm, each scaled to unit length.
Two components peak near 226 nm and two near 290
nm.](howto-lc-dad_files/figure-html/spectra-1.png)

Components 1 and 3 have nearly the same spectrum, and so do 2 and 4.
That is expected for a compound and its palmitate. They can still be
separated, because each pair with the same spectrum is well apart in
time.

## Run the other engine

``` r

mocca2 <- measure_dad_process(
  get_run("std4a"), settings_for("mocca2"), run_id = "std4a"
)
other <- mocca2$results$group
other$status
```

    ## [1] "resolved"

``` r

data.frame(
  component = mixture$components$component_id,
  native = mixture$components$area,
  mocca2 = other$components$area
)
```

    ##   component    native    mocca2
    ## 1        C1  1351.438  1389.783
    ## 2        C2 34091.170 34043.604
    ## 3        C3  4211.481  4209.308
    ## 4        C4 50174.993 50200.297

``` r

autoplot(other)
```

![The same measured mixture separated by MOCCA2. Gray measured points, a
black fitted sum and four colored solid component peaks at the same
times as in the native
fit.](howto-lc-dad_files/figure-html/mocca2-plot-1.png)

``` r

autoplot(other, type = "residuals")
```

![Heat map of residuals divided by noise for the MOCCA2 fit of the
measured mixture. Lobes at the four peaks and a strong positive band at
the left edge look much like those of the native
fit.](howto-lc-dad_files/figure-html/mocca2-residuals-1.png)

Agreement between engines is a check on the calculation. Both fit the
same peak shape, so they can share the same mistake.

## See a pair that cannot be resolved

The next run is **simulated**. Two compounds have the same spectrum and
overlap in time. Nothing in the data says whether this is two compounds
or one with an odd peak shape.

``` r

times <- seq(0, 6, by = 0.025)
waves <- seq(220, 340, by = 4)
peak <- function(center) exp(-0.5 * ((times - center) / 0.1)^2)
spectrum <- exp(-0.5 * ((waves - 260) / 15)^2)
set.seed(1)
same_spectrum <- 100 * outer(peak(3) + 0.6 * peak(3.2), spectrum) +
  rnorm(length(times) * length(waves), sd = 0.1)

pair <- measure_dad_prepare(
  same_spectrum, times, waves,
  run_id = "simulated pair",
  units = c(time = "min", wavelength = "nm", value = "mAU"),
  saturation_limit = Inf
)
unresolved <- measure_dad_deconvolve(pair, time_range = c(2, 4.5))
unresolved
```

    ## <measure_dad_deconvolution>
    ##   Status:      ambiguous_count
    ##                UNRESOLVED: the number of components is ambiguous
    ##   Engine:      native 0.0.1.9005, parametric (bemg)
    ##   Components:  1 shown; the data support 1 or 2
    ##   Fit:         residual 13.8 times the noise, R2 0.99231 (not proof of purity)
    ##   Problems:
    ##   * count_not_settled: The peak shape calls for 2 components, but the
    ##     spectra show only 1. Extra components could share a spectrum, or one
    ##     peak could have another shape.
    ##   * signal_left_over: The residual is 13.8 times the noise, so the
    ##     components shown do not explain all of the signal.
    ##   Counts compared:
    ## # A tibble: 3 × 6
    ##   n_components supported converged r_squared noise_ratio max_spectral_cosine
    ##          <int> <lgl>     <lgl>         <dbl>       <dbl>               <dbl>
    ## 1            1 TRUE      TRUE          0.992       13.8               NA    
    ## 2            2 TRUE      TRUE          1.000        1.01               1.000
    ## 3            3 FALSE     TRUE          1.000        1.00               1.000
    ##   These component values are not usable as results:
    ## # A tibble: 1 × 8
    ##   component_id apex_time response_wavelength height  area area_low area_high
    ##   <chr>            <dbl>               <dbl>  <dbl> <dbl>    <dbl>     <dbl>
    ## 1 C1                3.05                 260   111.  41.3     41.3      41.3
    ## # ℹ 1 more variable: area_se <dbl>
    ##   Components are terms in a model, not identified compounds.

``` r

autoplot(unresolved, type = "raw")
```

![Heat map of the simulated pair by time and wavelength. One band near
260 nm runs from about 2.7 to 3.5 minutes, fading more slowly than it
rises, with no change of
wavelength.](howto-lc-dad_files/figure-html/unresolved-raw-1.png)

The status is `ambiguous_count`, and both counts stay in the result. Two
components fit the trace much better. But the spectra show only one, so
the second rests on the assumed peak shape.

``` r

autoplot(unresolved, type = "candidates")
```

![Residual divided by noise, on a log scale, against the number of
components for the simulated pair. One component leaves a residual far
above the noise, and two bring it to the dotted line at 1. Both points
are filled, which means both counts are
supported.](howto-lc-dad_files/figure-html/candidates-1.png)

The profile plot repeats the warning in red and draws the components
with dashed lines.
[`measure_dad_candidate()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_candidate.md)
shows the other count, which is no more usable.

``` r

two <- measure_dad_candidate(unresolved, 2)
autoplot(two)
```

![Simulated pair with two dashed component profiles at 3.0 and 3.2
minutes under gray data points. A red subtitle says the result is
unresolved because the number of components is
ambiguous.](howto-lc-dad_files/figure-html/unresolved-plot-1.png)

``` r

autoplot(two, type = "residuals")
```

![Heat map of residuals divided by noise for the two-component view of
the simulated pair. It shows only random speckle, although the result is
unresolved.](howto-lc-dad_files/figure-html/unresolved-residuals-1.png)

These residuals are clean. A good fit does not show that the split is
right.

MOCCA2 gets the same verdict, because the evidence is judged the same
way for both engines:

``` r

unresolved_mocca2 <- measure_dad_deconvolve(
  pair, time_range = c(2, 4.5), engine = "mocca2"
)
unresolved_mocca2$status
```

    ## [1] "ambiguous_count"

``` r

unresolved_mocca2$supported_counts
```

    ## [1] 1 2

``` r

autoplot(measure_dad_candidate(unresolved_mocca2, 2))
```

![The simulated pair fitted with two components by MOCCA2. Two dashed
profiles lie under gray data points, and a red subtitle says the number
of components is
ambiguous.](howto-lc-dad_files/figure-html/unresolved-mocca2-1.png)

``` r

autoplot(measure_dad_candidate(unresolved_mocca2, 2), type = "residuals")
```

![Heat map of residuals divided by noise for the two-component MOCCA2
view of the simulated pair, showing only random
speckle.](howto-lc-dad_files/figure-html/unresolved-mocca2-residuals-1.png)

## Quantify a batch

Process several measured injections with the settings from the preview.
Two of them are treated as unknowns here so that the answer can be
checked. A damaged file is added to show that one bad run does not stop
the others.

``` r

ids <- c("std1a", "std2a", "std3a", "std5a", "std7a", "std4a", "std6a")
runs <- lapply(setNames(ids, ids), get_run)
runs$damaged <- function() stop("the file could not be read")
batch <- measure_dad_batch(runs, settings_for("native"))
batch
```

    ## <measure_dad_batch>
    ##   Runs:     7 finished, 1 failed
    ##   Windows:  6 usable, 2 not usable
    ## # A tibble: 8 × 5
    ##   run_id  window_id status         n_components message                         
    ##   <chr>   <chr>     <chr>                 <int> <chr>                           
    ## 1 std1a   group     unidentifiable            4 "Twice the standard error of th…
    ## 2 std2a   group     resolved                  4 ""                              
    ## 3 std3a   group     resolved                  4 ""                              
    ## 4 std5a   group     resolved                  4 ""                              
    ## 5 std7a   group     resolved                  4 ""                              
    ## 6 std4a   group     resolved                  4 ""                              
    ## 7 std6a   group     resolved                  4 ""                              
    ## 8 damaged NA        error                    NA "the file could not be read"

[`measure_dad_observations()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_observations.md)
prepares the components for matching between runs. Results that are not
usable keep their place, but lose their area.

``` r

observations <- measure_dad_observations(batch)
```

    ## Warning: Withheld the area, height and width of 4 components that are not usable.
    ## ℹ unidentifiable: 4

``` r

tracks <- measure_correspondence(observations, rt_sigma = 0.5, min_uv_cosine = 0.95)
tracks$tracks[c("track_id", "n_runs", "mean_location")]
```

    ## # A tibble: 4 × 3
    ##   track_id n_runs mean_location
    ##   <chr>     <int>         <dbl>
    ## 1 TRK-001       7          19.1
    ## 2 TRK-002       7          19.6
    ## 3 TRK-003       7          20.1
    ## 4 TRK-004       7          20.6

The second track is cafestol. This name is our inference from the
published list of compounds, not something the data file states.

``` r

cafestol <- tracks$tracks$track_id[order(tracks$tracks$mean_location)][2]
known <- manifest$cafestol_mg_l[match(names(runs), manifest$run_id)]
unknown <- names(runs) %in% c("std4a", "std6a", "damaged")
amounts <- measure_dad_quantify(
  tracks, observations, cafestol,
  manifest = data.frame(
    run_id = names(runs),
    sample_type = ifelse(unknown, "unknown", "standard"),
    nominal_conc = ifelse(unknown, NA, known)
  ),
  weights = "1/x",
  conc_unit = "mg/L"
)
```

    ## Warning: Left 1 standard out of the calibration.
    ## ℹ std1a (not_usable)

``` r

data.frame(
  amounts$results[c("run_id", "reported_conc", "outcome")],
  true_conc = known
)
```

    ##    run_id reported_conc         outcome true_conc
    ## 1   std1a            NA      not_usable         2
    ## 2   std2a      4.964714              ok         5
    ## 3   std3a     10.022385              ok        10
    ## 4   std5a     50.468973              ok        50
    ## 5   std7a     99.543929              ok       100
    ## 6   std4a     20.461079              ok        20
    ## 7   std6a     74.878279              ok        75
    ## 8 damaged            NA no_observations        NA

To use an internal standard, name its track in `internal_standard`. To
share one spectrum per compound across the batch, see
[`measure_dad_refine()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_refine.md).

## Save the evidence

The bundle holds the counts, every step, all candidate counts and the
settings as text files. It reads back as the same object.

``` r

path <- file.path(tempdir(), "mixture-evidence")
write_measure_dad_evidence(mixture, path)
list.files(path)
```

    ##  [1] "arrays"          "candidates.csv"  "components.csv"  "conditions.csv" 
    ##  [5] "descriptors.csv" "manifest.json"   "operations.csv"  "profiles.csv"   
    ##  [9] "spectra.csv"     "state.json"

``` r

identical(read_measure_dad_evidence(path), mixture)
```

    ## [1] TRUE

## Know where it fails

We ran 23 kinds of **simulated** peaks, five times each, with tolerances
set before the first run. The table also has the one-dimensional fit
from
[`step_measure_peaks_deconvolve()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_deconvolve.md),
which sees only the summed trace.

| method | correct | correctly flagged | withheld | outside tolerance | overconfident | error |
|:---|---:|---:|---:|---:|---:|---:|
| curve_fit_1d | 25 | 0 | 0 | 0 | 90 | 0 |
| curve_fit_1d_told | 30 | 0 | 0 | 15 | 65 | 5 |
| mocca2_bemg | 38 | 35 | 35 | 2 | 5 | 0 |
| mocca2_bemg_relaxed | 20 | 35 | 55 | 0 | 5 | 0 |
| mocca2_fraser_suzuki | 38 | 35 | 27 | 5 | 10 | 0 |
| native_bemg | 42 | 35 | 33 | 0 | 5 | 0 |
| native_mcr_als | 20 | 35 | 55 | 0 | 5 | 0 |

*Overconfident* is the failure to worry about: the result looks usable,
but the count is wrong or an area is off by more than 10%.

- **Peaks that elute at exactly the same time look like one.** No method
  here can detect them, even when their spectra differ.
- **A wrong peak shape can go unnoticed.** With `"fraser_suzuki"`, a
  tailing pair was off by 18% and still called resolved. Try a second
  shape when peaks tail.
- **Many pairs that could be separated are withheld.** When the peaks do
  not have the assumed shape, the engines often report no usable area.
- **The one-dimensional fit has no such check.** It returns a number
  each time, and most were wrong on these overlapping cases.

The [decision
note](https://github.com/JamesHWade/measure/blob/main/inst/specs/dad-backend-boundary-v1.md)
has the details, the limits of each engine and the calibration of all 16
injections.
