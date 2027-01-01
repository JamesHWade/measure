# Will these peaks separate?

Suppose you’ve run 30 scouting gradients on a liquid chromatograph.
You’d like to try a new gradient, but only if it separates all seven
compounds in your sample. Which two peaks should you worry about?

We’ll use a run from the [MoSeS study by Haddadnia et
al.](https://doi.org/10.5281/zenodo.22109729) to find out. Since the
authors have already run the experiment, we can check our prediction.
We’ll count a pair as separated if its resolution is at least 1.5. You
can pick a different cutoff for your own analysis.

## Read the scouting runs

The data come with measure. Start with three files that describe the
gradients and give the times and widths of the peaks the authors
assigned to each compound.

``` r

library(measure)
library(dplyr)
library(ggplot2)

folder <- system.file("extdata", "lc-scouting", package = "measure", mustWork = TRUE)
read_scout <- function(file) {
  read.csv(file.path(folder, file), na.strings = "")
}

knots <- read_scout("methods.csv")
peaks <- read_scout("peaks.csv")
widths <- read_scout("widths.csv")
```

A run identifies an injection. A method describes the pump settings. The
first 30 distinct gradients form the training set. The remaining
injections include four repeats of the first gradient, so we keep them
separate from the 16 new gradients.

``` r

runs <- distinct(knots, run_id, method_id, split)
count(runs, split)
#>     split  n
#> 1 holdout 16
#> 2  repeat  4
#> 3   train 30
```

We’ll predict Experiment 124, the first of the new gradients. Each row
below gives the fraction of acetonitrile (`B`) at a particular time in
minutes. Between rows the fraction changes linearly.

``` r

pump <- filter(knots, run_id == "Experiment_124")
select(pump, time, B, flow_rate)
#>      time          B flow_rate
#> 1  0.0000 0.08588681       0.4
#> 2  0.5000 0.27948657       0.4
#> 3  9.2536 0.59583075       0.4
#> 4 12.5157 0.78137562       0.4
```

## When does the solvent reach the column?

The pump starts at about 9% acetonitrile and reaches 28% after half a
minute. What’s entering the column then? If the solvent takes a minute
to get there, the column is still getting 9%.

![Line chart of acetonitrile percentage against time. The pump ramps
from 9% to 28% in the first 30 seconds. With a one-minute delay, the
same ramp reaches the column between 60 and 90
seconds.](lc-separation_files/figure-html/inlet-1.png)

[`measure_gradient_program()`](https://jameshwade.github.io/measure/dev/reference/measure_gradient_program.md)
describes the pump settings. We use
[`measure_retention_method()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_method.md)
to add the delay before the column (`dwell_time`) and the time the
mobile phase takes to travel through it (`hold_up_time`). We assume both
values here, along with constant temperature and zero delay after the
column. Use measured values for your system when you have them.

``` r

make_method <- function(x) {
  program <- measure_gradient_program(
    data.frame(time = x$time, A = 1 - x$B, B = x$B, flow_rate = x$flow_rate),
    method_id = x$method_id[1], method_revision = "zenodo-v1",
    instrument_id = "Sample7C-system", column_id = "Sample7C-column"
  )
  measure_retention_method(
    program, strong_solvent = "B", mobile_phase_id = "water-ACN-0.1%FA",
    hold_up_time = 0.5, dwell_time = 1, assume_constant_temperature = TRUE
  )
}

methods <- lapply(split(knots, knots$run_id), make_method)
candidate <- methods[["Experiment_124"]]
```

Water makes up the rest of the mobile phase (`A = 1 - B`). Both solvents
contain 0.1% formic acid. All runs use the same column and instrument at
0.4 mL/min.

## Fit one model per compound

We need one row per compound per injection. Match the widths to the
peaks by ID so a change in row order can’t give a peak its neighbor’s
width. Both the retention time (`location`) and the full width at half
maximum (`fwhm_min`) are in minutes.

``` r

keys <- c("run_id", "analyte_id", "feature_id")
observations <- peaks |>
  left_join(
    select(widths, all_of(keys), fwhm_min),
    by = keys, relationship = "one-to-one"
  ) |>
  left_join(runs, by = "run_id", relationship = "many-to-one")

training <- observations |>
  filter(split == "train") |>
  mutate(
    method_revision = "zenodo-v1", assignment_revision = "named-window-v1",
    source_id = paste0("zenodo:22109729/Sample7C/", run_id), time_unit = "min"
  )
count(training, status)
#>       status   n
#> 1    missing   2
#> 2   observed 187
#> 3 unresolved  21
```

Of the 210 rows, two have no time and 21 share a time with another
compound in the same injection. We keep these rows so we can account for
every injection. Only the 187 observed times contribute to the fit.

How does each compound respond to a change in solvent? We’ll fit a
quadratic curve relating the log retention factor to the fraction of
acetonitrile. We choose `loss = "minutes"` to minimize squared errors in
the time each peak reaches the detector. Then use the observed widths to
estimate an effective plate count for each compound. A higher count
gives a narrower peak. This last step leaves the predicted times alone.

We chose the model and the timing assumptions after studying errors in
this campaign. We’ll leave Experiment 124 out of the fit, but we’d need
fresh runs to test how well those choices generalize.

``` r

fit_target <- function(x) {
  measure_retention_fit(
    x, methods[x$run_id], model = "quadratic", loss = "minutes"
  )
}

targets <- split(training, training$analyte_id)
fits <- lapply(targets, fit_target)
plates <- lapply(fits, measure_retention_width_fit)
```

## Find the hardest pair to separate

Give
[`measure_predict_separation()`](https://jameshwade.github.io/measure/dev/reference/measure_predict_separation.md)
the fitted models, the new method, and the names of all seven compounds.
It sorts the predicted peaks by time and calculates the resolution of
each neighboring pair. The smallest of the six values is the *critical
resolution*.

``` r

predicted <- measure_predict_separation(
  plates, candidate, expected_analytes = names(targets), min_resolution = 1.5
)
predicted$summary |>
  select(n_eluted, critical_resolution, meets_threshold, n_extrapolated)
#> # A tibble: 1 × 4
#>   n_eluted critical_resolution meets_threshold n_extrapolated
#>      <int>               <dbl> <lgl>                    <int>
#> 1        7               0.892 FALSE                        1
```

All seven peaks should reach the detector. If even one fails to elute
before the run ends, we can’t tell which peaks are neighbors.
`meets_threshold` would then be `NA`.

One prediction goes beyond the range of the training data. Which one?

``` r

predicted$peaks |>
  filter(extrapolated | width_extrapolated | outside_hull) |>
  select(analyte_id, extrapolated, width_extrapolated, outside_hull)
#> # A tibble: 2 × 4
#>   analyte_id              extrapolated width_extrapolated outside_hull
#>   <chr>                   <lgl>        <lgl>              <lgl>       
#> 1 1,3,5-Trimethoxybenzene FALSE        FALSE              TRUE        
#> 2 Terpyridine             TRUE         FALSE              TRUE
```

Only terpyridine falls outside the training range for effective solvent
fraction, a weighted average of the composition the compound encounters.
All seven nominal widths are within range. Those are the two checks that
contribute to `n_extrapolated`. The quadratic model also checks the
combination of average fraction and average squared fraction
(`outside_hull`). That flags trimethoxybenzene as well.

``` r

critical_pair <- function(x) {
  x$pairs |> slice_min(resolution, n = 1)
}
pair <- critical_pair(predicted)
pair$analyte_1
#> [1] "2-Bromo-5-chloropyridine"
pair$analyte_2
#> [1] "1-(p-Toluenesulfonyl)pyrrole-2-boronic acid MIDA ester"
```

Neither compound in the critical pair raised a flag. How close did we
get?

## Check the prediction

Now we can look at the measured peaks from Experiment 124. We’ll use
[`measure_separation_objectives()`](https://jameshwade.github.io/measure/dev/reference/measure_separation_objectives.md)
to apply the same Gaussian peak assumption and cutoff to the authors’
times and widths.

``` r

score_run <- function(id) {
  actual <- observations |>
    filter(run_id == id) |>
    transmute(
      peak_id = feature_id, analyte = analyte_id,
      location, fwhm = fwhm_min, status
    )

  measure_separation_objectives(
    actual, width_convention = "fwhm", expected_analytes = names(targets),
    require_complete = TRUE, min_resolution = 1.5
  )
}

observed <- score_run("Experiment_124")
comparison <- bind_rows(
  Predicted = pair, Observed = critical_pair(observed), .id = "source"
)
comparison |>
  summarise(same_pair = n_distinct(analyte_1, analyte_2) == 1)
#> # A tibble: 1 × 1
#>   same_pair
#>   <lgl>    
#> 1 TRUE
comparison |>
  transmute(
    source, gap_s = 60 * (rt_2 - rt_1),
    widths_s = 60 * (width_1 + width_2), resolution
  )
#> # A tibble: 2 × 4
#>   source    gap_s widths_s resolution
#>   <chr>     <dbl>    <dbl>      <dbl>
#> 1 Predicted  4.96     6.55      0.892
#> 2 Observed  11.2      4.80      2.75
```

We got all seven peaks in the right order and picked the right pair.
We’d still have turned down a gradient that separated them. Why?

Let’s look at the chromatogram. The fourth file contains short stretches
of the UV signal around selected peaks. Each sample averages the signal
from 240 to 280 nm. The file omits the stretch between these two peaks,
so we draw a separate line for each `feature_id`.

``` r

windows <- read_scout("uv-windows.csv") |>
  left_join(
    select(peaks, run_id, feature_id, analyte_id),
    by = c("run_id", "feature_id"), relationship = "many-to-one"
  ) |>
  mutate(peak = sub("^.* MIDA", "MIDA", analyte_id))

chromatogram <- function(id) {
  windows |>
    filter(run_id == id) |>
    ggplot(aes(60 * time_min, uv, group = feature_id, colour = peak)) +
    geom_line(linewidth = 0.7) +
    geom_point(size = 1) +
    labs(x = "Time at the detector (seconds)", y = "UV signal (archive units)",
         colour = NULL)
}
chromatogram("Experiment_124")
```

![Experiment 124. Two UV traces peak at 272 and 283 seconds with a gap
in coverage between them. On the same time axis, the predicted peaks are
earlier, wider and only 5 seconds
apart.](lc-separation_files/figure-html/gap-1.png)

The small dots are detector readings. Below them, each open circle marks
a peak center and the bar spans its width at half height.

Both peaks arrived late. If they’d been late by the same amount, the gap
would have stayed the same. But the MIDA ester arrived about six seconds
later *relative to its neighbor*, more than doubling the gap. Both peaks
were also narrower than predicted.

For Gaussian peaks, resolution is `sqrt(2 * log(2))` times the gap
divided by the sum of the two widths. A larger gap and smaller widths
both increase resolution. Together they took it from 0.89 to 2.75.

## Try another gradient

What would you do with Experiment 187? Try the default width model and
then let each compound have an extra, constant contribution to peak
variance. You can reuse the retention fits.

``` r

other <- methods[["Experiment_187"]]
with_floor <- lapply(
  fits, measure_retention_width_fit, width_model = "variance-floor"
)
by_model <- list(
  Plates = measure_predict_separation(plates, other, names(targets)),
  Floor = measure_predict_separation(with_floor, other, names(targets))
)
decisions <- bind_rows(lapply(by_model, `[[`, "summary"), .id = "model")
decisions |>
  transmute(
    model, resolution = sprintf("%.2f", critical_resolution), meets_threshold
  )
#> # A tibble: 2 × 3
#>   model  resolution meets_threshold
#>   <chr>  <chr>      <lgl>          
#> 1 Plates 1.50       FALSE          
#> 2 Floor  1.52       TRUE
```

Why does the first row say `FALSE`? The printed value rounds to 1.50.
Look at one more decimal place.

``` r

round(decisions$critical_resolution, 3)
#> [1] 1.496 1.519
```

The two predictions fall on opposite sides of the cutoff. Use
`meets_threshold` for the comparison. It uses the unrounded value. For a
result this close, I’d check the peaks on the instrument. Here’s what
the authors recorded.

``` r

measured <- critical_pair(score_run("Experiment_187"))
measured |> select(analyte_1, analyte_2, resolution)
#> # A tibble: 1 × 3
#>   analyte_1                                              analyte_2    resolution
#>   <chr>                                                  <chr>             <dbl>
#> 1 1-(p-Toluenesulfonyl)pyrrole-2-boronic acid MIDA ester 1,3,5-Trime…       1.43
```

![Experiment 187. The MIDA ester peaks near 233 seconds and
trimethoxybenzene near 248 seconds. Both models predict a narrower first
peak than the observed width of 7.2
seconds.](lc-separation_files/figure-html/borderline-1.png)

Look at the width of the first peak. Both models give the MIDA ester
about six seconds at half height. The authors report 7.2 seconds. Using
their times and widths gives a resolution of **1.43**, below our cutoff.

## How sure is the prediction?

One predicted resolution doesn’t say how far off it might be.
[`measure_separation_probability()`](https://jameshwade.github.io/measure/dev/reference/measure_separation_probability.md)
draws plausible coefficients, plate counts and peak errors from your
fits. It counts how often every pair of neighbors clears the cutoff. Try
it on both gradients, and on Experiment 147, which the authors also
measured.

``` r

runs <- c("Experiment_124", "Experiment_187", "Experiment_147")
chance <- measure_separation_probability(
  plates, unname(methods[runs]), names(targets), seed = 1
)
chance$summary |>
  mutate(
    run = sub("Experiment_", "", runs),
    measured = vapply(runs, function(id) critical_pair(score_run(id))$resolution, 1)
  ) |>
  select(run, probability, resolution_q05, resolution_q95, n_extrapolated, measured)
#> # A tibble: 3 × 6
#>   run   probability resolution_q05 resolution_q95 n_extrapolated measured
#>   <chr>       <dbl>          <dbl>          <dbl>          <int>    <dbl>
#> 1 124         0.166          0.130           1.87              1     2.75
#> 2 187         0.366          0.783           1.95              0     1.43
#> 3 147         0.998          2.33            4.84              3     4.58
```

Experiment 187 is more likely to fail than pass, and it did fail.
Experiment 124 still looks unlikely to work, and its measured resolution
is above the range that covers 90% of the draws. More draws won’t fix
that. The draws come from the same retention law that placed those two
peaks too close together.

Experiment 147 passes nearly every time, but three of its peaks leave
outside the range covered by the scouting runs. The function reports
that and doesn’t change the probability. You decide whether such a
gradient is worth an injection. This one separated all seven peaks.

The [width
analysis](https://jameshwade.github.io/measure/dev/articles/howto-lc-widths.html)
shows how to check those widths against the UV signal. To see how much
the choice of model matters across all 16 new gradients, compare the
[timing
assumptions](https://jameshwade.github.io/measure/dev/articles/howto-lc-timing.html)
and [retention
models](https://jameshwade.github.io/measure/dev/articles/howto-lc-models.html).
The [full
analysis](https://jameshwade.github.io/measure/dev/articles/howto-lc-retention.html)
describes how we derived the tables from the authors’ instrument runs
([CC BY 4.0](https://creativecommons.org/licenses/by/4.0/)).
