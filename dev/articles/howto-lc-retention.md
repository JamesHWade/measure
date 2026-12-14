# Predict retention on a held-out LC gradient

How much does a fitted retention model miss when the next injection uses
a different gradient? Here we replay the seven-compound mixture in the
[MoSeS study by Haddadnia et
al.](https://doi.org/10.5281/zenodo.22109729). We use only the authors’
instrument analyses. We do not use the campaign’s simulated
observations, refit peak shapes or confirm chemical identities.

``` r

library(measure)
library(dplyr)
library(ggplot2)

folder <- system.file("extdata", "lc-scouting", package = "measure", mustWork = TRUE)
knots <- read.csv(file.path(folder, "methods.csv"))
peaks <- read.csv(file.path(folder, "peaks.csv"), na.strings = "")
runs <- distinct(knots, run_id, method_id, split)
count(runs, split)
```

    ##     split  n
    ## 1 holdout 16
    ## 2  repeat  4
    ## 3   train 30

## Separate new programs from repeat injections

Fit the first 30 distinct programs in campaign order. Reserve the next
16 distinct programs for evaluation. Four later injections repeated an
earlier schedule exactly. Keep those in a separate group even though
their method IDs changed. This is a retrospective split of an adaptive
campaign.

The source sometimes reports the same peak time for multiple targets.
For example, three targets in the first injection share one time. The
table preserves their reported time but withholds the observation from
fitting. For an observed peak we require a unique time and one matching
named annotation whose integration interval contains it. A nonfinite
source time becomes missing. It cannot show by itself that a peak eluted
after the run.

``` r

peaks |>
  filter(run_id == "Experiment_1") |>
  select(analyte_id, reported_time, status, feature_id) |>
  knitr::kable(digits = 3)
```

| analyte_id | reported_time | status | feature_id |
|:---|---:|:---|:---|
| Terpyridine | 0.733 | observed | peak-2 |
| 2-Bromo-5-chloropyridine | 2.003 | unresolved | NA |
| 4-Bromo-2-nitrobenzoic acid | 1.137 | observed | peak-3 |
| 1-(p-Toluenesulfonyl)pyrrole-2-boronic acid MIDA ester | 1.450 | observed | peak-4 |
| 3,6-Dimethylcarbazole | 10.213 | observed | peak-6 |
| 1,3,5-Trimethoxybenzene | 2.003 | unresolved | NA |
| 3-Chloro-benzo\[B\]thiophene-2-carboxylic acid | 2.003 | unresolved | NA |

``` r

observations <- peaks |>
  left_join(runs, by = "run_id", relationship = "many-to-one") |>
  mutate(
    method_revision = "zenodo-v1", assignment_revision = "named-window-v1",
    time_unit = "min", source_id = paste0("zenodo:22109729/Sample7C/", run_id)
  )
count(observations, split, reason)
```

    ##     split         reason   n
    ## 1 holdout     named_peak 101
    ## 2 holdout no_finite_time   3
    ## 3 holdout    shared_time   8
    ## 4  repeat     named_peak  16
    ## 5  repeat    shared_time  12
    ## 6   train     named_peak 187
    ## 7   train no_finite_time   2
    ## 8   train    shared_time  21

## Declare what the clock means

The methods use water and acetonitrile, both with 0.1% formic acid, at
0.4 mL/min. The archive rounds the water fraction to five decimals. We
keep the recorded acetonitrile fraction B and set A to its complement.
The original water fraction remains in `reported_A` for comparison.

We use **0.65 minutes** as a working column hold-up time. Multiplying
the [study simulator’s length and effective
area](https://github.com/fsk-lab/lcbo/blob/35098fb88e19cdc0786ed416dec92aa9f833cc2f/scripts/configs/simulator_config.json)
gives 0.26 mL. Dividing by flow gives the assumed time. This is an
estimate from a model configuration. The campaign tables do not
independently establish hold-up, inlet delay, detector transit or column
temperature. We assume one unchanged system and unknown constant
temperature, and use the supplied gradient directly with zero additional
delays. Replace those assumptions with measured values for your own
system.

``` r

make_method <- function(x) {
  program <- measure_gradient_program(
    data.frame(time = x$time, A = 1 - x$B, B = x$B, flow_rate = x$flow_rate),
    instrument_id = "Sample7C-system", column_id = "Sample7C-column",
    method_id = x$method_id[1], method_revision = "zenodo-v1"
  )
  measure_retention_method(
    program, "B", "water-ACN-0.1%FA", hold_up_time = 0.65, dwell_time = 0,
    assume_constant_temperature = TRUE
  )
}
methods <- lapply(split(knots, knots$run_id), make_method)
```

## Inspect one fit

The linear solvent strength model assumes that log retention factor
falls linearly with the fraction of B. Fit each target separately. Only
rows with an observed time enter the objective. The run table keeps the
other rows so you can see exactly what was left out.

``` r

fit_target <- function(data) {
  training <- filter(data, split == "train")
  measure_retention_fit(training, methods[training$run_id], fit_revision = "first-30")
}
targets <- split(observations, observations$analyte_id)
fits <- lapply(targets, fit_target)
fit <- fits[["3,6-Dimethylcarbazole"]]
tidy(fit)
```

    ## # A tibble: 2 × 3
    ##   term  estimate std.error
    ##   <chr>    <dbl>     <dbl>
    ## 1 ln_k0     4.34     0.458
    ## 2 slope     3.78     0.806

``` r

summary(fit)
```

    ## # A tibble: 1 × 9
    ##   analyte_id         fit_revision observed excluded    df sigma condition_number
    ##   <chr>              <chr>           <int>    <int> <int> <dbl>            <dbl>
    ## 1 3,6-Dimethylcarba… first-30           28        2    26 0.369             15.2
    ## # ℹ 2 more variables: min_fraction <dbl>, max_fraction <dbl>

``` r

tidy(fit, "runs") |>
  select(run_id, status, used, location, predicted, residual) |>
  head(8) |>
  knitr::kable(digits = 3)
```

| run_id        | status   | used  | location | predicted | residual |
|:--------------|:---------|:------|---------:|----------:|---------:|
| Experiment_1  | observed | TRUE  |   10.213 |    10.442 |   -0.229 |
| Experiment_2  | observed | TRUE  |    1.390 |     3.974 |   -2.584 |
| Experiment_3  | observed | TRUE  |    4.237 |     6.543 |   -2.306 |
| Experiment_4  | missing  | FALSE |       NA |    14.464 |       NA |
| Experiment_34 | observed | TRUE  |    9.730 |     9.825 |   -0.095 |
| Experiment_35 | observed | TRUE  |    8.987 |     9.069 |   -0.082 |
| Experiment_36 | missing  | FALSE |       NA |    12.659 |       NA |
| Experiment_42 | observed | TRUE  |    8.213 |     8.300 |   -0.087 |

A positive residual means that the measured peak arrived later than
predicted. The model minimizes log transport residuals, so the time
errors need separate inspection. To evaluate a new program, pass only
its method to [`predict()`](https://rdrr.io/r/stats/predict.html). The
reported standard error reflects coefficient uncertainty under the
fitted model. It does not include run-to-run variation or the
uncertainty in the timing assumptions.

``` r

predict(fit, methods[["Experiment_124"]]) |>
  select(status, retention_time, std_error, extrapolated, temperature_assumed)
```

    ## # A tibble: 1 × 5
    ##   status retention_time std_error extrapolated temperature_assumed
    ##   <chr>           <dbl>     <dbl> <lgl>        <lgl>              
    ## 1 eluted           9.95     0.549 FALSE        TRUE

## Count every held-out target

A model can put an observed peak beyond the acquisition window. Count
that as a missed prediction. Keep it separate from a run with no usable
measured time. Compute errors in minutes only where both times are
available.

For a simple comparison, predict each target’s median observed training
time on every gradient. This uses the same peak assignments and ignores
the new solvent program. Compare both methods on the same rows.

``` r

compare <- function(fit, data) {
  training <- tidy(fit, "runs")
  reference <- median(training$location[training$used])
  predicted <- predict(fit, methods[data$run_id]) |>
    select(method_id, fit_revision, model, ln_k0, slope, prediction_status = status,
           predicted = retention_time, std_error, extrapolated)
  left_join(data, predicted, by = "method_id", relationship = "one-to-one") |>
    mutate(residual = location - predicted, training_median = reference)
}
report <- bind_rows(Map(compare, fits, targets))
held <- filter(report, split == "holdout")
paired <- filter(held, !is.na(residual)) |>
  mutate(reference_error = abs(location - training_median))
scores <- held |>
  group_by(analyte_id) |>
  summarise(
    observed = sum(status == "observed"),
    compared = sum(!is.na(residual)),
    missed = sum(status == "observed" & is.na(predicted)),
    MAE = mean(abs(residual), na.rm = TRUE),
    median_rule_MAE = mean(abs(location - training_median)[!is.na(residual)]),
    bias = mean(residual, na.rm = TRUE)
  )
stopifnot(nrow(held) == 112, sum(scores$observed) == 101)
knitr::kable(scores, digits = 3)
```

| analyte_id | observed | compared | missed | MAE | median_rule_MAE | bias |
|:---|---:|---:|---:|---:|---:|---:|
| 1,3,5-Trimethoxybenzene | 14 | 14 | 0 | 0.447 | 1.370 | 0.105 |
| 1-(p-Toluenesulfonyl)pyrrole-2-boronic acid MIDA ester | 13 | 13 | 0 | 0.807 | 1.896 | 0.648 |
| 2-Bromo-5-chloropyridine | 14 | 14 | 0 | 0.291 | 0.937 | 0.085 |
| 3,6-Dimethylcarbazole | 15 | 15 | 0 | 0.357 | 2.111 | 0.020 |
| 3-Chloro-benzo\[B\]thiophene-2-carboxylic acid | 15 | 15 | 0 | 1.172 | 1.855 | 0.526 |
| 4-Bromo-2-nitrobenzoic acid | 15 | 15 | 0 | 0.190 | 0.824 | 0.089 |
| Terpyridine | 15 | 15 | 0 | 0.070 | 0.162 | 0.061 |

Across the 101 comparable peaks, the gradient model had a mean absolute
error of **0.47 minutes** against **1.3 minutes** for the training
median. The gradient model was closer on 92 peaks. Eight assignments
were unresolved and three times were missing.

The largest error was a peak of
3-Chloro-benzo\[B\]thiophene-2-carboxylic acid arriving **3.31 minutes
late** in experiment 147. The same analyte arrived 2.28 minutes early in
experiment 193, even though its effective solvent fraction was inside
the training range.

``` r

ggplot(filter(held, !is.na(residual)), aes(residual, reorder(analyte_id, residual))) +
  geom_vline(xintercept = 0, colour = "grey60") +
  geom_point(
    aes(shape = extrapolated, colour = extrapolated), size = 2, alpha = 0.85,
    position = position_jitter(width = 0, height = 0.19, seed = 100)
  ) +
  scale_colour_manual(
    "Effective fraction", values = c("#00665e", "#b24614"),
    labels = c("Within training range", "Outside training range")
  ) +
  scale_shape_discrete(
    "Effective fraction", labels = c("Within training range", "Outside training range")
  ) +
  scale_y_discrete(labels = \(x) vapply(x, function(label) {
    paste(strwrap(label, 28), collapse = "\n")
  }, character(1))) +
  labs(x = "Measured minus predicted time (min)", y = NULL) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "bottom")
```

![Signed errors for measured peaks on new LC gradients, grouped by
analyte. A vertical line marks zero
error.](howto-lc-retention_files/figure-html/residuals-1.png)

The support flag compares the effective solvent fraction at the
predicted peak with the range at the training peaks. A new gradient
shape can still give a poor prediction inside that range. For this
reason, review held-out time errors and missed peaks before choosing a
search window.

## Reproduce the comparison

The two derived tables are distributed under [CC BY
4.0](https://creativecommons.org/licenses/by/4.0/). The [extraction and
verification
scripts](https://github.com/JamesHWade/measure/tree/main/tools/chromatography/scouting)
document the source files, transformations and an independent numerical
check. The comparison tests this one mixture and these assumptions. It
does not qualify an instrument or reproduce the study’s optimizer.
