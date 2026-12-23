# Predict LC retention, peak width and separation

How well can we predict when seven compounds will elute on a new
gradient? We’ll fit a linear solvent strength model to the first 30
distinct gradients in the [MoSeS study by Haddadnia et
al.](https://doi.org/10.5281/zenodo.22109729) and test it on the next
16. We use the authors’ instrument runs and peak assignments. We exclude
simulations and take the fitted peak shapes and chemical identities as
given.

If you’re new to these functions, start with [Will these peaks
separate?](https://jameshwade.github.io/measure/dev/articles/lc-separation.md).
It works through one gradient using the quadratic model and timing
assumptions we arrived at later. Here we start with the simpler model so
you can see where it goes wrong.

``` r

library(measure)
library(dplyr)
library(ggplot2)

folder <- system.file("extdata", "lc-scouting", package = "measure", mustWork = TRUE)
knots <- read.csv(file.path(folder, "methods.csv"))
peaks <- read.csv(file.path(folder, "peaks.csv"), na.strings = "")
widths <- read.csv(file.path(folder, "widths.csv"), na.strings = "")
keys <- c("run_id", "analyte_id", "feature_id")
stopifnot(identical(peaks[keys], widths[keys]))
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
  training <- data |>
    filter(split == "train") |>
    left_join(select(widths, all_of(keys), fwhm_min), by = keys, relationship = "one-to-one")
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

    ## # A tibble: 1 × 11
    ##   analyte_id            fit_revision observed excluded model loss     df sigma
    ##   <chr>                 <chr>           <int>    <int> <chr> <chr> <int> <dbl>
    ## 1 3,6-Dimethylcarbazole first-30           28        2 lss/1 log      26 0.369
    ## # ℹ 3 more variables: condition_number <dbl>, min_fraction <dbl>,
    ## #   max_fraction <dbl>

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

## Can we predict how wide the peaks will be?

A steep change in solvent can compress a peak. Fit one effective plate
count per target to scale the width predicted from the gradient. This
assumes Gaussian peaks, constant efficiency and the same clock as the
retention fit. The fitted count absorbs effects such as detector
broadening. It is specific to this system.

The archive reports fitted full widths at half maximum (FWHM) in
minutes. A shared peak may have a reported width even when the
individual targets cannot be distinguished. Keep that value for
inspection and withhold it from calibration. For comparison, also
predict the median training width of each target on every gradient.

``` r

width_fits <- lapply(fits, measure_retention_width_fit, width_revision = "first-30-fwhm")
width_training <- bind_rows(lapply(width_fits, tidy, type = "runs"))
baselines <- width_training |>
  filter(width_used) |>
  summarise(median_fwhm = median(fwhm_min), .by = analyte_id)
count(width_training, width_status)
```

    ## # A tibble: 2 × 2
    ##   width_status     n
    ##   <chr>        <int>
    ## 1 unobserved      23
    ## 2 used           187

``` r

project <- function(method) {
  measure_predict_separation(width_fits, method, names(fits), min_resolution = 1.5)
}
predictions <- lapply(methods, project)
modeled <- bind_rows(lapply(predictions, `[[`, "peaks"), .id = "run_id") |>
  select(run_id, analyte_id, predicted_time = retention_time,
         predicted_fwhm = fwhm_min, fwhm_std_error, effective_plates,
         width_extrapolated, width_revision, width_model)
width_report <- report |>
  select(all_of(keys), split, method_id, method_revision, assignment_revision,
         fit_revision, status, location, prediction_status, extrapolated) |>
  left_join(widths, by = keys, relationship = "one-to-one") |>
  left_join(modeled, by = c("run_id", "analyte_id"), relationship = "one-to-one") |>
  left_join(baselines, by = "analyte_id", relationship = "many-to-one")
width_errors <- width_report |>
  filter(split == "holdout", !is.na(fwhm_min), !is.na(predicted_fwhm)) |>
  mutate(model_s = 60 * abs(fwhm_min - predicted_fwhm),
         median_s = 60 * abs(fwhm_min - median_fwhm))
width_scores <- width_errors |>
  summarise(n = n(), MAE_s = mean(model_s), median_rule_MAE_s = mean(median_s),
            .by = analyte_id)
knitr::kable(width_scores, digits = 2)
```

| analyte_id | n | MAE_s | median_rule_MAE_s |
|:---|---:|---:|---:|
| 1-(p-Toluenesulfonyl)pyrrole-2-boronic acid MIDA ester | 13 | 1.50 | 1.85 |
| 1,3,5-Trimethoxybenzene | 14 | 0.84 | 1.23 |
| 2-Bromo-5-chloropyridine | 14 | 0.25 | 0.74 |
| 3-Chloro-benzo\[B\]thiophene-2-carboxylic acid | 15 | 2.10 | 2.25 |
| 3,6-Dimethylcarbazole | 15 | 0.30 | 0.23 |
| 4-Bromo-2-nitrobenzoic acid | 15 | 0.76 | 0.80 |
| Terpyridine | 15 | 0.19 | 0.27 |

Across the 101 comparable peaks, mean absolute width error fell from
**1.04 seconds** for the median to **0.84 seconds** for the model. The
model was closer on 63 peaks. The width standard errors reflect only
uncertainty in the fitted width multiplier. They leave out timing errors
and variation in a new injection.

## Which two targets are hardest to separate?

Sort the seven predicted peaks in elution order. For each neighboring
pair, divide the time gap by the sum of their FWHMs and multiply by
`sqrt(2 * log(2))`. The smallest value is the critical resolution. Apply
the same calculation separately to observed peaks. A missing target can
change which peaks are neighbors, so we withhold the whole set of pairs
whenever a target time or width is unavailable.

``` r

score_panel <- function(x, ...) {
  peaks <- transmute(x, peak_id = feature_id, analyte = analyte_id,
                     location, fwhm = fwhm_min, status)
  measure_separation_objectives(
    peaks, width_convention = "fwhm", expected_analytes = names(fits),
    require_complete = TRUE, min_resolution = 1.5,
    method_program = methods[[x$run_id[1]]]$program, ...
  )
}
by_run <- split(width_report, width_report$run_id)
observed <- lapply(
  by_run, score_panel, objective_revision = "seven-target-uv-v1",
  max_runtime = 12, runtime_reference = 15
)
adjacent <- function(results) {
  bind_rows(lapply(results, `[[`, "pairs"), .id = "run_id") |>
    select(run_id, analyte_1, analyte_2, rt_1, rt_2, width_1, width_2, resolution)
}
pairs <- bind_rows(
  observed = adjacent(observed), predicted = adjacent(predictions), .id = "evidence"
)
critical <- function(results) {
  vapply(results, function(x) x$summary$critical_resolution, numeric(1))[runs$run_id]
}
resources <- bind_rows(lapply(observed, `[[`, "resources"), .id = "run_id")
panel_report <- runs |>
  mutate(
    source_critical_resolution = widths$source_critical_resolution[match(run_id, widths$run_id)],
    observed_critical_resolution = critical(observed),
    predicted_critical_resolution = critical(predictions),
    observed_meets_threshold = observed_critical_resolution >= 1.5,
    predicted_meets_threshold = predicted_critical_resolution >= 1.5
  ) |>
  left_join(select(resources, run_id, runtime_min = gradient_runtime,
                   solvent_ml = total_solvent_volume), by = "run_id", relationship = "one-to-one")
held_panels <- filter(panel_report, split == "holdout")
compared <- filter(held_panels, !is.na(observed_meets_threshold), !is.na(predicted_meets_threshold))
count(held_panels, observed_meets_threshold, predicted_meets_threshold) |>
  knitr::kable()
```

| observed_meets_threshold | predicted_meets_threshold |   n |
|:-------------------------|:--------------------------|----:|
| FALSE                    | FALSE                     |   1 |
| TRUE                     | FALSE                     |   4 |
| TRUE                     | TRUE                      |   7 |
| NA                       | FALSE                     |   2 |
| NA                       | TRUE                      |   2 |

Only **12 of 16** new gradients had seven usable assignments. The model
underestimated critical resolution in every one. At an illustrative
cutoff of 1.5, it flagged four gradients that cleared the observed
target-only cutoff. Just one complete gradient fell below the cutoff.
Two more predictions cleared 1.5 where the observed panel was
incomplete. We cannot tell whether those targets separated.

``` r

ggplot(compared, aes(y = reorder(sub("Experiment_", "", run_id), observed_critical_resolution))) +
  geom_vline(xintercept = 1.5, linetype = "dashed", colour = "grey45") +
  geom_segment(aes(x = predicted_critical_resolution, xend = observed_critical_resolution),
               colour = "grey75", linewidth = 0.8) +
  geom_point(aes(x = predicted_critical_resolution, colour = "Predicted"), size = 2.8) +
  geom_point(aes(x = observed_critical_resolution, colour = "Observed"), size = 2.8, shape = 17) +
  scale_colour_manual(NULL, values = c(Observed = "#00665e", Predicted = "#b24614")) +
  labs(x = "Critical resolution among seven targets", y = "Experiment") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "top", panel.grid.major.y = element_blank())
```

![All twelve predicted minimum resolutions fall below the corresponding
observed values. Four estimates fall below 1.5 when the observation
exceeds it.](howto-lc-retention_files/figure-html/critical-1.png)

## Does the error come from timing or width?

Replace one predicted quantity at a time with the observed value, then
sort the peaks again. Keep each width attached to its target. These are
retrospective diagnostics. The width predictions still use the original
model crossing, even when we replace the peak time for scoring.

``` r

eligible <- filter(panel_report, !is.na(observed_meets_threshold), !is.na(predicted_meets_threshold))
substitute_peaks <- function(time, width) {
  critical(lapply(by_run[eligible$run_id], function(x) {
    x$location <- x[[time]]
    x$fwhm_min <- x[[width]]
    score_panel(x)
  }))
}
panel_report <- mutate(
  panel_report,
  observed_time_predicted_width = substitute_peaks("location", "predicted_fwhm"),
  predicted_time_observed_width = substitute_peaks("predicted_time", "fwhm_min"),
  predicted_time_median_width = substitute_peaks("predicted_time", "median_fwhm")
)
errors <- panel_report |>
  filter(run_id %in% compared$run_id) |>
  summarise(across(
    c(predicted_critical_resolution, predicted_time_median_width,
      predicted_time_observed_width, observed_time_predicted_width),
    \(x) mean(abs(x - observed_critical_resolution))
  ))
tibble(
  Time = c("Predicted", "Predicted", "Predicted", "Observed"),
  Width = c("Predicted", "Training median", "Observed", "Predicted"),
  MAE = unlist(errors, use.names = FALSE)
) |> knitr::kable(digits = 2)
```

| Time      | Width           |  MAE |
|:----------|:----------------|-----:|
| Predicted | Predicted       | 2.38 |
| Predicted | Training median | 2.37 |
| Predicted | Observed        | 2.30 |
| Observed  | Predicted       | 0.70 |

Replacing the times reduced the error much more than replacing the
widths. Improving width error alone did little for critical resolution
compared with the median-width rule. The follow-up guide [investigates
timing
errors](https://jameshwade.github.io/measure/dev/articles/howto-lc-timing.md)
by changing the assumed column transit and gradient delay.

For each run with both sets of pairs, compare the two targets at the
minimum, allowing either order. Check elution order separately.

``` r

closest <- function(x) {
  i <- which.min(x$resolution)
  c(x$analyte_1[i], x$analyte_2[i])
}
order_checks <- lapply(compared$run_id, function(id) {
  obs <- observed[[id]]$pairs
  pred <- predictions[[id]]$pairs
  tibble(
    run_id = id,
    same_pair = setequal(closest(obs), closest(pred)),
    same_order = identical(obs$analyte_1, pred$analyte_1)
  )
}) |> bind_rows()
pairs |>
  filter(run_id == "Experiment_187") |>
  slice_min(resolution, by = evidence) |>
  select(evidence, analyte_1, analyte_2, rt_1, rt_2, resolution) |>
  knitr::kable(digits = 2)
```

| evidence | analyte_1 | analyte_2 | rt_1 | rt_2 | resolution |
|:---|:---|:---|---:|---:|---:|
| observed | 1-(p-Toluenesulfonyl)pyrrole-2-boronic acid MIDA ester | 1,3,5-Trimethoxybenzene | 3.88 | 4.13 | 1.43 |
| predicted | 1,3,5-Trimethoxybenzene | 1-(p-Toluenesulfonyl)pyrrole-2-boronic acid MIDA ester | 4.79 | 4.91 | 0.78 |

The model identified the critical pair on **8 of 12** gradients. It got
the full elution order right on 9. In experiment 187, the MIDA ester
eluted before trimethoxybenzene. The model picked that pair but reversed
their order.

## Can a high score still miss a hard limit?

For this example, require seven usable assignments, a minimum resolution
of 1.5 and a gradient no longer than 12 minutes. These are illustrative
review criteria. Apply them only to the observed UV peaks.

The score in
[`measure_separation_objectives()`](https://jameshwade.github.io/measure/dev/reference/measure_separation_objectives.md)
rewards detection first. A complete panel earns up to one more point for
separation. Once the peaks clear the resolution threshold, shorter runs
earn up to one additional point. We use 15 minutes as the scale for that
preference. It gives some credit to a 14-minute run even though the run
misses the 12-minute limit.

``` r

review <- function(result) {
  settings <- result$method
  result$summary |>
    select(n_detected, n_unresolved, n_pairs, n_resolved_pairs, critical_resolution,
           gradient_runtime, total_solvent_volume, tier_1_detection, tier_2_separation,
           tier_3_runtime, tier_score, acceptance_pass, status, method_feasible, warnings) |>
    mutate(
      method_revision = settings$method_revision,
      objective_revision = settings$objective_revision,
      width_convention = settings$width_convention,
      min_resolution = settings$min_resolution,
      max_runtime_min = settings$max_runtime,
      runtime_reference_min = settings$runtime_reference
    )
}
decisions <- observations |>
  distinct(run_id, split, source_id, method_id, assignment_revision) |>
  left_join(bind_rows(lapply(observed, review), .id = "run_id"),
            by = "run_id", relationship = "one-to-one")
decisions |>
  filter(run_id %in% paste0("Experiment_", c(136, 145, 148, 151, 187))) |>
  transmute(Run = sub("Experiment_", "", run_id), Targets = n_detected,
            Rs = critical_resolution, Minutes = gradient_runtime,
            Score = tier_score, Decision = status) |>
  knitr::kable(digits = 2)
```

| Run | Targets |   Rs | Minutes | Score | Decision                     |
|:----|--------:|-----:|--------:|------:|:-----------------------------|
| 136 |       1 |   NA |    9.26 |  0.13 | fail_unresolved_peaks        |
| 145 |       7 | 3.34 |   14.04 |  2.06 | fail_runtime_exceeded        |
| 148 |       6 |   NA |   11.81 |  0.86 | fail_incomplete_detection    |
| 151 |       7 | 4.21 |    9.27 |  2.38 | pass                         |
| 187 |       7 | 1.43 |    9.14 |  1.95 | fail_insufficient_resolution |

Experiment 145 scored above two but took too long. Experiment 187 was
fast enough but fell below the resolution cutoff. In experiments 136 and
148 the assignments were unresolved or missing. That prevents acceptance
and leaves the resolution unknown. Experiment 151 cleared all three
requirements.

Only **5 of 16** held-out injections met this rule. The result covers
the named targets and the analytical gradient. No instrument limits were
supplied, so `method_feasible` stays unknown even on passing rows.

## What the comparison leaves out

The archive’s own critical resolution answers a different question. It
uses the study’s fitted-peak analysis. Our calculation assumes Gaussian
peaks and ignores any unassigned neighbors. Across all 32 complete
injections, the two calculations fall on different sides of 1.5 in 11
cases. [Check what the rule
misses](https://jameshwade.github.io/measure/dev/articles/howto-lc-review.md)
traces ten of them to a small unnamed feature beside terpyridine.

Runtime and solvent volume cover the recorded gradient only. The same
guide estimates about 11 more minutes per injection from the recorded
start times. Instrument limits are unknown. Use this replay to identify
targets for investigation before ranking methods or accepting a
separation.

## Reproduce the comparison

The three derived tables are distributed under [CC BY
4.0](https://creativecommons.org/licenses/by/4.0/). The [extraction and
verification
scripts](https://github.com/JamesHWade/measure/tree/main/tools/chromatography/scouting)
document the source files, transformations and an independent numerical
check. The comparison tests this one mixture and these assumptions. It
does not qualify an instrument or reproduce the study’s optimizer.
