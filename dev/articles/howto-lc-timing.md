# Diagnose LC retention time errors

In the [seven-target
comparison](https://jameshwade.github.io/measure/dev/articles/howto-lc-retention.md),
a fitted linear solvent strength model missed one peak by more than
three minutes. On another gradient the same compound arrived over two
minutes earlier than predicted. Would accounting for the time it takes a
solvent change to reach the column help?

We’ll use the [MoSeS instrument runs by Haddadnia et
al.](https://doi.org/10.5281/zenodo.22109729) to vary two assumptions.
How long does a solvent change take to reach the column? How long does
the mobile phase take to pass through it? We’ll keep the gradients, peak
assignments, retention model and fitting loss fixed so we can see what
changes on new gradients and on repeat injections.

Allowing for a delay at the inlet explains much of the timing error in
these runs. Even so, the model still reverses the order of two nearby
peaks on two gradients.

## Check the observations first

``` r

library(measure)
library(dplyr)
library(ggplot2)

folder <- system.file("extdata", "lc-scouting", package = "measure", mustWork = TRUE)
knots <- read.csv(file.path(folder, "methods.csv"))
peaks <- read.csv(file.path(folder, "peaks.csv"), na.strings = "")
widths <- read.csv(file.path(folder, "widths.csv"), na.strings = "")
programs <- distinct(knots, run_id, method_id, split)
observations <- peaks |>
  left_join(programs, by = "run_id", relationship = "many-to-one") |>
  left_join(select(widths, run_id, analyte_id, feature_id, fwhm_min),
            by = c("run_id", "analyte_id", "feature_id"), relationship = "one-to-one") |>
  mutate(
    method_revision = "zenodo-v1", assignment_revision = "named-window-v1",
    time_unit = "min", source_id = paste0("zenodo:22109729/Sample7C/", run_id)
  )
observations |> count(split, status) |> knitr::kable()
```

| split   | status     |   n |
|:--------|:-----------|----:|
| holdout | missing    |   3 |
| holdout | observed   | 101 |
| holdout | unresolved |   8 |
| repeat  | observed   |  16 |
| repeat  | unresolved |  12 |
| train   | missing    |   2 |
| train   | observed   | 187 |
| train   | unresolved |  21 |

The source assigns a single time to several targets on some runs.
Withhold those assignments and keep missing times separate. Use only the
named peaks with unique times. A matching name and integration window do
not independently confirm identity.

The first gradient appears five times under different method IDs.
Compare the four targets we can follow individually across all five
injections. This checks repeatability on one program only.

``` r

repeat_ids <- c("Experiment_1", programs$run_id[programs$split == "repeat"])
scatter <- observations |>
  filter(run_id %in% repeat_ids, status == "observed") |>
  summarise(n = n(), spread_s = 60 * diff(range(location)), .by = analyte_id) |>
  filter(n == length(repeat_ids))
knitr::kable(scatter, digits = 2)
```

| analyte_id                                             |   n | spread_s |
|:-------------------------------------------------------|----:|---------:|
| Terpyridine                                            |   5 |      0.0 |
| 4-Bromo-2-nitrobenzoic acid                            |   5 |      0.2 |
| 1-(p-Toluenesulfonyl)pyrrole-2-boronic acid MIDA ester |   5 |      0.2 |
| 3,6-Dimethylcarbazole                                  |   5 |      1.2 |

Even the largest range here is only **1.2 seconds**. That gives us a
useful scale for interpreting errors on the new gradients.

Here’s what that spread looks like for 3,6-dimethylcarbazole. Keep the
original times so you can see how far the peak moves. Each line shows
the mean UV signal from 240 to 280 nm for one injection.

``` r

read.csv(file.path(folder, "uv-windows.csv")) |>
  inner_join(
    filter(peaks, run_id %in% repeat_ids, analyte_id == "3,6-Dimethylcarbazole"),
    by = c("run_id", "feature_id"), relationship = "many-to-one"
  ) |>
  mutate(injection = if_else(run_id == "Experiment_1", "First", "Repeat")) |>
  ggplot(aes(60 * time_min, uv, group = run_id,
             colour = injection, linetype = injection)) +
  geom_line(linewidth = 0.8, alpha = 0.8) +
  scale_x_continuous(breaks = seq(604, 624, 4)) +
  scale_colour_manual(values = c("#AA4619", "#006A78")) +
  scale_linetype_manual(values = c("solid", "longdash")) +
  labs(x = "Time at the detector (seconds)", y = "UV signal (archive units)",
       colour = NULL, linetype = NULL) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top", panel.grid.minor = element_blank())
```

![Five UV traces on the same detector clock. The peak near 613 seconds
in the first injection shifts right by at most 1.2 seconds on the four
repeats. The traces have similar heights and
widths.](howto-lc-timing_files/figure-html/repeat-injections-1.png)

The peaks overlap for most of their width. A prediction that’s off by
minutes would put the peak well outside this plot.

## Compare delays on training programs

Column hold-up contributes to the time a peak takes to reach the
detector. Inlet delay changes the solvent history. During that delay the
column receives the initial composition. Adding a constant to every
predicted peak time would miss this difference.

Use the same 0.4 mL/min flow of water and acetonitrile, each with 0.1%
formic acid. Assume constant temperature and zero post-column delay. The
original 0.65 minute hold-up came from the study’s simulator geometry.
Treat the recorded knots as programmed times and consider additional
inlet delays from zero to 1.5 minutes. The grid includes shorter column
transit times to test sensitivity to that assumption.

``` r

make_method <- function(x, hold = 0.65, dwell = 0) {
  program <- measure_gradient_program(
    data.frame(time = x$time, A = 1 - x$B, B = x$B, flow_rate = x$flow_rate),
    instrument_id = "Sample7C-system", column_id = "Sample7C-column",
    method_id = x$method_id[1], method_revision = "zenodo-v1"
  )
  measure_retention_method(
    program, "B", "water-ACN-0.1%FA", hold_up_time = hold, dwell_time = dwell,
    assume_constant_temperature = TRUE
  )
}
schedules <- split(knots, knots$run_id)
blocks <- programs |>
  filter(split == "train") |>
  mutate(fold_id = paste0("block-", ceiling(row_number() / 6)))
training <- inner_join(observations, select(blocks, run_id, fold_id),
                       by = "run_id", relationship = "many-to-one")
grid <- expand.grid(h = seq(40, 65, 5), d = seq(0, 150, 25)) |>
  transmute(candidate_id = sprintf("h%02d-d%03d", h, d),
            hold_up_time = h / 100, dwell_time = d / 100)
```

Divide the first 30 distinct gradients into five consecutive groups of
six. Each peak prediction uses a fit on the other 24 gradients. These
folds test transfer across programs within training. They can use both
earlier and later training runs. We have already seen the original
held-out errors, so this is a retrospective investigation of one
adaptive campaign.

``` r

profile <- measure_retention_timing(
  training, lapply(schedules[blocks$run_id], make_method), grid
)
scores <- summary(profile)
folds <- tidy(profile, "predictions")
chosen <- scores |> filter(status == "complete") |> slice_min(mae, n = 1)
stopifnot(nrow(chosen) == 1)
scores |> arrange(mae) |> head(5) |> knitr::kable(digits = 3)
```

| candidate_id | hold_up_time | dwell_time | model | loss | detector_delay | observed | compared | mae | status |
|:---|---:|---:|:---|:---|---:|---:|---:|---:|:---|
| h50-d100 | 0.50 | 1.00 | lss/1 | log | 0 | 187 | 187 | 0.103 | complete |
| h45-d100 | 0.45 | 1.00 | lss/1 | log | 0 | 187 | 187 | 0.120 | complete |
| h65-d075 | 0.65 | 0.75 | lss/1 | log | 0 | 187 | 187 | 0.123 | complete |
| h55-d100 | 0.55 | 1.00 | lss/1 | log | 0 | 187 | 187 | 0.141 | complete |
| h40-d100 | 0.40 | 1.00 | lss/1 | log | 0 | 187 | 187 | 0.143 | complete |

For **10 scenarios**, at least one observed peak was predicted outside
the recorded window. Withhold the score in each case. On the common set
of 187 observed training peaks, the lowest mean absolute error (MAE)
came from **0.5 minutes of hold-up and 1 minute of inlet delay**. Each
observed peak gets equal weight.

``` r

ggplot(scores, aes(dwell_time, hold_up_time)) +
  geom_tile(aes(fill = mae), colour = "white") +
  geom_text(aes(label = ifelse(is.na(mae), "miss", sprintf("%.2f", mae)),
                colour = !is.na(mae) & mae < 0.29), size = 3.2) +
  geom_tile(data = chosen, width = 0.25, height = 0.05, fill = NA,
            colour = "black", linewidth = 1) +
  scale_fill_gradient(low = "#12535a", high = "#f9e5b2", na.value = "grey93", guide = "none") +
  scale_colour_manual(values = c("black", "white"), guide = "none") +
  scale_x_continuous(breaks = unique(scores$dwell_time)) +
  scale_y_continuous(breaks = unique(scores$hold_up_time)) +
  labs(x = "Inlet delay (min)", y = "Column hold-up (min)",
       title = "Mean absolute error in minutes across five training folds") +
  theme_minimal(base_size = 11) +
  theme(panel.grid = element_blank())
```

![Errors are smallest near one minute of delay. Several long delays miss
observed peaks and have no
score.](howto-lc-timing_files/figure-html/surface-1.png)

## Keep the time of a solvent change fixed

In this model, a programmed solvent change reaches the column outlet
after the inlet delay plus column hold-up. The selected times add to
1.50 minutes. How much does the split matter? As a sensitivity check,
hold that sum fixed and move time from inlet delay to column transit in
0.05 minute steps. Include 0.70 minutes of transit, just below the
earliest observed training peak. Keep the original selection for our
primary comparison.

A grid compares clocks that you choose.
[`measure_retention_clock_fit()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_clock_fit.md)
estimates one from the training runs and reports how well they determine
it. The [model
comparison](https://jameshwade.github.io/measure/dev/articles/howto-lc-models.md)
tries it on these data.

``` r

total <- round(100 * (chosen$hold_up_time + chosen$dwell_time))
matched <- tibble(h = seq(40, 70, 5), d = total - h) |>
  transmute(candidate_id = sprintf("h%02d-d%03d", h, d),
            hold_up_time = h / 100, dwell_time = d / 100)
extra <- anti_join(matched, grid, by = "candidate_id")
follow_up <- measure_retention_timing(
  training, lapply(schedules[blocks$run_id], make_method), extra
)
scores <- bind_rows(initial = scores, sensitivity = summary(follow_up), .id = "stage")
folds <- bind_rows(folds, tidy(follow_up, "predictions"))
```

## Change one assumption at a time

Keep the original scenario and the two single changes as controls. Refit
the retention coefficients and the width multiplier for each analyte on
all 30 training programs. Predict the next 16 distinct gradients and
four repeat injections before joining the observations.

``` r

controls <- grid |>
  filter(hold_up_time %in% c(0.65, chosen$hold_up_time),
         dwell_time %in% c(0, chosen$dwell_time)) |>
  mutate(scenario = case_when(
    candidate_id == chosen$candidate_id ~ "Both",
    dwell_time != 0 ~ "Delay only",
    hold_up_time != 0.65 ~ "Hold-up only",
    .default = "Original"
  ))
cases <- bind_rows(controls, mutate(extra, scenario = candidate_id))
targets <- split(training, training$analyte_id)
new_runs <- filter(programs, split != "train")
refit_case <- function(i) {
  case <- cases[i, ]
  methods <- lapply(schedules, make_method, case$hold_up_time, case$dwell_time)
  fit_target <- function(data) {
    fit <- measure_retention_fit(data, methods[data$run_id], fit_revision = case$candidate_id)
    measure_retention_width_fit(fit, width_revision = case$candidate_id)
  }
  fits <- lapply(targets, fit_target)
  lapply(methods[new_runs$run_id], measure_predict_separation,
         fits = fits, expected_analytes = names(fits), min_resolution = 1.5)
}
results <- lapply(seq_len(nrow(cases)), refit_case)
names(results) <- cases$candidate_id
transfer <- lapply(results, function(set) {
  bind_rows(lapply(set, `[[`, "peaks"), .id = "run_id")
}) |>
  bind_rows(.id = "candidate_id") |>
  select(candidate_id, run_id, analyte_id, method_id, fit_revision, ln_k0, slope,
         prediction_status = status, predicted_time = retention_time,
         predicted_fwhm = fwhm_min, extrapolated, width_extrapolated) |>
  left_join(cases, by = "candidate_id", relationship = "many-to-one") |>
  left_join(observations, by = c("run_id", "analyte_id", "method_id"),
            relationship = "many-to-one") |>
  mutate(residual = location - predicted_time)
transfer_scores <- transfer |>
  summarise(
    observed = sum(status == "observed"), compared = sum(!is.na(residual)),
    mae_min = mean(abs(residual[status == "observed"])),
    width_mae_s = 60 * mean(abs((fwhm_min - predicted_fwhm)[status == "observed"])),
    .by = c(split, scenario)
  )
transfer_scores |>
  filter(scenario %in% controls$scenario) |>
  arrange(split, mae_min) |>
  knitr::kable(digits = 3)
```

| split   | scenario     | observed | compared | mae_min | width_mae_s |
|:--------|:-------------|---------:|---------:|--------:|------------:|
| holdout | Both         |      101 |      101 |   0.123 |       0.738 |
| holdout | Delay only   |      101 |      101 |   0.135 |       0.808 |
| holdout | Original     |      101 |      101 |   0.472 |       0.843 |
| holdout | Hold-up only |      101 |      101 |   0.536 |       0.856 |
| repeat  | Both         |       16 |       16 |   0.163 |       2.144 |
| repeat  | Original     |       16 |       16 |   0.337 |       1.028 |
| repeat  | Hold-up only |       16 |       16 |   0.453 |       1.063 |
| repeat  | Delay only   |       16 |       16 |   0.799 |       1.176 |

Changing hold-up alone made the error larger. **Delay alone** took
held-out error from 0.472 to 0.135 minutes, but raised repeat error from
0.337 to 0.799 minutes. For 3,6-dimethylcarbazole the delay-only model
missed the repeats by 3.15 minutes on average.

Changing **both** brought held-out error down to 0.123 minutes and
repeat error to 0.163. The average width error went up on repeats, from
1.03 to 2.14 seconds. All four repeats use one gradient and just four of
seven targets can be scored. They tell us little about other programs.

## Follow the errors to individual targets

For each target, compare the original and selected scenarios in minutes.
The last column counts peaks for which the new prediction was closer.

``` r

paired <- transfer |>
  filter(split == "holdout", scenario %in% c("Original", "Both"), status == "observed") |>
  select(run_id, analyte_id, location, scenario, residual) |>
  tidyr::pivot_wider(names_from = scenario, values_from = residual)
by_target <- paired |>
  summarise(n = n(), original = mean(abs(Original)), revised = mean(abs(Both)),
            closer = sum(abs(Both) < abs(Original)), .by = analyte_id) |>
  arrange(desc(revised))
knitr::kable(by_target, digits = 3)
```

| analyte_id | n | original | revised | closer |
|:---|---:|---:|---:|---:|
| 1-(p-Toluenesulfonyl)pyrrole-2-boronic acid MIDA ester | 13 | 0.807 | 0.301 | 13 |
| 3-Chloro-benzo\[B\]thiophene-2-carboxylic acid | 15 | 1.172 | 0.197 | 15 |
| 4-Bromo-2-nitrobenzoic acid | 15 | 0.190 | 0.105 | 9 |
| 2-Bromo-5-chloropyridine | 14 | 0.291 | 0.081 | 13 |
| 1,3,5-Trimethoxybenzene | 14 | 0.447 | 0.071 | 13 |
| Terpyridine | 15 | 0.070 | 0.068 | 1 |
| 3,6-Dimethylcarbazole | 15 | 0.357 | 0.058 | 14 |

The selected scenario was closer on **78 of 101** peaks. Terpyridine
improved on just one peak. That single improvement on experiment 124
outweighed the other small losses in its mean. The MIDA ester improved
on every usable new program but still had the largest mean error.

``` r

per_run <- paired |>
  summarise(before = mean(abs(Original)), after = mean(abs(Both)), n = n(), .by = run_id) |>
  mutate(label = paste0(sub("Experiment_", "", run_id), "  (", n, ")"))
ggplot(per_run, aes(y = reorder(label, before))) +
  geom_segment(aes(x = after, xend = before, yend = reorder(label, before)),
               colour = "grey72", linewidth = 0.8) +
  geom_point(aes(x = before, colour = "Original"), size = 2.6) +
  geom_point(aes(x = after, colour = "Both changes"), size = 2.9, shape = 17) +
  scale_colour_manual(NULL, values = c("Both changes" = "#00665e", Original = "#b24614")) +
  scale_x_continuous(limits = c(0, NA)) +
  labs(x = "Mean absolute timing error (min)", y = "Experiment (observed peaks)") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "top", panel.grid.major.y = element_blank())
```

![The mean error on observed peaks decreased on all 16 gradients.
Experiment 136 has just one usable
peak.](howto-lc-timing_files/figure-html/gradients-1.png)

Why can a delay correct errors in **both** directions? Look at
3-chlorobenzo\[b\]thiophene-2-carboxylic acid. Its fitted solvent
strength slope increased from 2.97 to 11.39 as we changed the clock.
That changes its response to composition throughout the gradient.

``` r

paired |>
  filter(startsWith(analyte_id, "3-Chloro-"), run_id %in% c("Experiment_147", "Experiment_193")) |>
  transmute(run_id, measured = location, original = location - Original,
            revised = location - Both) |>
  knitr::kable(digits = 3)
```

| run_id         | measured | original | revised |
|:---------------|---------:|---------:|--------:|
| Experiment_147 |   12.053 |    8.745 |  11.397 |
| Experiment_193 |    4.147 |    6.426 |   4.536 |

In experiment 147 the pump began a steep rise from 0.315 to 0.902
acetonitrile at 11.02 minutes. With the selected delay, that change
would reach the column inlet at 12.02 minutes. The revised prediction of
11.40 minutes still precedes its arrival. The shift in predicted time
comes from refitting under the earlier, shallower gradient.

Experiment 193 held near 0.330 until minute 5.19. The observed peak
arrived during this hold. Refitting moved the prediction back into the
hold, even though we increased the inlet delay.

## Check the separation

For each run, compare the minimum Gaussian resolution between adjacent
targets after ordering the peaks by time. Each peak keeps its own width.
Count the same critical pair in either order, then check the full order
separately. A missing or unresolved target leaves the observed
comparison unknown. The illustrative cutoff is 1.5.

``` r

measured <- filter(observations, split != "train")
observed <- lapply(split(measured, measured$run_id), function(x) {
  peaks <- transmute(x, peak_id = feature_id, analyte = analyte_id,
                     location, fwhm = fwhm_min, status)
  measure_separation_objectives(
    peaks, width_convention = "fwhm", expected_analytes = names(targets),
    require_complete = TRUE, min_resolution = 1.5
  )
})
closest <- function(pairs) {
  i <- which.min(pairs$resolution)
  c(pairs$analyte_1[i], pairs$analyte_2[i])
}
compare_panel <- function(set) {
  lapply(names(set), function(run) {
    obs <- observed[[run]]
    pred <- set[[run]]
    complete <- nrow(obs$pairs) > 0 && nrow(pred$pairs) > 0
    tibble(
      run_id = run,
      observed_critical_resolution = obs$summary$critical_resolution,
      predicted_critical_resolution = pred$summary$critical_resolution,
      observed_meets_threshold = observed_critical_resolution >= 1.5,
      predicted_meets_threshold = predicted_critical_resolution >= 1.5,
      same_pair = if (complete) setequal(closest(obs$pairs), closest(pred$pairs)) else NA,
      same_order = if (complete) identical(obs$pairs$analyte_1, pred$pairs$analyte_1) else NA
    )
  }) |> bind_rows()
}
panels <- lapply(results, compare_panel) |>
  bind_rows(.id = "candidate_id") |>
  left_join(new_runs, by = "run_id", relationship = "many-to-one") |>
  left_join(cases, by = "candidate_id", relationship = "many-to-one")
complete <- panels |> filter(split == "holdout", !is.na(same_order))
panel_scores <- complete |>
  summarise(
    n = n(), order = sum(same_order), pair = sum(same_pair),
    mae = mean(abs(predicted_critical_resolution - observed_critical_resolution)),
    false_pass = sum(predicted_meets_threshold & !observed_meets_threshold),
    false_fail = sum(!predicted_meets_threshold & observed_meets_threshold),
    .by = scenario
  )
panel_scores |> filter(scenario %in% controls$scenario) |> knitr::kable(digits = 2)
```

| scenario     |   n | order | pair |  mae | false_pass | false_fail |
|:-------------|----:|------:|-----:|-----:|-----------:|-----------:|
| Hold-up only |  12 |     9 |    8 | 2.42 |          0 |          7 |
| Original     |  12 |     9 |    8 | 2.38 |          0 |          4 |
| Both         |  12 |    10 |    7 | 0.91 |          0 |          1 |
| Delay only   |  12 |    11 |    7 | 0.91 |          0 |          1 |

Across the twelve complete panels, mean absolute error in minimum
resolution fell from **2.38 to 0.91**. The model flagged just one of the
eleven gradients that cleared the observed cutoff, down from four. There
was only one observed failure, experiment 187. All four scenarios
flagged it. The other four held-out panels lacked complete observations.

The identity of the critical pair remains a problem. It matched on seven
of twelve gradients, down from eight. Both remaining order reversals
involve the MIDA ester and trimethoxybenzene. In experiment 124 the
model put these peaks just 0.015 minutes apart, in the wrong order. The
measured gap was 0.197 minutes. Both predicted peaks were within their
respective retention support ranges.

``` r

transfer |>
  filter(scenario == "Both", run_id %in% c("Experiment_124", "Experiment_187"),
         grepl("MIDA|Trimethoxybenzene", analyte_id)) |>
  transmute(run_id, target = if_else(grepl("MIDA", analyte_id), "MIDA ester",
                                     "Trimethoxybenzene"),
            location, predicted_time, extrapolated) |>
  knitr::kable(digits = 3)
```

| run_id         | target            | location | predicted_time | extrapolated |
|:---------------|:------------------|---------:|---------------:|:-------------|
| Experiment_124 | MIDA ester        |    4.720 |          4.718 | FALSE        |
| Experiment_124 | Trimethoxybenzene |    4.917 |          4.703 | FALSE        |
| Experiment_187 | MIDA ester        |    3.883 |          4.281 | FALSE        |
| Experiment_187 | Trimethoxybenzene |    4.130 |          4.145 | FALSE        |

## How much does the split matter?

Compare all seven ways of allocating 1.50 minutes. The first three
errors below are mean absolute timing errors in minutes. The last two
columns count correct orders and critical pairs on the twelve complete
new gradients.

``` r

by_split <- transfer_scores |>
  select(scenario, split, mae_min) |>
  tidyr::pivot_wider(names_from = split, values_from = mae_min)
cases |>
  semi_join(matched, by = "candidate_id") |>
  left_join(select(scores, candidate_id, cv = mae), by = "candidate_id") |>
  left_join(by_split, by = "scenario") |>
  left_join(panel_scores, by = "scenario") |>
  arrange(hold_up_time) |>
  select(hold_up_time, dwell_time, cv, holdout, `repeat`, order, pair) |>
  knitr::kable(digits = 3)
```

| hold_up_time | dwell_time |    cv | holdout | repeat | order | pair |
|-------------:|-----------:|------:|--------:|-------:|------:|-----:|
|         0.40 |       1.10 | 0.112 |   0.129 |  0.207 |    10 |    6 |
|         0.45 |       1.05 | 0.107 |   0.126 |  0.185 |    10 |    6 |
|         0.50 |       1.00 | 0.103 |   0.123 |  0.163 |    10 |    7 |
|         0.55 |       0.95 | 0.098 |   0.121 |  0.141 |    11 |    7 |
|         0.60 |       0.90 | 0.093 |   0.118 |  0.119 |    11 |   10 |
|         0.65 |       0.85 | 0.086 |   0.113 |  0.097 |    11 |   10 |
|         0.70 |       0.80 | 0.081 |   0.107 |  0.076 |    11 |   10 |

At the original 0.65 minute hold-up, a delay of 0.85 minutes was enough
to bring held-out error to 0.113 minutes and repeat error to 0.097. The
predicted critical pair matched on ten gradients. The lowest timing
error in this follow-up occurs at the largest transit we tried. That
boundary result offers little evidence for assigning a physical value.
Even small differences in peak times can change the closest pair.

## What to measure next

The [retention model
comparison](https://jameshwade.github.io/measure/dev/articles/howto-lc-models.md)
keeps this clock fixed to check whether curvature or fitting directly in
minutes can correct the two order reversals and improve the repeat
widths.

The lowest grid score cannot identify the physical clock. For example,
if column transit and detector transit still add up to the same time,
the fitted intercept can absorb the change in column hold-up. The zero
detector delay here is an assumption. A delay can also compensate for an
imperfect solvent strength model.

Measure inlet delay and transit independently on the system of interest.
Then test the two targets whose order reversed on new gradients around
that composition range. Verify assignments and inspect nearby unassigned
peaks before using the model to choose a method.

The [reproduction
scripts](https://github.com/JamesHWade/measure/tree/main/tools/chromatography/scouting)
export all scenarios, folds, predictions and panel comparisons. The
three derived input tables retain the study’s [CC BY 4.0
license](https://creativecommons.org/licenses/by/4.0/).
