# Compare LC retention models

On two gradients the MIDA ester arrived before trimethoxybenzene. Our
[timing
comparison](https://jameshwade.github.io/measure/dev/articles/howto-lc-timing.md)
put them in the opposite order. Can we fix that by changing what we ask
the model to minimize?

Fitting the same model to errors in minutes got both pairs back in
order. Adding curvature improved the predicted times, too. Neither
change fixed the width error on repeat injections. We’ll use the [MoSeS
measurements by Haddadnia et
al.](https://doi.org/10.5281/zenodo.22109729) to see what each change
bought us.

## Change one choice at a time

The linear solvent strength model (LSS) uses a straight line for log
retention factor against strong solvent fraction. The quadratic model
adds one coefficient per target. Both use natural logs and a strong
solvent fraction between zero and one.

``` text
ln(k) = ln_k0 - slope × fraction + curvature × fraction²
```

Set curvature to zero to recover LSS. The sign of the squared term is
important when comparing coefficients across software.

For either law, `loss = "log"` fits the amount of column travel by the
observed peak time, on a log scale. A given error on that scale can mean
very different delays on a steep ramp and on a long hold.
`loss = "minutes"` starts at that fit, predicts when each peak will
reach the detector and minimizes squared time errors. Every observed
training peak must have a predicted crossing inside its acquisition
window.

Keep the clock from the earlier comparison. Assume 0.50 minutes of
column hold-up, 1.00 minute of inlet delay, zero detector delay and
constant temperature. The mobile phases are water and acetonitrile, each
with 0.1% formic acid. The earlier held-out errors motivated this
comparison, so the results are retrospective. We use the same
assignments and programs throughout.

``` r

library(measure)
library(dplyr)
library(ggplot2)

folder <- system.file("extdata", "lc-scouting", package = "measure", mustWork = TRUE)
knots <- read.csv(file.path(folder, "methods.csv"))
programs <- distinct(knots, run_id, method_id, split)
peaks <- read.csv(file.path(folder, "peaks.csv"), na.strings = "")
widths <- read.csv(file.path(folder, "widths.csv"), na.strings = "")
observations <- peaks |>
  left_join(programs, by = "run_id", relationship = "many-to-one") |>
  left_join(select(widths, run_id, analyte_id, feature_id, fwhm_min),
            by = c("run_id", "analyte_id", "feature_id"), relationship = "one-to-one") |>
  mutate(method_revision = "zenodo-v1", assignment_revision = "named-window-v1",
         time_unit = "min", source_id = paste0("zenodo:22109729/Sample7C/", run_id))
make_method <- function(x, hold = 0.50, dwell = 1.00) {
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
methods <- lapply(split(knots, knots$run_id), make_method)
blocks <- programs |>
  filter(split == "train") |>
  mutate(fold_id = paste0("block-", ceiling(row_number() / 6)))
training <- inner_join(observations, select(blocks, run_id, fold_id),
                       by = "run_id", relationship = "many-to-one")
cases <- expand.grid(model = c("lss", "quadratic"), loss = c("log", "minutes"),
                     stringsAsFactors = FALSE) |>
  mutate(candidate_id = paste(model, loss, sep = "-"))
```

## Compare predictions within training

Leave out six consecutive programs at a time from the first 30 distinct
gradients. Refit every target on the other 24. Each model gets the same
five folds. A missed observed peak or failed fit leaves the score
missing. Keep unresolved assignments and missing observations in the
exported data.

``` r

compare_folds <- function(case) {
  clock <- data.frame(candidate_id = case$candidate_id, hold_up_time = 0.5,
                      dwell_time = 1)
  measure_retention_timing(training, methods[blocks$run_id], clock,
                           model = case$model, loss = case$loss)
}
scenarios <- split(cases, cases$candidate_id)
validation <- lapply(scenarios, compare_folds)
scores <- bind_rows(lapply(validation, summary))
folds <- bind_rows(lapply(validation, tidy, type = "predictions"))
scores |>
  select(candidate_id, observed, compared, mae, status) |>
  knitr::kable(digits = 4)
```

| candidate_id      | observed | compared |    mae | status   |
|:------------------|---------:|---------:|-------:|:---------|
| lss-log           |      187 |      187 | 0.1026 | complete |
| lss-minutes       |      187 |      187 | 0.0556 | complete |
| quadratic-log     |      187 |      187 | 0.0380 | complete |
| quadratic-minutes |      187 |      187 | 0.0324 | complete |

All four combinations predicted the same 187 observed peaks. The lowest
mean absolute error (MAE) in minutes came from the quadratic model
fitted in minutes. Keep all four combinations for the remaining checks.

## How well can we estimate curvature?

Refit on the 30 training programs. Estimate an effective plate count
separately for each target and fit, using the same measured widths.
Check the local standard error of curvature and the condition number of
the residual Jacobian. A large condition number warns that changes in
one coefficient can offset changes in another.

``` r

targets <- split(training, training$analyte_id)
fit_case <- function(case) {
  lapply(targets, function(x) {
    fit <- measure_retention_fit(x, methods[x$run_id], model = case$model,
                                 loss = case$loss, fit_revision = case$candidate_id)
    measure_retention_width_fit(fit, width_revision = case$candidate_id)
  })
}
models <- lapply(scenarios, fit_case)
diagnose <- function(width) {
  fit <- width$retention
  coefficients <- tidy(fit)
  term <- match("curvature", coefficients$term)
  summary(fit) |>
    transmute(analyte_id, model, loss, observed, df, sigma, condition_number,
              ln_k0 = fit$coefficients[["ln_k0"]], slope = fit$coefficients[["slope"]],
              curvature = coefficients$estimate[term],
              curvature_se = coefficients$std.error[term],
              effective_plates = width$effective_plates)
}
fits <- lapply(models, function(x) bind_rows(lapply(x, diagnose))) |>
  bind_rows(.id = "candidate_id")
fits |>
  filter(candidate_id == "quadratic-minutes") |>
  select(analyte_id, observed, curvature, curvature_se, condition_number) |>
  knitr::kable(digits = 2)
```

| analyte_id | observed | curvature | curvature_se | condition_number |
|:---|---:|---:|---:|---:|
| 1-(p-Toluenesulfonyl)pyrrole-2-boronic acid MIDA ester | 24 | 26.55 | 2.08 | 806.56 |
| 1,3,5-Trimethoxybenzene | 22 | 11.77 | 1.90 | 1241.86 |
| 2-Bromo-5-chloropyridine | 28 | 4.61 | 0.33 | 389.73 |
| 3-Chloro-benzo\[B\]thiophene-2-carboxylic acid | 27 | 16.00 | 2.01 | 986.66 |
| 3,6-Dimethylcarbazole | 28 | 6.15 | 1.14 | 333.07 |
| 4-Bromo-2-nitrobenzoic acid | 29 | 8.62 | 0.24 | 344.54 |
| Terpyridine | 29 | 12.25 | 0.74 | 200.67 |

Trimethoxybenzene has only 22 usable training peaks and the largest
condition number here. For 3,6-dimethylcarbazole, changing the loss
moved curvature from −1.12 (standard error 1.21) to 6.15 (1.14). The
standard errors condition on the clock, assignments and error model.
Even the sign can depend on those choices.

## Predict the next 16 gradients and four repeats

Each gradient gets seven predictions before we join the measured peaks.
Time errors are in minutes and full width at half maximum (FWHM) errors
are in seconds. Compute the means across observed peaks, leaving them
missing if any observed peak has no prediction.

``` r

new_runs <- filter(programs, split != "train")
predictions <- lapply(models, function(fits) {
  lapply(methods[new_runs$run_id], measure_predict_separation,
         fits = fits, expected_analytes = names(targets))
})
transfer <- lapply(predictions, function(x) {
  bind_rows(lapply(x, `[[`, "peaks"), .id = "run_id")
}) |>
  bind_rows(.id = "candidate_id") |>
  select(candidate_id, run_id, analyte_id, method_id, prediction_status = status,
         predicted_time = retention_time, predicted_fwhm = fwhm_min,
         extrapolated, width_extrapolated, outside_hull, increasing_k) |>
  left_join(select(observations, run_id, analyte_id, method_id, split,
                   feature_id, status, location, fwhm_min),
            by = c("run_id", "analyte_id", "method_id"), relationship = "many-to-one") |>
  mutate(residual = location - predicted_time)
transfer_scores <- transfer |>
  filter(status == "observed") |>
  summarise(n = n(), misses = sum(is.na(predicted_time)),
            time_mae_min = mean(abs(residual)),
            width_mae_s = 60 * mean(abs(fwhm_min - predicted_fwhm)),
            .by = c(candidate_id, split))
knitr::kable(transfer_scores, digits = 4)
```

| candidate_id      | split   |   n | misses | time_mae_min | width_mae_s |
|:------------------|:--------|----:|-------:|-------------:|------------:|
| lss-log           | holdout | 101 |      0 |       0.1235 |      0.7383 |
| lss-log           | repeat  |  16 |      0 |       0.1629 |      2.1439 |
| lss-minutes       | holdout | 101 |      0 |       0.0730 |      0.6836 |
| lss-minutes       | repeat  |  16 |      0 |       0.1366 |      2.6945 |
| quadratic-log     | holdout | 101 |      0 |       0.0532 |      0.5889 |
| quadratic-log     | repeat  |  16 |      0 |       0.1650 |      2.0256 |
| quadratic-minutes | holdout | 101 |      0 |       0.0454 |      0.5552 |
| quadratic-minutes | repeat  |  16 |      0 |       0.0119 |      2.0611 |

On new gradients, changing only the loss reduced timing error from 0.123
to 0.073 minutes. Changing only the law brought it to 0.053 minutes.
Together they reduced it to 0.045 minutes, about 2.7 seconds. The
combined change helped on every gradient, though experiment 136 had only
one usable peak.

``` r

by_run <- transfer |>
  filter(status == "observed", split == "holdout") |>
  summarise(seconds = mean(abs(residual)) * 60, .by = c(run_id, candidate_id)) |>
  tidyr::pivot_wider(names_from = candidate_id, values_from = seconds) |>
  mutate(experiment = sub("Experiment_", "", run_id))
ggplot(by_run, aes(y = reorder(experiment, `lss-log`))) +
  geom_segment(aes(x = `quadratic-minutes`, xend = `lss-log`,
                   yend = reorder(experiment, `lss-log`)), colour = "grey75") +
  geom_point(aes(x = `lss-log`, colour = "LSS, log"), size = 2.6) +
  geom_point(aes(x = `quadratic-minutes`, colour = "Quadratic, minutes"),
             shape = 17, size = 3) +
  scale_colour_manual(NULL, values = c("LSS, log" = "#b24614",
                                       "Quadratic, minutes" = "#00665e")) +
  scale_x_continuous(limits = c(0, NA)) +
  labs(x = "Mean absolute time error (seconds)", y = "Experiment") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "top", panel.grid.major.y = element_blank())
```

![Mean time errors decline on each of the 16 new gradients. Experiment
124 has the largest remaining
error.](howto-lc-models_files/figure-html/errors-1.png)

Positive curvature can turn the fitted curve upward at high solvent
fractions. Check for this along the inlet history up to each peak. Also
check how much the prediction depends on compositions seen together in
training. The quadratic model depends on the weighted averages of the
fraction and its square. The weights are proportional to the reciprocal
retention factor up to each crossing.

``` r

transfer |>
  filter(candidate_id == "quadratic-minutes", split == "holdout", status == "observed") |>
  count(increasing_k, extrapolated, outside_hull) |>
  knitr::kable()
```

| increasing_k | extrapolated | outside_hull |   n |
|:-------------|:-------------|:-------------|----:|
| FALSE        | FALSE        | FALSE        |  57 |
| FALSE        | FALSE        | TRUE         |  34 |
| FALSE        | TRUE         | TRUE         |  10 |

None of these 101 predictions reached an increasing part of the curve.
Ten fell outside the training range of average fraction. Another 34 fell
inside that range but outside the convex hull of the two training
averages. This is a caution about the combination of exposures. Even
intermediate isocratic compositions can trigger it.

## Revisit the two reversals

Subtract the trimethoxybenzene time from the MIDA ester time. A negative
gap puts the MIDA ester first. Here are the gaps in seconds.

``` r

transfer |>
  filter(run_id %in% c("Experiment_124", "Experiment_187"),
         grepl("MIDA|Trimethoxybenzene", analyte_id)) |>
  mutate(ester = grepl("MIDA", analyte_id)) |>
  summarise(measured = 60 * (location[ester] - location[!ester]),
            predicted = 60 * (predicted_time[ester] - predicted_time[!ester]),
            .by = c(run_id, candidate_id)) |>
  tidyr::pivot_wider(names_from = candidate_id, values_from = predicted) |>
  knitr::kable(digits = 2)
```

| run_id         | measured | lss-log | lss-minutes | quadratic-log | quadratic-minutes |
|:---------------|---------:|--------:|------------:|--------------:|------------------:|
| Experiment_124 |    -11.8 |    0.90 |      -13.96 |        -14.91 |            -16.09 |
| Experiment_187 |    -14.8 |    8.14 |      -10.35 |        -12.45 |            -14.03 |

## Does the separation meet the cutoff?

Order the targets independently for the measured and predicted panels.
Compare the closest pair regardless of order, the full sequence and the
minimum Gaussian resolution. Only twelve gradients have seven usable
observations. Use 1.5 as an illustrative resolution cutoff.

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
panels <- lapply(predictions, compare_panel) |>
  bind_rows(.id = "candidate_id") |>
  left_join(new_runs, by = "run_id", relationship = "many-to-one")
panel_scores <- panels |>
  filter(split == "holdout", !is.na(observed_critical_resolution)) |>
  summarise(
    n = n(), order = sum(same_order), pair = sum(same_pair),
    mae = mean(abs(predicted_critical_resolution - observed_critical_resolution)),
    false_pass = sum(predicted_meets_threshold & !observed_meets_threshold),
    false_fail = sum(!predicted_meets_threshold & observed_meets_threshold),
    .by = candidate_id
  )
knitr::kable(panel_scores, digits = 3)
```

| candidate_id      |   n | order | pair |   mae | false_pass | false_fail |
|:------------------|----:|------:|-----:|------:|-----------:|-----------:|
| lss-log           |  12 |    10 |    7 | 0.911 |          0 |          1 |
| lss-minutes       |  12 |    12 |   12 | 0.831 |          0 |          1 |
| quadratic-log     |  12 |    12 |   12 | 0.769 |          0 |          1 |
| quadratic-minutes |  12 |    12 |   12 | 0.719 |          0 |          1 |

All three alternatives found the right order and closest pair on every
complete gradient. All four models still rejected experiment 124. The
quadratic fit in minutes put 2-bromo-5-chloropyridine and the MIDA ester
only 5.0 seconds apart, versus 11.2 seconds measured. It overestimated
their widths as well. Predicted minimum resolution was 0.89, compared
with 2.75 measured. You can [work through this
prediction](https://jameshwade.github.io/measure/dev/articles/lc-separation.md)
using just the scouting data that come with measure.

The bars below span one FWHM, centered at each peak. They show the
widths used to calculate resolution.

``` r

pair <- transfer |>
  filter(candidate_id == "quadratic-minutes", run_id == "Experiment_124",
         grepl("MIDA|chloropyridine", analyte_id)) |>
  mutate(target = if_else(grepl("MIDA", analyte_id), "MIDA ester", "2-Bromo-5-chloropyridine"))
bind_rows(
  Measured = transmute(pair, target, time = location, width = fwhm_min),
  Predicted = transmute(pair, target, time = predicted_time, width = predicted_fwhm),
  .id = "source"
) |>
  ggplot(aes(y = source, colour = target)) +
  geom_segment(aes(x = time - width / 2, xend = time + width / 2,
                   yend = source), linewidth = 2, alpha = 0.6) +
  geom_point(aes(x = time, shape = target), size = 3) +
  scale_colour_manual(values = c("#00665e", "#b24614")) +
  labs(x = "Detector time (min)", y = NULL, colour = NULL, shape = NULL) +
  theme_minimal(base_size = 11) +
  theme(legend.position = "top", panel.grid.major.y = element_blank())
```

![On experiment 124 the predicted peaks are closer and wider than the
measured peaks. The MIDA ester prediction is nearly twelve seconds
early.](howto-lc-models_files/figure-html/gap-width-1.png)

Experiment 187 was the only measured failure. The same model predicted
1.496, just below the cutoff. Compare unrounded values when a decision
is this close.

## Why keep checking widths?

The four repeats revisit the very first training gradient. Only four
targets have usable assignments on those injections. Compare widths in
seconds and check the range across injections.

``` r

transfer |>
  filter(candidate_id == "quadratic-minutes", split == "repeat", status == "observed") |>
  summarise(measured = 60 * mean(fwhm_min), predicted = 60 * mean(predicted_fwhm),
            spread = 60 * diff(range(fwhm_min)), .by = analyte_id) |>
  knitr::kable(digits = 2)
```

| analyte_id | measured | predicted | spread |
|:---|---:|---:|---:|
| 1-(p-Toluenesulfonyl)pyrrole-2-boronic acid MIDA ester | 4.05 | 2.73 | 0.2 |
| 3,6-Dimethylcarbazole | 9.35 | 15.36 | 0.2 |
| 4-Bromo-2-nitrobenzoic acid | 3.65 | 2.96 | 0.2 |
| Terpyridine | 1.85 | 1.63 | 0.2 |

For 3,6-dimethylcarbazole the width error was about six seconds. Its
measured widths spanned only 0.20 seconds. Better retention times left a
substantial error in the constant-plate width prediction. The [peak
width
investigation](https://jameshwade.github.io/measure/dev/articles/howto-lc-widths.md)
checks the integration boundaries and tests the impact on separation
decisions.

## How often would each gradient pass?

A yes or no at 1.5 hides how close a prediction is.
[`measure_separation_probability()`](https://jameshwade.github.io/measure/dev/reference/measure_separation_probability.md)
draws coefficients, plate counts and peak errors from the quadratic fits
in minutes. It reports the share of 1,000 draws in which all seven
targets separate. Compare it with the measured outcome on the twelve
complete gradients.

``` r

held_out <- filter(new_runs, split == "holdout")
chance <- measure_separation_probability(
  models[["quadratic-minutes"]], unname(methods[held_out$run_id]), names(targets),
  seed = 1, draws = 1000
)
panel_chance <- chance$summary |>
  mutate(run_id = held_out$run_id) |>
  inner_join(
    filter(panels, candidate_id == "quadratic-minutes", !is.na(observed_critical_resolution)) |>
      select(run_id, measured = observed_critical_resolution),
    by = "run_id"
  ) |>
  transmute(
    run_id, probability, low = resolution_q05, high = resolution_q95, measured,
    inside = measured >= low & measured <= high, n_extrapolated
  ) |>
  arrange(probability)
knitr::kable(panel_chance, digits = 2)
```

| run_id         | probability |  low | high | measured | inside | n_extrapolated |
|:---------------|------------:|-----:|-----:|---------:|:-------|---------------:|
| Experiment_124 |        0.14 | 0.09 | 1.77 |     2.75 | FALSE  |              1 |
| Experiment_187 |        0.38 | 0.79 | 1.97 |     1.43 | TRUE   |              0 |
| Experiment_195 |        0.99 | 1.91 | 3.82 |     3.86 | FALSE  |              0 |
| Experiment_170 |        1.00 | 2.47 | 4.88 |     3.77 | TRUE   |              0 |
| Experiment_188 |        1.00 | 2.09 | 3.84 |     3.10 | TRUE   |              0 |
| Experiment_128 |        1.00 | 3.37 | 6.51 |     3.89 | TRUE   |              2 |
| Experiment_134 |        1.00 | 2.68 | 5.12 |     3.43 | TRUE   |              1 |
| Experiment_145 |        1.00 | 2.18 | 3.98 |     3.34 | TRUE   |              0 |
| Experiment_147 |        1.00 | 2.38 | 4.66 |     4.58 | TRUE   |              3 |
| Experiment_151 |        1.00 | 2.93 | 5.00 |     4.21 | TRUE   |              1 |
| Experiment_184 |        1.00 | 2.60 | 4.89 |     4.34 | TRUE   |              1 |
| Experiment_196 |        1.00 | 2.71 | 4.67 |     5.33 | FALSE  |              0 |

The one gradient that failed when measured, experiment 187, got a
probability of 0.38. Ten of the eleven that passed got at least 0.99.
The other is experiment 124 again. The measured resolution fell inside
the 5% to 95% range on 9 of 12 gradients.

Six of these gradients have at least one target outside its training
range, and all six separated the targets when measured. Treating the
flag as a failure would have turned down five gradients that the model
otherwise got right. Six is too few to say that extrapolation is safe.
The function reports the flag next to the probability and leaves the
choice to you.

This check looks back at gradients we have already studied. One failure
can’t tell us how often a high probability is wrong.

## Can these runs tell us the clock?

We assumed 0.50 minutes of hold-up and 1.00 minute of inlet delay.
[`measure_retention_clock_fit()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_clock_fit.md)
estimates either one along with the coefficients of all seven targets.
Use the 30 training programs only. Hold the hold-up time at 0.50 and
then at 0.65 minutes, the value from the study’s simulator geometry.
Then estimate both.

``` r

fit_clock <- function(model, hold, estimate) {
  tryCatch(
    measure_retention_clock_fit(
      training, lapply(split(knots, knots$run_id)[blocks$run_id], make_method, hold = hold),
      estimate = estimate, model = model
    ),
    measure_retention_calibration_error = identity
  )
}
both <- c("hold_up_time", "dwell_time")
clocks <- list(
  `quadratic, hold-up 0.50` = fit_clock("quadratic", 0.50, "dwell_time"),
  `quadratic, hold-up 0.65` = fit_clock("quadratic", 0.65, "dwell_time"),
  `quadratic, both` = fit_clock("quadratic", 0.50, both),
  `LSS, hold-up 0.50` = fit_clock("lss", 0.50, "dwell_time"),
  `LSS, both` = fit_clock("lss", 0.50, both)
)
failed <- vapply(clocks, inherits, logical(1), "error")
lapply(clocks[!failed], summary) |>
  bind_rows(.id = "fit") |>
  select(fit, hold_up_time, hold_up_std_error, dwell_time, dwell_std_error) |>
  knitr::kable(digits = 3)
```

| fit | hold_up_time | hold_up_std_error | dwell_time | dwell_std_error |
|:---|---:|---:|---:|---:|
| quadratic, hold-up 0.50 | 0.500 | 0.000 | 1.012 | 0.026 |
| quadratic, hold-up 0.65 | 0.650 | 0.000 | 0.915 | 0.023 |
| quadratic, both | 0.177 | 0.187 | 1.221 | 0.159 |
| LSS, hold-up 0.50 | 0.500 | 0.000 | 1.072 | 0.023 |

``` r

cat(conditionMessage(clocks[[which(failed)]]))
```

    ## The best hold-up time is on a limit.
    ## ℹ It must be positive and leave every observed peak after transit. Measure it
    ##   and hold it fixed.

The delay is well determined **once the hold-up time is known**. At 0.50
minutes of hold-up it comes out at 1.01 minutes with a standard error of
0.03. At 0.65 minutes it comes out at 0.92.

These runs don’t determine the hold-up time. The quadratic fit puts it
at 0.18 minutes with a standard error of 0.19, so both 0.50 and 0.65 are
within about two and a half standard errors. The linear law keeps asking
for more hold-up until it runs into the earliest observed peak, and the
function refuses to return a clock.

Do the fitted clocks predict new gradients better?

``` r

clock_errors <- lapply(clocks[!failed], function(clock) {
  timed <- lapply(split(knots, knots$run_id)[new_runs$run_id], make_method,
                  hold = tidy(clock)$estimate[1], dwell = tidy(clock)$estimate[2])
  lapply(clock$fits, predict, newdata = timed) |>
    bind_rows() |>
    select(analyte_id, method_id, predicted = retention_time) |>
    inner_join(filter(observations, status == "observed"),
               by = c("analyte_id", "method_id"), relationship = "one-to-one") |>
    summarise(mae_min = mean(abs(location - predicted)), .by = split)
}) |>
  bind_rows(.id = "fit") |>
  tidyr::pivot_wider(names_from = split, values_from = mae_min)
knitr::kable(clock_errors, digits = 3)
```

| fit                     | holdout | repeat |
|:------------------------|--------:|-------:|
| quadratic, hold-up 0.50 |   0.045 |  0.013 |
| quadratic, hold-up 0.65 |   0.052 |  0.011 |
| quadratic, both         |   0.030 |  0.024 |
| LSS, hold-up 0.50       |   0.066 |  0.141 |

Estimating both constants cut the error on new gradients from 0.045 to
0.030 minutes. It nearly doubled the error on the repeat injections,
from 0.013 to 0.024. At 0.4 mL/min, 0.18 minutes is 0.07 mL, which is
hard to square with the study’s own column geometry. The clock is making
up for error in the retention law. Use it to predict if it helps, but
don’t report it as the column’s hold-up time.

The detector gives another clue. Its first peak comes at 0.51 minutes in
the gradients that start at 41% acetonitrile, and never earlier in any
run. Unless that material is kept out of the pores, the hold-up time
can’t be much longer, which argues against 0.65. The peak has no name,
so it’s a clue and not a measurement. One injection of an unretained
compound would settle the question. Then pass its standard error as
`held_std_error`.

The [reproduction
scripts](https://github.com/JamesHWade/measure/tree/main/tools/chromatography/scouting)
export the fold predictions, full fits, transfer results and panel
comparisons. The input tables retain the source’s [CC BY 4.0
license](https://creativecommons.org/licenses/by/4.0/).
