# Diagnose LC peak width errors

Our [retention model
comparison](https://jameshwade.github.io/measure/dev/articles/howto-lc-models.md)
left us with a puzzle. We predicted that the 3,6-dimethylcarbazole peak
would be 15.36 seconds wide at half height. Across four repeat
injections it averaged just 9.35 seconds. Could the way we measure width
account for six seconds?

We’ll check the detector signal first. Then we’ll see why a model that
brings the prediction down to 8.90 seconds and reduces mean absolute
width error across 16 new gradients gets fewer separations right. You
can [try two of those
gradients](https://jameshwade.github.io/measure/dev/articles/lc-separation.md)
or skip to the [comparison with Neue-Kuss and
MoSeS](#benchmark-against-other-methods).

## Check the signal first

Use the [MoSeS archive by Haddadnia et
al.](https://doi.org/10.5281/zenodo.22109729) and keep the authors’
assigned full widths at half maximum (FWHM) as the reference throughout.
The [experiment
code](https://github.com/fsk-lab/lcbo/blob/35098fb88e19cdc0786ed416dec92aa9f833cc2f/lcbo/routines/experiment.py#L130-L175)
exports fitted peak widths. In [MoSeS
1.0.0](https://gitlab.com/aspuru-guzik-group/self-driving-lab/instruments/moses/-/blob/f8aaa937591548dacf8b669657bc4d7dfb4a997a/src/moses/datatypes/peak.py#L143-162)
the half-prominence crossings are rounded to sample indices. The
detector sampled every 0.20 seconds. The exact software revision used
during the campaign is unknown.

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
make_method <- function(x) {
  program <- measure_gradient_program(
    data.frame(time = x$time, A = 1 - x$B, B = x$B, flow_rate = x$flow_rate),
    instrument_id = "Sample7C-system", column_id = "Sample7C-column",
    method_id = x$method_id[1], method_revision = "zenodo-v1"
  )
  measure_retention_method(
    program, "B", "water-ACN-0.1%FA", hold_up_time = 0.50, dwell_time = 1.00,
    assume_constant_temperature = TRUE
  )
}
methods <- lapply(split(knots, knots$run_id), make_method)
blocks <- programs |>
  filter(split == "train") |>
  mutate(fold_id = paste0("block-", ceiling(row_number() / 6)))
training <- inner_join(observations, select(blocks, run_id, fold_id),
                       by = "run_id", relationship = "many-to-one")
```

Take a separate look at the detector signal using the mean across [240
to 280
nm](https://github.com/fsk-lab/lcbo/blob/35098fb88e19cdc0786ed416dec92aa9f833cc2f/scripts/configs/thermo_experiment_config.json#L10-L16).
Use the rounded integration boundaries, then expand each end by 1.2
seconds. Subtract the line joining the two endpoints and interpolate the
nearest half-height crossings. This check assumes a single local peak.
It cannot reproduce the fitted skew or separate overlapping signals.

``` r

windows <- read.csv(file.path(folder, "uv-windows.csv"))
uv_trace <- function(x, pad) {
  z <- filter(x, time_min >= start_min - pad, time_min <= end_min + pad)
  t <- z$time_min
  ends <- c(1, length(t))
  y <- z$uv - approx(t[ends], z$uv[ends], xout = t)$y
  mutate(z, height = y / max(y))
}
crossings <- function(x) {
  i <- which.max(x$height)
  left <- max(which(seq_along(x$height) < i & x$height <= 0.5))
  right <- min(which(seq_along(x$height) > i & x$height <= 0.5))
  half <- function(idx) approx(x$height[idx], x$time_min[idx], 0.5)$y
  60 * (half((right - 1):right) - half(left:(left + 1)))
}
uv_check <- windows |>
  group_by(run_id, feature_id) |>
  summarise(window_s = crossings(uv_trace(pick(time_min, start_min, end_min, uv), 0)),
            expanded_s = crossings(uv_trace(pick(time_min, start_min, end_min, uv), 0.02)),
            .groups = "drop") |>
  left_join(select(observations, run_id, feature_id, analyte_id, fwhm_min),
            by = c("run_id", "feature_id"), relationship = "one-to-one") |>
  mutate(fitted_s = 60 * fwhm_min, .keep = "unused")
uv_check |>
  mutate(target = case_when(
    grepl("MIDA", analyte_id) ~ "MIDA ester",
    grepl("chloro", analyte_id) ~ "Bromochloropyridine",
    grepl("Trimethoxy", analyte_id) ~ "Trimethoxybenzene",
    TRUE ~ "Dimethylcarbazole"
  )) |>
  select(run_id, target, fitted_s, window_s, expanded_s) |>
  knitr::kable(digits = 2)
```

| run_id         | target              | fitted_s | window_s | expanded_s |
|:---------------|:--------------------|---------:|---------:|-----------:|
| Experiment_1   | Dimethylcarbazole   |      9.4 |     8.66 |       8.97 |
| Experiment_124 | Bromochloropyridine |      2.6 |     2.55 |       2.71 |
| Experiment_124 | MIDA ester          |      2.2 |     2.23 |       2.36 |
| Experiment_131 | Dimethylcarbazole   |      9.4 |     8.69 |       9.01 |
| Experiment_132 | Dimethylcarbazole   |      9.4 |     8.64 |       8.95 |
| Experiment_133 | Dimethylcarbazole   |      9.2 |     8.62 |       8.95 |
| Experiment_183 | Dimethylcarbazole   |      9.4 |     8.70 |       9.03 |
| Experiment_187 | MIDA ester          |      7.2 |     7.12 |       7.47 |
| Experiment_187 | Trimethoxybenzene   |      5.0 |     4.85 |       5.05 |

``` r

windows |>
  filter(feature_id == "peak-6", run_id %in% programs$run_id[programs$split == "repeat"]) |>
  group_by(run_id) |>
  group_modify(\(x, key) uv_trace(x, 0.02)) |>
  mutate(seconds = 60 * (time_min - time_min[which.max(height)])) |>
  ggplot(aes(seconds, height, group = run_id)) +
  geom_line(colour = "#126762", alpha = 0.65, linewidth = 0.8) +
  geom_hline(yintercept = 0.5, linetype = 3) +
  annotate("segment", x = -15.36 / 2, xend = 15.36 / 2,
           y = 0.62, yend = 0.62, colour = "#ae4815", linewidth = 1.3) +
  annotate("text", x = 0, y = 0.69, label = "Constant plates   15.36 s",
           colour = "#8a390f") +
  labs(x = "Seconds from the signal maximum", y = "Relative UV signal",
       caption = "The horizontal bar shows predicted width, centered for comparison.") +
  theme_minimal(base_size = 11)
```

![The four normalized repeat signals nearly coincide. Both interpolated
and fitted half-height widths are much narrower than the original
prediction.](howto-lc-widths_files/figure-html/repeat-traces-1.png)

On the four repeats, the two window choices give widths between 8.62 and
9.03 seconds. The archived fits span 9.20 to 9.40 seconds. Neither the
sample interval nor the changed boundaries can account for a prediction
above 15 seconds. The repeats all revisit Experiment 1, so they tell us
little about transfer to a new gradient.

## Fit the widths again

Keep the quadratic retention law fitted to errors in minutes. Assume
0.50 minutes of hold-up, 1.00 minute of dwell time, zero detector delay
and constant temperature. These assumptions are uncalibrated. The
earlier errors motivated this analysis, so the comparison is
retrospective.

Let `a` be the FWHM from the integrated gradient equation for a unit
plate count. The default model divides `a` by the square root of the
effective plate count `N`. The variance-floor model adds a constant FWHM
`b` in quadrature. As the plate contribution shrinks, the predicted
width approaches `b`.

``` text
constant plates     a / sqrt(N)
variance floor      sqrt(a² / N + b²)
```

Estimate both terms together on the log-width scale for each analyte. A
positive floor allows a smaller plate contribution where the predicted
peaks are broad. It can absorb other errors, including errors in the
retention model. It does not identify an instrument variance.

Compare three controls. Use the training median per target. Fit a power
law to log width against log nominal width per target. Then fit a single
quadratic across targets in equivalent isocratic retention time,
evaluated at the predicted elution composition. This adapts [the global
width model of Gisbert-Alonso et
al.](https://www.sciencedirect.com/science/article/pii/S002196732200752X)
to half height instead of 10% height.

``` r

schedules <- split(knots, knots$run_id)
equivalent <- function(fit, runs, times) {
  b <- mapply(function(id, time) {
    g <- schedules[[id]]
    approx(g$time, g$B, xout = time - 1.50, rule = 2)$y
  }, runs, times, USE.NAMES = FALSE)
  p <- fit$coefficients
  0.50 * (1 + exp(p[["ln_k0"]] - p[["slope"]] * b + p[["curvature"]] * b^2))
}
assess <- function(block) {
  train <- filter(training, fold_id != block)
  test <- if (block == "transfer") {
    filter(programs, split != "train")
  } else {
    filter(blocks, fold_id == block)
  }
  stopifnot(!any(test$run_id %in% train$run_id))
  target <- function(x) {
    fit <- measure_retention_fit(x, methods[x$run_id], model = "quadratic",
                                 loss = "minutes")
    base <- measure_retention_width_fit(fit)
    extra <- measure_retention_width_fit(fit, width_model = "variance-floor")
    used <- filter(tidy(base, "runs"), width_used)
    calibration <- transmute(used, fwhm_min,
                             iso = equivalent(fit, run_id, predicted))
    simple <- predict(base, methods[test$run_id])
    pred <- predict(extra, methods[test$run_id])
    power <- lm(log(fwhm_min) ~ log(predicted_fwhm), data = used)
    predictions <- tibble(
      run_id = test$run_id, analyte_id = fit$analyte_id,
      predicted_time = pred$retention_time, prediction_status = pred$status,
      iso = equivalent(fit, run_id, predicted_time),
      median_width = median(used$fwhm_min),
      plates = simple$fwhm_min, floor_width = pred$fwhm_min,
      floor_fwhm = extra$floor_fwhm, floor_se = pred$fwhm_std_error,
      power_width = exp(predict(power, data.frame(predicted_fwhm = plates))),
      width_extrapolated = pred$width_extrapolated
    )
    list(calibration = calibration, predictions = predictions)
  }
  fits <- lapply(split(train, train$analyte_id), target)
  widths <- bind_rows(lapply(fits, "[[", "calibration"))
  global <- lm(fwhm_min ~ iso + I(iso^2), data = widths)
  rows <- bind_rows(lapply(fits, "[[", "predictions"))
  rows$global_width <- predict(global, rows)
  rows
}
```

Leave out six consecutive programs at a time within the first 30
distinct gradients. Then fit all 30 and predict 16 new gradients and
four repeats. Join observations after prediction. Score only assigned
peaks, and require every assigned peak to have a prediction. Two
training-fold predictions were outside the acquisition window, both for
targets without an assigned observation.

``` r

assessment <- c(unique(blocks$fold_id), "transfer")
width_predictions <- bind_rows(lapply(setNames(assessment, assessment), assess),
                               .id = "assessment") |>
  left_join(select(observations, run_id, analyte_id, split, status, location, fwhm_min),
            by = c("run_id", "analyte_id"), relationship = "one-to-one")
width_scores <- width_predictions |>
  filter(status == "observed") |>
  tidyr::pivot_longer(c(median_width, global_width, power_width, plates, floor_width),
                      names_to = "model", values_to = "estimate") |>
  mutate(error = 60 * abs(fwhm_min - estimate)) |>
  summarise(n = n(), mae = mean(error), median_s = median(error),
            p90 = quantile(error, 0.90), .by = c(model, split))
stopifnot(all(is.finite(width_scores$mae)))
width_scores |>
  knitr::kable(digits = 3, col.names = c("Model", "Split", "Peaks", "Mean (s)",
                                       "Median (s)", "90th percentile (s)"))
```

| Model        | Split   | Peaks | Mean (s) | Median (s) | 90th percentile (s) |
|:-------------|:--------|------:|---------:|-----------:|--------------------:|
| median_width | train   |   187 |    1.291 |      0.600 |               3.600 |
| global_width | train   |   187 |    1.090 |      1.046 |               2.127 |
| power_width  | train   |   187 |    0.513 |      0.254 |               1.201 |
| plates       | train   |   187 |    0.585 |      0.286 |               1.318 |
| floor_width  | train   |   187 |    0.463 |      0.223 |               1.181 |
| median_width | holdout |   101 |    1.039 |      0.600 |               2.900 |
| global_width | holdout |   101 |    1.054 |      0.988 |               2.036 |
| power_width  | holdout |   101 |    0.436 |      0.250 |               1.251 |
| plates       | holdout |   101 |    0.555 |      0.383 |               1.501 |
| floor_width  | holdout |   101 |    0.430 |      0.235 |               1.293 |
| median_width | repeat  |    16 |    3.325 |      2.700 |               7.800 |
| global_width | repeat  |    16 |    0.783 |      0.813 |               1.362 |
| power_width  | repeat  |    16 |    1.324 |      0.696 |               3.943 |
| plates       | repeat  |    16 |    2.061 |      1.056 |               5.960 |
| floor_width  | repeat  |    16 |    0.511 |      0.324 |               1.144 |

The floor reduced absolute error on 12 of the 16 new gradients, with
each gradient scored over its assigned peaks. Its advantage over the
power law is less than a hundredth of a second per peak. Test how much
that difference depends on individual gradients by removing one whole
gradient at a time.

``` r

new_peaks <- filter(width_predictions, split == "holdout", status == "observed")
leave_one_out <- function(other) {
  delta <- 60 * (abs(new_peaks$floor_width - new_peaks$fwhm_min) -
                 abs(other - new_peaks$fwhm_min))
  by_run <- split(delta, new_peaks$run_id)
  omitted <- vapply(names(by_run), function(run) {
    mean(delta[new_peaks$run_id != run])
  }, numeric(1))
  data.frame(wins = sum(vapply(by_run, mean, numeric(1)) < 0),
             difference = mean(delta), low = min(omitted), high = max(omitted))
}
bind_rows(plates = leave_one_out(new_peaks$plates),
          power = leave_one_out(new_peaks$power_width), .id = "reference") |>
  knitr::kable(digits = 3)
```

| reference | wins | difference |    low |   high |
|:----------|-----:|-----------:|-------:|-------:|
| plates    |   12 |     -0.126 | -0.137 | -0.111 |
| power     |    9 |     -0.007 | -0.015 |  0.001 |

Negative differences favor the floor. Omitting a single gradient can
reverse the comparison with the power law. These ranges describe
sensitivity to the sample of gradients without refitting.

``` r

width_predictions |>
  filter(grepl("Dimethylcarbazole", analyte_id),
         run_id == "Experiment_1" | split == "repeat") |>
  transmute(run_id, assessment, observed = 60 * fwhm_min, plates = 60 * plates,
            floor_model = 60 * floor_width, width_extrapolated) |>
  knitr::kable(digits = 2)
```

| run_id         | assessment | observed | plates | floor_model | width_extrapolated |
|:---------------|:-----------|---------:|-------:|------------:|:-------------------|
| Experiment_1   | block-1    |      9.4 |  17.60 |        8.03 | TRUE               |
| Experiment_131 | transfer   |      9.4 |  15.36 |        8.90 | FALSE              |
| Experiment_132 | transfer   |      9.4 |  15.36 |        8.90 | FALSE              |
| Experiment_133 | transfer   |      9.2 |  15.36 |        8.90 | FALSE              |
| Experiment_183 | transfer   |      9.4 |  15.36 |        8.90 | FALSE              |

The first row omits the entire first training block. Both models
extrapolate to this broad peak. The four repeats use a fit that has seen
the first injection, so their predictions are identical because they
share a program.

## Would exact widths fix the decision?

On the 12 complete new gradients, swap in the observed widths or the
observed times and recalculate the worst adjacent Gaussian resolution.
Reorder the peaks each time. The threshold of 1.5 applies to the seven
targets and tests separation alone. The archive scores neighboring peaks
in the full list and applies a [different treatment of
asymmetry](https://gitlab.com/aspuru-guzik-group/self-driving-lab/instruments/moses/-/blob/f8aaa937591548dacf8b669657bc4d7dfb4a997a/src/moses/datatypes/peak.py#L191-225).
Because the peak set and asymmetry treatment differ, the two
calculations can report different resolutions.

``` r

resolutions <- function(t, w) {
  sqrt(2 * log(2)) * diff(t) / (head(w, -1) + tail(w, -1))
}
critical <- function(t, w) {
  idx <- order(t)
  min(resolutions(t[idx], w[idx]))
}
swaps <- new_peaks |>
  filter(n() == 7, .by = run_id) |>
  summarise(observed = critical(location, fwhm_min),
            plates_pred = critical(predicted_time, plates),
            floor_pred = critical(predicted_time, floor_width),
            exact_width = critical(predicted_time, fwhm_min),
            exact_time_plates = critical(location, plates),
            exact_time_floor = critical(location, floor_width), .by = run_id) |>
  left_join(distinct(widths, run_id, source_critical_resolution),
            by = "run_id", relationship = "one-to-one")
swaps |>
  filter((observed >= 1.5) != (plates_pred >= 1.5) |
         (observed >= 1.5) != (floor_pred >= 1.5)) |>
  select(run_id, observed, plates_pred, floor_pred, exact_width, exact_time_floor) |>
  knitr::kable(digits = 3)
```

| run_id         | observed | plates_pred | floor_pred | exact_width | exact_time_floor |
|:---------------|---------:|------------:|-----------:|------------:|-----------------:|
| Experiment_124 |    2.747 |       0.892 |      0.858 |       1.217 |            1.939 |
| Experiment_187 |    1.428 |       1.496 |      1.519 |       1.354 |            1.602 |

In Experiment 124, the model puts 2-bromo-5-chloropyridine and the MIDA
ester 4.96 seconds apart. We measured a gap of 11.20 seconds. Even if we
knew the widths exactly, we’d reject this gradient. Use the observed
times instead and either width model clears 1.5.

In Experiment 187, the floor nudges the prediction from 1.496 to 1.519,
just enough to accept the gradient. We get 1.428 from the measured
peaks, so we count this as a false pass. The archive reports 1.642 under
its own definition. Across all 12 complete panels the floor reduces mean
absolute resolution error from 0.719 to 0.685, but the number of correct
decisions falls from 11 to 10.

Keep the floor optional. Before choosing a default, repeat distinct
gradients with tight pairs, verify the instrument clock and test the
decision rule on fresh injections. The [reproduction
scripts](https://github.com/JamesHWade/measure/tree/main/tools/chromatography/scouting)
export all predictions, the nine signal checks and the twelve
substitutions. The derived data retain the [CC BY 4.0
license](https://creativecommons.org/licenses/by/4.0/).

## Benchmark against other methods

Is measure state of the art? We can’t make that claim from these data.
On these seven compounds, Neue-Kuss predicts times more accurately with
the same timing assumptions. The width errors are similar. With a fitted
floor, both models make the same two separation errors.

- **How much does the retention law matter?** Refit
  [Neue-Kuss](https://pmc.ncbi.nlm.nih.gov/articles/PMC7821232/) with
  the same assumed clock, loss in minutes, gradient integration and two
  width choices. Use [the coefficient ranges from
  MoSeS](https://gitlab.com/aspuru-guzik-group/self-driving-lab/instruments/moses/-/blob/f8aaa937591548dacf8b669657bc4d7dfb4a997a/src/moses/simulator/retention_models.py#L120-168).
  Holding those choices fixed makes this SciPy comparator a test of the
  retention law, separate from the package’s fitted models.
- **How does the original simulator perform?** Fit [MoSeS
  1.0.0](https://gitlab.com/aspuru-guzik-group/self-driving-lab/instruments/moses/-/blob/f8aaa937591548dacf8b669657bc4d7dfb4a997a/src/moses/simulator/simulator.py#L349-408)
  directly with linear, quadratic and Neue-Kuss retention. Its optimizer
  learns system parameters, fits log time errors and shares broadening
  parameters across compounds. This asks how the original simulator’s
  full fitting procedure behaves, so it changes more than the retention
  law.

All fits use the same 187 assigned training peaks. Load the external
predictions from the [reproducible
benchmark](https://github.com/JamesHWade/measure/tree/main/tools/chromatography/scouting).
Each fit predicts seven targets for each of the 20 later injections. An
unresolved or missing observation has no measured error. Keep the
repeats separate from transfer to new gradients.

``` r

external <- read.csv(file.path(folder, "comparators.csv"), na.strings = "")
internal <- width_predictions |>
  filter(assessment == "transfer") |>
  select(run_id, analyte_id, predicted_time, prediction_status, plates, floor_width) |>
  tidyr::pivot_longer(c(plates, floor_width), names_to = "candidate_id",
                      values_to = "predicted_fwhm") |>
  mutate(candidate_id = if_else(candidate_id == "plates",
                                "measure-plates", "measure-floor"))
benchmark <- bind_rows(internal, external) |>
  left_join(select(observations, run_id, analyte_id, split, status, location, fwhm_min),
            by = c("run_id", "analyte_id"), relationship = "many-to-one") |>
  mutate(time_error = 60 * abs(predicted_time - location),
         width_error = 60 * abs(predicted_fwhm - fwhm_min),
         common = all(prediction_status == "eluted") & status == "observed",
         .by = c(run_id, analyte_id))
benchmark_scores <- benchmark |>
  filter(status == "observed") |>
  summarise(observed = n(), predicted = sum(prediction_status == "eluted"),
            time_s = mean(time_error), width_s = mean(width_error),
            matched = sum(common), matched_time_s = mean(time_error[common]),
            matched_width_s = mean(width_error[common]), .by = c(candidate_id, split))
benchmark_scores |>
  filter(split == "holdout") |>
  select(candidate_id, predicted, time_s, width_s, matched, matched_time_s, matched_width_s) |>
  knitr::kable(digits = 3, col.names = c("Method", "Of 101", "Time", "Width",
                                       "Common", "Time*", "Width*"))
```

| Method                | Of 101 |   Time | Width | Common | Time\* | Width\* |
|:----------------------|-------:|-------:|------:|-------:|-------:|--------:|
| measure-plates        |    101 |  2.727 | 0.555 |     98 |  2.789 |   0.569 |
| measure-floor         |    101 |  2.727 | 0.430 |     98 |  2.789 |   0.439 |
| neue-kuss-plates      |    101 |  2.441 | 0.561 |     98 |  2.506 |   0.575 |
| neue-kuss-floor       |    101 |  2.441 | 0.427 |     98 |  2.506 |   0.437 |
| moses-linear-0.01     |    101 | 19.242 | 1.733 |     98 | 19.788 |   1.713 |
| moses-linear-0.002    |     99 |     NA |    NA |     98 | 20.179 |   1.377 |
| moses-quadratic-0.01  |    101 | 20.084 | 1.747 |     98 | 20.663 |   1.728 |
| moses-quadratic-0.002 |    100 |     NA |    NA |     98 | 20.922 |   1.372 |
| moses-neue-kuss-0.01  |    101 | 54.693 | 2.115 |     98 | 56.155 |   2.107 |
| moses-neue-kuss-0.002 |    101 | 24.842 | 3.752 |     98 | 25.594 |   3.836 |

Mean absolute errors are in seconds. A missing prediction for an
observed peak leaves the corresponding full score unavailable. Columns
marked with an asterisk score all methods on the same subset of peaks
with finite predictions. A missing panel prediction also withholds the
aggregate panel comparisons below.

**Interpret the simulator errors cautiously.** At the 0.01-minute step,
63 of 262 optimizer calls for linear retention and 212 of 465 for
Neue-Kuss ended abnormally. These counts include restarts that may have
been discarded. The latter fit also reached the lower limits for
effective cross-section and plate height. The fixed-clock fit of the
same law performed much better. The simulator results describe these
particular fits and cannot establish how well a separately calibrated
system would perform.

### What changes with the retention law?

Write `p` for the solvent fraction and `d = 1 + c × p`. The Neue-Kuss
model fits `ln(k) = a + 2 × ln(d) − b × p / d`. Like the quadratic, it
fits three coefficients per analyte. Compare the two methods on each new
gradient, with both using the optional variance floor.

``` r

law_gaps <- benchmark |>
  filter(split == "holdout", status == "observed",
         candidate_id %in% c("measure-floor", "neue-kuss-floor")) |>
  summarise(Time = mean(time_error), FWHM = mean(width_error), peaks = n(),
            .by = c(run_id, candidate_id)) |>
  tidyr::pivot_longer(c(Time, FWHM), names_to = "metric") |>
  tidyr::pivot_wider(names_from = candidate_id, values_from = value) |>
  mutate(delta = `measure-floor` - `neue-kuss-floor`,
         experiment = sub("Experiment_", "", run_id))
ggplot(law_gaps, aes(delta, experiment)) +
  geom_vline(xintercept = 0, colour = "grey50") +
  geom_segment(aes(xend = 0, yend = experiment), colour = "grey65") +
  geom_point(aes(colour = delta > 0), size = 2.5) +
  facet_wrap(~metric, scales = "free_x") +
  scale_colour_manual(values = c("#13655e", "#af4919"), guide = "none") +
  labs(x = "Mean absolute error in seconds, Measure minus Neue–Kuss",
       y = "Experiment", caption = "Left favors Measure. Right favors Neue–Kuss. The scales differ.") +
  theme_minimal(base_size = 11) +
  theme(panel.grid.major.y = element_blank())
```

![Neue–Kuss has smaller timing errors on twelve of sixteen gradients.
Its width advantage changes sign across
gradients.](howto-lc-widths_files/figure-html/law-gaps-1.png)

Neue-Kuss improved timing on 12 of 16 gradients. Pooled by peak, it
reduced error by 0.286 seconds. Removing any one gradient leaves an
advantage of 0.236 to 0.312 seconds. The width difference is just 0.002
seconds and changes sign when a single gradient is omitted.

``` r

law_gaps |>
  summarise(delta_s = weighted.mean(delta, peaks),
            low_s = min((sum(delta * peaks) - delta * peaks) / (sum(peaks) - peaks)),
            high_s = max((sum(delta * peaks) - delta * peaks) / (sum(peaks) - peaks)),
            .by = metric) |>
  knitr::kable(digits = 4)
```

| metric | delta_s |   low_s | high_s |
|:-------|--------:|--------:|-------:|
| Time   |  0.2860 |  0.2355 | 0.3117 |
| FWHM   |  0.0023 | -0.0006 | 0.0075 |

The MIDA ester accounts for almost half of the total reduction in
absolute timing error. Its mean error falls from 5.13 to 4.04 seconds.
In Experiment 124 it still arrives 10.79 seconds early in the Neue-Kuss
prediction. The other member of the limiting pair arrives 5.31 seconds
early. Correcting a common time offset would leave their gap unchanged.

``` r

benchmark |>
  filter(split == "holdout", status == "observed",
         candidate_id %in% c("measure-floor", "neue-kuss-floor")) |>
  summarise(seconds = mean(time_error), peaks = n(), .by = c(analyte_id, candidate_id)) |>
  tidyr::pivot_wider(names_from = candidate_id, values_from = seconds) |>
  mutate(saved_s = peaks * (`measure-floor` - `neue-kuss-floor`)) |>
  arrange(desc(saved_s)) |>
  knitr::kable(digits = 3, col.names = c("Target", "Peaks", "Measure", "Neue–Kuss",
                                       "Total saved (s)"))
```

| Target | Peaks | Measure | Neue–Kuss | Total saved (s) |
|:---|---:|---:|---:|---:|
| 1-(p-Toluenesulfonyl)pyrrole-2-boronic acid MIDA ester | 13 | 5.125 | 4.041 | 14.091 |
| 3-Chloro-benzo\[B\]thiophene-2-carboxylic acid | 15 | 5.900 | 5.325 | 8.624 |
| Terpyridine | 15 | 0.744 | 0.251 | 7.390 |
| 1,3,5-Trimethoxybenzene | 14 | 2.282 | 2.202 | 1.119 |
| 2-Bromo-5-chloropyridine | 14 | 1.475 | 1.510 | -0.486 |
| 3,6-Dimethylcarbazole | 15 | 2.757 | 2.797 | -0.608 |
| 4-Bromo-2-nitrobenzoic acid | 15 | 1.012 | 1.095 | -1.242 |

### How much does the simulator grid matter?

The [optimization
routine](https://github.com/fsk-lab/lcbo/blob/35098fb88e19cdc0786ed416dec92aa9f833cc2f/lcbo/routines/bayesian_optimization.py#L275-L285)
passes a column length of 0.1 m and a time step of 0.01 minutes to a
[helper with a linear
default](https://github.com/fsk-lab/lcbo/blob/35098fb88e19cdc0786ed416dec92aa9f833cc2f/lcbo/hplc_utils/simulator.py#L28-L35).
The
[simulator](https://gitlab.com/aspuru-guzik-group/self-driving-lab/instruments/moses/-/blob/f8aaa937591548dacf8b669657bc4d7dfb4a997a/src/moses/simulator/simulator.py#L255-265)
constrains the Gaussian standard deviation to at least three steps. At
0.01 minutes that sets a minimum FWHM of 4.24 seconds. Of the 101
assigned peaks on new gradients, 45 are narrower than this limit. Refit
at 0.002 minutes to reduce the minimum to 0.85 seconds. In the table,
the numeric suffix is the step in minutes.

Use one fixed random seed for each fresh fit. This tests the upstream
fitting routine on our chosen split. The historical campaign updated the
simulator as measurements arrived. Its runtime version, initialization
and assignment choices could differ.

The finer grid reduced linear-model width error on the common peaks but
lost two assigned times. For the upstream Neue-Kuss fit it reduced mean
absolute timing error from 54.69 to 24.84 seconds while increasing width
error from 2.11 to 3.75 seconds. A smaller step changes the optimization
as well as the minimum width.

### Which separations would pass?

``` r

separation <- function(t, w, id) {
  if (anyNA(t) || anyNA(w)) {
    return(list(rs = NA_real_, order = NULL, pair = NULL))
  }
  idx <- order(t, id)
  res <- resolutions(t[idx], w[idx])
  list(rs = min(res), order = id[idx], pair = sort(id[idx][which.min(res) + 0:1]))
}
compare_panel <- function(x) {
  obs <- separation(x$location, x$fwhm_min, x$analyte_id)
  pred <- separation(x$predicted_time, x$predicted_fwhm, x$analyte_id)
  valid <- is.finite(obs$rs) && is.finite(pred$rs)
  tibble(observed_critical_resolution = obs$rs, predicted_critical_resolution = pred$rs,
         same_order = if (valid) identical(obs$order, pred$order) else NA,
         same_pair = if (valid) identical(obs$pair, pred$pair) else NA)
}
benchmark_panels <- benchmark |>
  group_by(candidate_id, run_id) |>
  group_modify(\(x, key) compare_panel(x)) |>
  ungroup()
benchmark_panels |>
  filter(!is.na(observed_critical_resolution)) |>
  mutate(pass = predicted_critical_resolution >= 1.5,
         observed_pass = observed_critical_resolution >= 1.5) |>
  summarise(scored = sum(!is.na(pass)), order = sum(same_order), pair = sum(same_pair),
            false_pass = if (anyNA(pass)) NA_integer_ else sum(pass & !observed_pass),
            false_reject = if (anyNA(pass)) NA_integer_ else sum(!pass & observed_pass),
            mae = mean(abs(predicted_critical_resolution - observed_critical_resolution)),
            .by = candidate_id) |>
  knitr::kable(digits = 3)
```

| candidate_id          | scored | order | pair | false_pass | false_reject |    mae |
|:----------------------|-------:|------:|-----:|-----------:|-------------:|-------:|
| measure-floor         |     12 |    12 |   12 |          1 |            1 |  0.685 |
| measure-plates        |     12 |    12 |   12 |          0 |            1 |  0.719 |
| moses-linear-0.002    |     11 |    NA |   NA |         NA |           NA |     NA |
| moses-linear-0.01     |     12 |    12 |   10 |          0 |            1 |  1.303 |
| moses-neue-kuss-0.002 |     12 |    12 |    9 |          0 |            0 | 11.141 |
| moses-neue-kuss-0.01  |     12 |     4 |    6 |          0 |            6 |  2.196 |
| moses-quadratic-0.002 |     12 |    12 |   11 |          0 |            1 |  1.196 |
| moses-quadratic-0.01  |     12 |    12 |   10 |          0 |            2 |  1.303 |
| neue-kuss-floor       |     12 |    12 |   12 |          1 |            1 |  0.656 |
| neue-kuss-plates      |     12 |    12 |   12 |          0 |            1 |  0.697 |

Both fixed-clock laws recovered the complete order and the critical pair
on all 12 complete panels. Neither fixed Experiment 124. Both cross the
threshold in the wrong direction on Experiment 187 when the floor is
added. Eleven panels passed and only one failed, so raw accuracy alone
would reward a rule that accepted every gradient.

The upstream Neue-Kuss fit at 0.002 minutes made all 12 threshold
decisions correctly. It identified the limiting pair on only nine of
them and its mean absolute resolution error was 11.14. Getting a
decision right on this small set gives little assurance about the
predicted margin or which peaks need attention.

### What would support a broader claim?

This experiment predicts new gradients for known solutes on a single
system. [Recent transferable retention
models](https://www.nature.com/articles/s41592-026-03243-2) use
molecular information to predict retention across chromatographic
setups. Their published errors answer a different question. To compare
performance more broadly, lock the model choices and clock before
collection, include independent columns and mixtures, and deliberately
sample close pairs on both sides of the decision threshold. Score missed
peaks as well as timing, width and separation.
