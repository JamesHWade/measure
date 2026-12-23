# Check what an LC acceptance rule misses

``` r

library(measure)
library(dplyr)
library(ggplot2)

folder <- system.file("extdata", "lc-scouting", package = "measure", mustWork = TRUE)
read_scouting <- function(file) read.csv(file.path(folder, file), na.strings = "")
knots <- read_scouting("methods.csv")
features <- read_scouting("features.csv")
widths <- read_scouting("widths.csv")
panel <- read_scouting("peaks.csv") |>
  left_join(widths, by = c("run_id", "analyte_id", "feature_id"),
            relationship = "one-to-one")
runs <- knots |>
  summarise(gradient_min = max(time), .by = c(run_id, method_id, split))
```

Experiment 128 passes the rule in our [seven-target
comparison](https://jameshwade.github.io/measure/dev/articles/howto-lc-retention.md).
All seven compounds were found, the closest pair has a resolution of
**3.89** and the gradient takes 11.1 minutes. The study’s own software
gave the same injection a critical resolution of **1.16**, well short of
the usual 1.5.

The two numbers cover different peaks. Our rule compares only the seven
named compounds. The study also counted a small feature with no name,
which appears just before the first of them.

We’ll find that feature in the detector signal, add it to the rule and
see which decisions change. Then we’ll work out how much instrument time
a limit on gradient length leaves out. The data are measured signals and
peak tables from the [MoSeS archive by Haddadnia et
al.](https://doi.org/10.5281/zenodo.22109729)

## Look below the tallest peak

``` r

early <- read_scouting("early-uv.csv")
windows <- features |>
  filter(run_id %in% early$run_id, uv_apex_min > 0.8, start_min < 1.4,
         is.na(annotation) | annotation == "Terpyridine") |>
  mutate(label = coalesce(annotation, "No name"))

plot_early <- function(runs, limits) {
  ggplot(filter(early, run_id %in% runs), aes(time_min, uv)) +
    geom_rect(data = filter(windows, run_id %in% runs), inherit.aes = FALSE,
              aes(xmin = start_min, xmax = end_min, ymin = -Inf, ymax = Inf, fill = label),
              alpha = 0.2) +
    geom_hline(yintercept = 0, colour = "grey70", linewidth = 0.3) +
    geom_line(linewidth = 0.6, colour = "#263238") +
    scale_fill_manual("Study's integration window",
                      values = c("No name" = "#b24614", Terpyridine = "#00665e")) +
    coord_cartesian(xlim = c(0.5, 1.35), ylim = limits) +
    labs(x = "Time (min)", y = "Mean signal, 240–280 nm") +
    theme_minimal(base_size = 11) +
    theme(legend.position = "top", panel.grid.minor = element_blank())
}
```

At full scale, terpyridine hides everything around it.

``` r

plot_early("Experiment_128", c(-8, 350))
```

![Detector signal from Experiment 128 at full scale. One tall
terpyridine peak at 0.98 minutes rises to about 335 units. The shaded
window before it looks almost
flat.](howto-lc-review_files/figure-html/full-scale-1.png)

Now look at the bottom of the same plot. Just before terpyridine, the
signal rises by a few units and then dips below zero. The study
integrated that rise as a separate feature.

``` r

plot_early("Experiment_128", c(-8, 25))
```

![The same signal from minus 8 to 25 units. A small bump peaks near 0.89
minutes, falls below zero at 0.92 and is followed at once by the steep
front of terpyridine.](howto-lc-review_files/figure-html/zoomed-1.png)

Above a line joining the ends of its window, the rise reaches 5.0 units.
Terpyridine reaches 299, so the rise is only **1.7%** as tall.

## Change the gradient and see what moves

The front edge of a peak can look like a small peak of its own. If that
were the case here, the rise would move with terpyridine. These four
gradients start with different amounts of acetonitrile, so terpyridine
elutes at different times.

``` r

terpyridine <- features |>
  filter(annotation == "Terpyridine") |>
  select(run_id, terpyridine_min = uv_apex_min)
strips <- terpyridine |>
  arrange(terpyridine_min) |>
  mutate(strip = sprintf("Experiment %s, terpyridine at %.2f min",
                         sub("Experiment_", "", run_id), terpyridine_min))
plot_early(unique(early$run_id), c(-8, 25)) +
  facet_wrap(~factor(run_id, strips$run_id, strips$strip), ncol = 1) +
  theme(strip.text = element_text(hjust = 0))
```

![Early signals from four experiments on the same axes. Terpyridine
moves from 0.90 to 1.22 minutes. The small bump and dip stay between
0.87 and 1.02 minutes. They touch terpyridine in Experiments 117 and
128, stand clear of it in 196 and leave only a slight shoulder on its
front edge in 134.](howto-lc-review_files/figure-html/movement-1.png)

It hardly moves. Across the 15 injections where the study integrated it,
terpyridine’s apex ranges from 0.94 to 1.27 minutes and the small
feature’s from 0.87 to 0.97. In Experiment 196 they are well apart.

So this isn’t part of the terpyridine peak. A rise paired with a dip
below zero looks more like a disturbance from the solvent or the
injection than a compound. The archive has no blank injection to confirm
that. For your own method, inject a blank on the same gradient and
overlay it.

Look at Experiment 134 again. Terpyridine elutes just where we’d expect
the disturbance, and only a slight shoulder shows on its front edge. The
rest is probably still there, underneath.

## Add the neighbor to the rule

[`measure_separation_objectives()`](https://jameshwade.github.io/measure/dev/reference/measure_separation_objectives.md)
takes peaks without an assignment through `unassigned`. Take their times
and widths from the detector signal, because the archive doesn’t report
a width for them. The seven compounds keep the study’s fitted widths.
The rest of the rule matches the seven-target comparison: a resolution
of at least 1.5 and a gradient of at most 12 minutes.

``` r

programs <- lapply(split(knots, knots$run_id), function(x) {
  measure_gradient_program(
    data.frame(time = x$time, A = 1 - x$B, B = x$B, flow_rate = x$flow_rate),
    method_id = x$method_id[1], method_revision = "zenodo-v1"
  )
})
unnamed <- features |>
  filter(is.na(annotation)) |>
  transmute(run_id, peak_id = feature_id, location = uv_apex_min, fwhm = uv_fwhm_min)

score_run <- function(id, ..., width_scale = 1) {
  measure_separation_objectives(
    panel |>
      filter(run_id == id) |>
      transmute(peak_id = coalesce(feature_id, analyte_id), analyte = analyte_id,
                location, fwhm = fwhm_min, status),
    width_convention = "fwhm",
    expected_analytes = unique(panel$analyte_id),
    require_complete = TRUE,
    min_resolution = 1.5,
    max_runtime = 12,
    runtime_reference = 15,
    method_program = programs[[id]],
    unassigned = unnamed |>
      filter(run_id == id) |>
      mutate(fwhm = fwhm * width_scale) |>
      select(-run_id),
    ...
  )
}
example <- score_run("Experiment_128")
source_rs <- distinct(panel, run_id, source_critical_resolution)
example_source <- source_rs$source_critical_resolution[source_rs$run_id == "Experiment_128"]
```

By default the result reports the closest neighbor and leaves the
decision alone.

``` r

example
```

    ## <measure_separation_objectives>
    ##   Status: pass (acceptance_pass = TRUE, revision = obj-v1)
    ##   Detection: 7/7 (deficit = 0, unresolved = 0)
    ##   Critical Rs (fwhm): 3.8855 [threshold = 1.5] (pair: peak-8|peak-9)
    ##   Unassigned peaks: 3 (closest Rs = 1.0784, pair: peak-3|peak-4, reported only)
    ##   Tier score: 2.2581 (T1=1, T2=1, T3=0.2581)
    ##   Resources: analytical = 11.129 min, total = 11.129 min, solvent = 4.4514 mL

If the neighbor matters for your assay, make it a requirement.

``` r

strict <- score_run("Experiment_128", require_unassigned = TRUE)
strict$summary |>
  select(critical_resolution, unassigned_resolution, unassigned_pair, status) |>
  knitr::kable(digits = 2)
```

| critical_resolution | unassigned_resolution | unassigned_pair | status |
|---:|---:|:---|:---|
| 3.89 | 1.08 | peak-3\|peak-4 | fail_unassigned_neighbor |

The critical resolution still describes the seven compounds. The run now
fails because `peak-3` is too close to terpyridine, which is `peak-4`.

## Which decisions change?

Score all 50 injections both ways.

``` r

score_all <- function(...) {
  lapply(runs$run_id, function(id) score_run(id, ...)$summary) |>
    bind_rows() |>
    mutate(run_id = runs$run_id)
}
named_only <- score_all()
with_neighbors <- score_all(require_unassigned = TRUE)
stopifnot(identical(named_only$critical_resolution, with_neighbors$critical_resolution))
review <- runs |>
  left_join(source_rs, by = "run_id", relationship = "one-to-one") |>
  left_join(
    select(named_only, run_id, n_unassigned, critical_resolution, unassigned_resolution,
           unassigned_pair, named_status = status),
    by = "run_id", relationship = "one-to-one"
  ) |>
  mutate(neighbor_status = with_neighbors$status)
changed <- filter(review, named_status == "pass", neighbor_status != "pass")
complete <- filter(review, !is.na(critical_resolution))
disagree <- filter(complete, (critical_resolution >= 1.5) != (source_critical_resolution >= 1.5))
count(review, named_status, neighbor_status, name = "injections") |>
  knitr::kable(col.names = c("Seven compounds only", "Neighbors required", "Injections"))
```

| Seven compounds only         | Neighbors required           | Injections |
|:-----------------------------|:-----------------------------|-----------:|
| fail_incomplete_detection    | fail_incomplete_detection    |          4 |
| fail_insufficient_resolution | fail_insufficient_resolution |          6 |
| fail_runtime_exceeded        | fail_runtime_exceeded        |          6 |
| fail_runtime_exceeded        | fail_unassigned_neighbor     |          5 |
| fail_unresolved_peaks        | fail_unresolved_peaks        |         14 |
| pass                         | fail_unassigned_neighbor     |          4 |
| pass                         | pass                         |         11 |

**4 of the 15** passing injections fail once the neighbor counts:
Experiment 83, Experiment 117, Experiment 120, and Experiment 128. Among
the 16 gradients held out from fitting, 5 passed and 4 still do.

**A pass doesn’t mean the disturbance is gone.** In 9 of the 11 runs
that still pass, terpyridine elutes at 0.93 minutes or earlier, as in
Experiment 134. The study integrated no separate feature there, so the
rule has nothing to flag. A rule built from detected peaks can’t see
full overlap, and an optimizer that follows it could be rewarded for
hiding a neighbor under a target.

## Compare with the study’s values

The unnamed neighbor also explains most of a mismatch we left open. Of
the 32 injections with all seven compounds, the study’s critical
resolution and ours fall on opposite sides of 1.5 in 11.

``` r

values <- c(critical_resolution = "Seven compounds", unassigned_resolution = "Unnamed neighbor",
            source_critical_resolution = "Study's value")
shown <- bind_rows(lapply(names(values), function(v) {
  tibble(run_id = disagree$run_id, value = values[[v]], resolution = disagree[[v]])
})) |>
  mutate(value = factor(value, unname(values)),
         run = factor(sub("Experiment_", "", run_id),
                      rev(sub("Experiment_", "", disagree$run_id))))
ggplot(shown, aes(resolution, run)) +
  geom_vline(xintercept = 1.5, linetype = "dashed", colour = "grey45") +
  geom_point(aes(colour = value, shape = value), size = 2.8) +
  scale_colour_manual(NULL, values = c("#00665e", "#b24614", "#222222")) +
  scale_shape_manual(NULL, values = c(17, 16, 4)) +
  labs(x = "Resolution (dashed line at 1.5)", y = "Experiment") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "top", panel.grid.minor = element_blank())
```

![Three resolution values for eleven injections. In ten, the seven named
compounds clear 1.5 while the study's value falls below it, and the
unnamed neighbor is below 1.5 in eight of those. Experiment 187 is the
exception, with the study's value just above
1.5.](howto-lc-review_files/figure-html/disagreement-1.png)

In 10 of them the seven compounds clear 1.5 and the study’s value
doesn’t. The unnamed neighbor falls below 1.5 by our calculation in 8 of
those. Experiment 187 is a different case. Its closest pair is two named
compounds, and the two calculations land just either side of the cutoff.

The study’s values are often much lower than ours for the same neighbor.
Ours treats each peak as Gaussian. [MoSeS
1.0.0](https://gitlab.com/aspuru-guzik-group/self-driving-lab/instruments/moses/-/blob/f8aaa937591548dacf8b669657bc4d7dfb4a997a/src/moses/datatypes/peak.py#L191-225)
also uses the peaks’ asymmetry and relative height. We don’t know which
version the study ran.

## How much depends on the neighbor’s width?

The width of a low, uneven rise is hard to pin down. Repeat the review
with every unnamed feature 20% narrower and 25% wider.

``` r

sensitivity <- bind_rows(lapply(c(0.8, 1, 1.25), function(scale) {
  score_all(require_unassigned = TRUE, width_scale = scale) |>
    transmute(run_id, width_scale = scale, unassigned_resolution, neighbor_status = status)
}))
sensitivity |>
  left_join(select(review, run_id, named_status), by = "run_id",
            relationship = "many-to-one") |>
  filter(named_status == "pass") |>
  summarise(
    passing = sum(neighbor_status == "pass"),
    failing = paste(sub("Experiment_", "", run_id[neighbor_status != "pass"]), collapse = ", "),
    .by = width_scale
  ) |>
  knitr::kable(col.names = c("Width multiplier", "Still pass", "Fail (experiment)"))
```

| Width multiplier | Still pass | Fail (experiment)          |
|-----------------:|-----------:|:---------------------------|
|             0.80 |         12 | 83, 117, 128               |
|             1.00 |         11 | 83, 117, 120, 128          |
|             1.25 |          9 | 79, 83, 117, 120, 128, 196 |

Read the borderline runs as unsettled and look at their signals.

## Count the whole cycle

The rule allows 12 minutes of gradient. The instrument also has to
flush, equilibrate, inject and save the data. The archive records when
each run started, so consecutive experiments show how long a full cycle
took.

``` r

cycles <- read_scouting("run-times.csv") |>
  mutate(
    number = as.integer(sub("Experiment_", "", run_id)),
    started = as.POSIXct(started, format = "%Y-%m-%dT%H:%M:%S", tz = "UTC"),
    cycle_min = as.numeric(difftime(lead(started), started, units = "mins")),
    back_to_back = lead(number) == number + 1L
  ) |>
  left_join(select(runs, run_id, gradient_min), by = "run_id",
            relationship = "one-to-one") |>
  filter(back_to_back) |>
  transmute(run_id, gradient_min, cycle_min, extra_min = cycle_min - gradient_min)
extra <- median(cycles$extra_min)
```

``` r

ggplot(cycles, aes(gradient_min, cycle_min)) +
  geom_abline(linetype = "dashed", colour = "grey45") +
  geom_abline(intercept = extra, colour = "#b24614", linewidth = 0.6) +
  geom_point(size = 2.6, colour = "#00665e") +
  annotate("text", x = 17, y = 15.6, label = "Gradient alone", hjust = 0, size = 3.6,
           colour = "#263238") +
  annotate("text", x = 12.2, y = 27.6, label = sprintf("Gradient + %.1f min", extra),
           hjust = 1, size = 3.6, colour = "#263238") +
  coord_cartesian(xlim = c(9, 20), ylim = c(8, 33)) +
  labs(x = "Gradient (min)", y = "Start to next start (min)") +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank())
```

![Time from one start to the next against gradient length for 19
injections. Every point lies 10 to 14 minutes above the dashed line for
the gradient alone.](howto-lc-review_files/figure-html/cycle-plot-1.png)

In 19 back-to-back runs, the next one started 9.8 to 13.9 minutes after
the gradient ended. The median was **11.3 minutes**. That includes any
pause between runs, and start times are recorded only to the minute.

Judged by its gradient, a 10-minute method looks 29% quicker than a
14-minute one. Over a whole cycle it saves about 16%. When you plan your
own runs, [declare the flush and equilibration
steps](https://jameshwade.github.io/measure/dev/articles/howto-lc-methods.md)
so the solvent and time totals include them.

## What this doesn’t settle

This is one mixture on one instrument. We used every feature the study
integrated and set no minimum size. Decide on a reporting threshold for
your assay and apply it before you pass peaks to `unassigned`.

Resolution can’t show whether something is hidden under a named peak.
That takes other evidence, such as a blank, spectra across the peak,
mass spectrometry or a second separation.

The derived tables are shared under [CC BY
4.0](https://creativecommons.org/licenses/by/4.0/). The [extraction and
verification
scripts](https://github.com/JamesHWade/measure/tree/main/tools/chromatography/scouting)
rebuild them from the archive and check these results independently.
