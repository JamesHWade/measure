# How-to: follow a compound when the elution order changes

Change the pH or the gradient and two peaks can trade places. If you
then report “the first peak” from every run, you mix two compounds. This
guide matches peaks between runs by their UV spectra, calculates
concentrations for one compound, and holds back a result when the match
is in doubt.

``` r

library(measure)
library(ggplot2)
```

## Start from integrated peaks

These three simulated runs contain compounds A, B and C. A and B trade
places in run 2. In run 3, a small impurity hides under the tail of A
and adds to its area. Each peak has a retention time, a width at the
base, an area and a UV spectrum sampled at four wavelengths.

``` r

uv <- list(
  A = c(0.1, 0.9, 0.4, 0.1),
  B = c(0.8, 0.2, 0.1, 0.1),
  C = c(0.1, 0.1, 0.2, 0.9)
)
peaks <- tibble::tribble(
  ~run_id, ~feature_id, ~location, ~area, ~spectrum,
  "run 1", "p1",        4.0,       100,   "A",
  "run 1", "p2",        5.0,       200,   "B",
  "run 1", "p3",        7.0,        50,   "C",
  "run 2", "p1",        4.1,       210,   "B",
  "run 2", "p2",        5.1,        90,   "A",
  "run 3", "p1",        4.0,       150,   "A",
  "run 3", "p2",        5.0,       190,   "B",
  "run 3", "p3",        7.1,        55,   "C"
)
peaks$width <- 0.4
peaks$uv_spectrum <- uv[peaks$spectrum]
```

## Match the peaks

Require a UV cosine of at least 0.95. A wide `rt_sigma` lets a peak move
without losing its match.

``` r

tracked <- measure_correspondence(
  peaks[c("run_id", "feature_id", "location", "width", "area", "uv_spectrum")],
  rt_sigma = 2, min_uv_cosine = 0.95
)
tracks <- setNames(tracked$assignments$track_id[1:3], c("A", "B", "C"))
tidy(tracked, type = "matrix")[c("track_id", "run_id", "feature_id", "location")]
```

    ## # A tibble: 9 × 4
    ##   track_id run_id feature_id location
    ##   <chr>    <chr>  <chr>         <dbl>
    ## 1 TRK-001  run 1  p1              4  
    ## 2 TRK-001  run 2  p2              5.1
    ## 3 TRK-001  run 3  p1              4  
    ## 4 TRK-002  run 1  p2              5  
    ## 5 TRK-002  run 2  p1              4.1
    ## 6 TRK-002  run 3  p2              5  
    ## 7 TRK-003  run 1  p3              7  
    ## 8 TRK-003  run 2  NA             NA  
    ## 9 TRK-003  run 3  p3              7.1

![Three stacked chromatograms with peaks labeled by matched compound. In
runs 1 and 3, A elutes at 4 minutes and B at 5. In run 2, B elutes first
at 4.1 minutes and A follows at 5.1. C stays near 7 minutes in runs 1
and 3 and is absent from run 2. In run 3 the peak for A has a shoulder
on its right side.](howto-lc-tracking_files/figure-html/plot-runs-1.png)

Simulated chromatograms. Color and letter show the matched compound.

A keeps its color although it moves behind B in run 2. The match rests
on the spectrum. A high similarity score is not a probability that two
peaks are the same compound, and two compounds with alike spectra need
other evidence.

## Calculate concentrations for one compound

Fit the calibration for A, then apply it to A’s track. The dilution
factor can differ between runs.

``` r

standards <- data.frame(conc = c(1, 5, 10, 20), area = c(10.4, 49.2, 101, 199.6))
curve <- measure_calibration_fit(standards, area ~ conc, conc_unit = "mg/L")

result <- measure_correspondence_quantify(tracked, tracks[["A"]], curve)
result[c("run_id", "feature_id", "location", "reported_conc", "conc_unit", "outcome")]
```

    ## # A tibble: 3 × 6
    ##   run_id feature_id location reported_conc conc_unit outcome
    ##   <chr>  <chr>         <dbl>         <dbl> <chr>     <chr>  
    ## 1 run 1  p1              4           10.00 mg/L      ok     
    ## 2 run 2  p2              5.1          8.99 mg/L      ok     
    ## 3 run 3  p1              4           15.0  mg/L      ok

Run 2 uses its second peak. Reading the first peak instead would report
B’s area as A, more than twice the right answer.

## Hold back a doubtful match

The spectrum of A in run 3 still matches, but the shoulder means its
area includes something else. Remove that assignment and give a reason.
This makes a new revision, and the earlier result keeps the revision it
came from.

``` r

reviewed <- measure_correspondence_revise(
  tracked, "unassign", revision = "reviewed",
  run_ids = "run 3", feature_ids = "p1",
  reason = "Shoulder on the tail of A"
)
held <- measure_correspondence_quantify(reviewed, tracks[["A"]], curve)
held[c("run_id", "reported_conc", "outcome", "correspondence_revision")]
```

    ## # A tibble: 3 × 4
    ##   run_id reported_conc outcome    correspondence_revision
    ##   <chr>          <dbl> <chr>      <chr>                  
    ## 1 run 1          10.00 ok         reviewed               
    ## 2 run 2           8.99 ok         reviewed               
    ## 3 run 3          NA    unresolved reviewed

``` r

stopifnot(
  identical(held$outcome, c("ok", "ok", "unresolved")),
  is.na(held$reported_conc[3])
)
```

`"unresolved"` differs from `"missing_peak"`. There is a peak in run 3,
and nobody has settled what it is. Ambiguous matches found by
[`measure_correspondence()`](https://jameshwade.github.io/measure/dev/reference/measure_correspondence.md)
get the same outcome without a manual step.

## Use the match in a separation objective

[`measure_correspondence_peaks()`](https://jameshwade.github.io/measure/dev/reference/measure_correspondence_peaks.md)
sorts one run into the compounds you expect and everything else. Both
tables go to
[`measure_separation_objectives()`](https://jameshwade.github.io/measure/dev/reference/measure_separation_objectives.md).

``` r

score <- function(correspondence, run_id) {
  run <- measure_correspondence_peaks(correspondence, run_id, tracks[c("A", "B")])
  objective <- measure_separation_objectives(
    run$peaks,
    expected_analytes = c("A", "B"), require_complete = TRUE,
    unassigned = run$unassigned
  )
  summary(objective)[c("critical_resolution", "n_unassigned", "acceptance_pass")]
}
score(tracked, "run 2")
```

    ## # A tibble: 1 × 3
    ##   critical_resolution n_unassigned acceptance_pass
    ##                 <dbl>        <int> <lgl>          
    ## 1                 2.5            0 TRUE

``` r

score(reviewed, "run 3")
```

    ## # A tibble: 1 × 3
    ##   critical_resolution n_unassigned acceptance_pass
    ##                 <dbl>        <int> <lgl>          
    ## 1                  NA            2 FALSE

Run 2 passes with A and B in either order. Run 3 can’t pass while A is
unresolved, and its resolution stays empty. An optimizer that reads
these values will not be rewarded for a peak nobody can name.
