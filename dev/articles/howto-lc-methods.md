# Plan and review an LC scouting run

A lab has ten minutes of instrument time and 6 mL of mobile phase per
injection. Can a method that separates both peaks still exceed the
budget? This example uses simulated liquid chromatography (LC) programs
and peaks. The analyst supplies both the planned and reported programs.

``` r

library(measure)
library(dplyr)
library(ggplot2)
```

## Reserve time for the whole cycle

Allow four to eight minutes for analysis. A one-minute wash and a minute
of equilibration leave at most eight minutes for the gradient. The
detector delay is a timing offset and consumes no additional solvent. If
the column needs conditioning before acquisition, include
`conditioning_time` in the overheads. It counts toward both budgets.

``` r

space <- measure_method_space(
  solvent_bounds = list(A = c(0.1, 0.9), B = c(0.1, 0.9)),
  runtime_bounds = c(4, 8),
  segment_duration_bounds = c(1, 8),
  n_segments = c(1, 3),
  flow_bounds = c(0.5, 0.8),
  overheads = list(
    post_flush_time = 1, equilibration_time = 1, detector_delay = 0.1
  ),
  max_instrument_time = 10,
  max_solvent_volume = 6,
  time_unit = "min",
  flow_unit = "mL/min",
  space_revision = "scout-01"
)
```

## Check an optimizer suggestion

Try three two-minute segments. The optimizer chooses the duration of
each segment, the fraction of A at each knot and the flow rate. Measure
fills in B so the fractions sum to one. These settings control the LC
method. The reaction and sample formulation stay the same across
injections.

``` r

domain <- measure_method_domain(space, n_segments = 3, backend = "continuous")
suggestion <- list(
  duration_1 = 2, duration_2 = 2, duration_3 = 2,
  fraction_0_A = 0.8, fraction_1_A = 0.3,
  fraction_2_A = 0.3, fraction_3_A = 0.8,
  flow_rate = 0.75
)
candidate <- measure_method_candidate(domain, suggestion)
tidy(candidate, "resources")
```

    ## # A tibble: 1 × 10
    ##   analytical_runtime overhead_time total_instrument_time detector_delay
    ##                <dbl>         <dbl>                 <dbl>          <dbl>
    ## 1                  6             2                     8            0.1
    ## # ℹ 6 more variables: total_solvent_volume <dbl>, max_gradient_slope <dbl>,
    ## #   is_isocratic <lgl>, time_unit <chr>, flow_unit <chr>, volume_unit <chr>

``` r

stopifnot(identical(candidate$metadata$optimizer$parameters, suggestion))
```

Follow solvent B through the ramp, hold and return. The last point marks
the end of acquisition. The wash and equilibration add two more minutes.

![In a simulated gradient, solvent B rises from 20% to 70% over two
minutes, holds until minute four, then returns to 20% by minute
six.](howto-lc-methods_files/figure-html/suggested-gradient-1.png)

At 0.75 mL/min the eight-minute cycle uses exactly 6 mL. Raising the
flow to 0.8 mL/min stays within its own bounds but takes the cycle to
6.4 mL. Return the violation to the optimizer so it can request another
point.

``` r

suggestion$flow_rate <- 0.8
violations <- tryCatch(
  measure_method_candidate(domain, suggestion),
  measure_error_infeasible_method = function(error) error$violations
)
stopifnot(identical(violations$constraint, "max_solvent_volume"))
violations
```

    ## # A tibble: 1 × 5
    ##   constraint         observed limit unit  message                               
    ##   <chr>              <chr>    <chr> <chr> <chr>                                 
    ## 1 max_solvent_volume 6.4      <= 6  mL    max_solvent_volume exceeded (6.4 mL, …

For a choice of instruments, supply `equipment` to
[`measure_method_space()`](https://jameshwade.github.io/measure/dev/reference/measure_method_space.md)
with one row per compatible instrument, column and detector combination.
Use `backend = "mixed"` when the optimizer can choose between them. The
program still needs an instrument-specific adapter before a physical
run.

## Continue a saved design

Start with two methods, save the design, then add a third. Save the
whole object so the sampling choices and earlier candidates stay
together. The same seed and settings produce the same three methods in a
single call.

``` r

first <- measure_method_sample(space, n = 2, seed = 92)
path <- tempfile(fileext = ".rds")
saveRDS(first, path)
design <- measure_method_extend(readRDS(path), n = 1)
stopifnot(identical(design$programs, measure_method_sample(space, 3, seed = 92)$programs))
tidy(design)
```

    ## # A tibble: 3 × 16
    ##   method_id n_segments analytical_runtime overhead_time total_instrument_time
    ##   <chr>          <int>              <dbl>         <dbl>                 <dbl>
    ## 1 M-001              2               6.57             2                  8.57
    ## 2 M-002              3               4.16             2                  6.16
    ## 3 M-003              2               4.82             2                  6.82
    ## # ℹ 11 more variables: total_solvent_volume <dbl>, time_unit <chr>,
    ## #   volume_unit <chr>, flow_unit <chr>, flow_rate <dbl>, temperature <dbl>,
    ## #   column_id <chr>, detector_id <chr>, instrument_id <chr>,
    ## #   is_isocratic <lgl>, feasible <lgl>

## Review a longer wash

Use the first candidate. Suppose the operator reports a four-minute
extension to its wash. Rebuild the program from the analytical schedule
and the reported phase timings. The schedule alone omits the overheads.

``` r

plan <- design$programs[[1]]
reported <- measure_gradient_program(
  as_gradient_times(plan),
  post_flush_time = 5,
  equilibration_time = 1,
  detector_delay = 0.1,
  method_id = plan$metadata$method_id,
  method_revision = "extended-wash"
)
tidy(reported, type = "solvent")
```

    ## # A tibble: 8 × 6
    ##   phase         solvent volume volume_unit duration time_unit
    ##   <chr>         <chr>    <dbl> <chr>          <dbl> <chr>    
    ## 1 pre_flush     A        0     mL              0    min      
    ## 2 pre_flush     B        0     mL              0    min      
    ## 3 analysis      A        2.53  mL              6.57 min      
    ## 4 analysis      B        0.911 mL              6.57 min      
    ## 5 post_flush    A        2.01  mL              5    min      
    ## 6 post_flush    B        0.609 mL              5    min      
    ## 7 equilibration A        0.322 mL              1    min      
    ## 8 equilibration B        0.201 mL              1    min

## Compare the full cycle

The solvent table has one row per solvent in each phase. You can add the
volumes, but adding the durations would count each minute twice. Use the
resource summary to compare totals.

``` r

totals <- bind_rows(
  Planned = tidy(plan, type = "resources"),
  Reported = tidy(reported, type = "resources"),
  .id = "cycle"
)
select(totals, cycle, total_instrument_time, total_solvent_volume)
```

    ## # A tibble: 2 × 3
    ##   cycle    total_instrument_time total_solvent_volume
    ##   <chr>                    <dbl>                <dbl>
    ## 1 Planned                   8.57                 4.49
    ## 2 Reported                 12.6                  6.58

![Two horizontal time bars show the same gradient and equilibration.
Extending the wash from one minute to five takes the cycle from 8.57 to
12.57 minutes, past the ten-minute
limit.](howto-lc-methods_files/figure-html/cycle-comparison-1.png)

The gradient takes the same time in both runs. The extra four minutes of
washing take the cycle past the ten-minute limit (dashed line) and push
solvent use above 6 mL.

## Keep the separation result and review the decision

These simulated peaks elute one minute apart and have baseline widths of
0.4 minutes each. Their resolution is 2.5. The analytical run is
unchanged, so the score for the peaks and analytical runtime stays the
same.

``` r

peaks <- data.frame(analyte = c("early", "late"), location = c(1, 2), width = 0.4)
review <- measure_separation_objectives(
  peaks,
  expected_analytes = c("early", "late"),
  require_complete = TRUE,
  method_program = reported,
  intended_program = plan,
  method_space = space,
  min_resolution = 1.5,
  runtime_reference = 8
)
tidy(review, "comparison")
```

    ## # A tibble: 4 × 5
    ##   resource              unit  intended reported difference
    ##   <chr>                 <chr>    <dbl>    <dbl>      <dbl>
    ## 1 analytical_runtime    min       6.57     6.57       0   
    ## 2 overhead_time         min       2        6          4   
    ## 3 total_instrument_time min       8.57    12.6        4   
    ## 4 total_solvent_volume  mL        4.49     6.58       2.09

``` r

tidy(review$feasibility)
```

    ## # A tibble: 2 × 5
    ##   constraint          observed         limit unit  message                      
    ##   <chr>               <chr>            <chr> <chr> <chr>                        
    ## 1 max_instrument_time 12.5743190888315 <= 10 min   max_instrument_time exceeded…
    ## 2 max_solvent_volume  6.58198662434198 <= 6  mL    max_solvent_volume exceeded …

``` r

review$summary[c("critical_resolution", "method_feasible", "acceptance_pass", "status")]
```

    ## # A tibble: 1 × 4
    ##   critical_resolution method_feasible acceptance_pass status                
    ##                 <dbl> <lgl>           <lgl>           <chr>                 
    ## 1                 2.5 FALSE           FALSE           fail_method_infeasible

``` r

stopifnot(review$summary$critical_resolution == 2.5, !review$summary$acceptance_pass)
```

A positive difference means the reported method used more than planned.
Review the failed constraints before choosing the next injection. The
same arguments work with
[`measure_ms_separation()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_separation.md)
for a panel of MS1 ions. These calculations use declared flow and
composition. Verifying how much solvent a pump actually delivered
requires independent measurements.

Once you have peak times and widths from several runs, you can [predict
which peaks will be hardest to
separate](https://jameshwade.github.io/measure/dev/articles/lc-separation.md)
on a gradient you haven’t run yet.
