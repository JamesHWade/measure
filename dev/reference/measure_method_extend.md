# Extend a reproducible chromatography method design

Replays a seeded
[`measure_method_sample()`](https://jameshwade.github.io/measure/dev/reference/measure_method_sample.md)
from its beginning and verifies that the replayed prefix is identical to
`design` before returning the requested additional programs. Replaying
the full sequence means that rejected candidates and duplicate checks
occur in the same order after a design has been saved and restored with
[`saveRDS()`](https://rdrr.io/r/base/readRDS.html). Unseeded designs and
designs made by older versions without replay metadata are rejected.

## Usage

``` r
measure_method_extend(design, n, max_attempts = NULL)
```

## Arguments

- design:

  A seeded `measure_method_design` returned by
  [`measure_method_sample()`](https://jameshwade.github.io/measure/dev/reference/measure_method_sample.md).

- n:

  Positive integer number of additional feasible programs to append.

- max_attempts:

  Maximum number of candidate draws allowed for the full replay,
  including the programs already present in `design`. By default, this
  allows the previous attempt count plus `max(200, 50 * n)` new draws.

## Value

A `measure_method_design` containing the original programs followed by
`n` additional programs. The original program IDs, ordering, sampling
strategy, search space, deduplication decisions, and cumulative attempt
count are retained.

## See also

[`measure_method_sample()`](https://jameshwade.github.io/measure/dev/reference/measure_method_sample.md),
[`measure_method_space()`](https://jameshwade.github.io/measure/dev/reference/measure_method_space.md)

## Examples

``` r
space <- measure_method_space(
  solvent_bounds = list(A = c(0.2, 0.8), B = c(0.2, 0.8)),
  runtime_bounds = c(5, 10),
  segment_duration_bounds = c(2, 6),
  n_segments = c(1L, 2L),
  flow_bounds = c(0.5, 1)
)
initial <- measure_method_sample(space, n = 2, seed = 1)
extended <- measure_method_extend(initial, n = 1)
length(extended$programs)
#> [1] 3
```
