# Arrange a record as one row per injection

`measure_record_table()` turns a
[`measure_record()`](https://jameshwade.github.io/measure/dev/reference/measure_record.md)
into the data frame that recipe steps expect, with a measure column for
each channel. Join sample information to it by `sample_id`.

## Usage

``` r
measure_record_table(x, channels = NULL)
```

## Arguments

- x:

  A
  [`measure_record()`](https://jameshwade.github.io/measure/dev/reference/measure_record.md).

- channels:

  Channel IDs to keep. The default keeps all of them.

## Value

A tibble with `injection_id`, `sample_id`, and one measure column per
channel, named by channel ID.

## Details

A channel with a declared unit carries that unit into the recipe, so
steps that check units can use it. An injection without a channel has an
empty curve there.

## Examples

``` r
record <- measure_record(
  samples = tibble::tibble(sample_id = "s1"),
  injections = tibble::tibble(injection_id = "i1", sample_id = "s1"),
  channels = tibble::tibble(channel_id = "ri"),
  curves = tibble::tibble(
    curve_id = "c1",
    injection_id = "i1",
    channel_id = "ri",
    .measures = list(new_measure_tbl(1:3, c(0, 1, 0)))
  )
)
measure_record_table(record)
#> # A tibble: 1 × 3
#>   injection_id sample_id      ri
#>   <chr>        <chr>      <meas>
#> 1 i1           s1        [3 × 2]
```
