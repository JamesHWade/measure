# Repeatability (Within-Run Precision)

Calculates repeatability statistics for replicate measurements performed
under identical conditions (same operator, instrument, short time
interval).

## Usage

``` r
measure_repeatability(data, response_col, group_col = NULL, conf_level = 0.95)
```

## Arguments

- data:

  A data frame containing replicate measurements.

- response_col:

  Name of the column containing the response values.

- group_col:

  Optional name of a grouping column (e.g., concentration level). If
  provided, repeatability is calculated within each group.

- conf_level:

  Confidence level for intervals. Default is 0.95.

## Value

A `measure_precision` object containing:

- `mean`: Mean of the replicates

- `sd`: Standard deviation

- `cv`: Coefficient of variation (%)

- `n`: Number of replicates

- `se`: Standard error

- `ci_lower`, `ci_upper`: Confidence interval for the mean

## Details

Repeatability represents the precision of a method under constant
conditions over a short time interval. It is typically assessed using at
least 6 replicates of a sample at each concentration level of interest.

The coefficient of variation (CV) is reported as a percentage:
`CV = 100 * SD / mean`

## See also

[`measure_intermediate_precision()`](https://jameshwade.github.io/measure/dev/reference/measure_intermediate_precision.md),
[`measure_reproducibility()`](https://jameshwade.github.io/measure/dev/reference/measure_reproducibility.md)

Other precision:
[`measure_gage_rr()`](https://jameshwade.github.io/measure/dev/reference/measure_gage_rr.md),
[`measure_intermediate_precision()`](https://jameshwade.github.io/measure/dev/reference/measure_intermediate_precision.md),
[`measure_reproducibility()`](https://jameshwade.github.io/measure/dev/reference/measure_reproducibility.md)

## Examples

``` r
# Simple repeatability from replicate measurements
data <- data.frame(
  sample_id = rep("QC1", 10),
  concentration = rnorm(10, mean = 100, sd = 2)
)
measure_repeatability(data, "concentration")
#> measure_precision: repeatability 
#> ──────────────────────────────────────────────────────────────────────────────── 
#>   n = 10 
#>   Mean = 99.71 
#>   SD = 1.846 
#>   CV = 1.9 %
#>   95% CI: [98.39, 101]

# Repeatability at multiple concentration levels
data <- data.frame(
  level = rep(c("low", "mid", "high"), each = 6),
  concentration = c(
    rnorm(6, 10, 0.5),
    rnorm(6, 50, 2),
    rnorm(6, 100, 4)
  )
)
measure_repeatability(data, "concentration", group_col = "level")
#> measure_precision: repeatability 
#> ──────────────────────────────────────────────────────────────────────────────── 
#> 
#> Group: low 
#>   n = 6 
#>   Mean = 9.947 
#>   SD = 0.5302 
#>   CV = 5.3 %
#>   95% CI: [9.391, 10.5]
#> 
#> Group: mid 
#>   n = 6 
#>   Mean = 49.8 
#>   SD = 1.88 
#>   CV = 3.8 %
#>   95% CI: [47.83, 51.78]
#> 
#> Group: high 
#>   n = 6 
#>   Mean = 99.98 
#>   SD = 4.844 
#>   CV = 4.8 %
#>   95% CI: [94.9, 105.1]
```
