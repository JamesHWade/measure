# Calculate Chromatographic Retention Indices (Kovats & Van den Dool-Kratz)

Converts retention times to retention indices using a homologous
standard ladder (most commonly n-alkanes). Supports both isothermal
logarithmic **Kovats** retention indices and temperature-programmed
linear **Van den Dool-Kratz** retention indices.

## Usage

``` r
measure_retention_index(
  retention,
  standards,
  method = c("linear", "kovats"),
  dead_time = 0,
  extrapolate = c("none", "warn", "linear")
)
```

## Arguments

- retention:

  Numeric vector of analyte retention times.

- standards:

  A data frame of reference standards with required column `location`
  (strictly increasing finite retention times) and either `carbon`
  (carbon number \\n\\, converted to index \\100 n\\) or `index`
  (explicit retention index values, strictly increasing).

- method:

  Retention index law:

  - `"linear"` (default): Van den Dool-Kratz linear
    temperature-programmed retention index: \$\$I = I_n + (I_N - I_n)
    \frac{t_R - t\_{R,n}}{t\_{R,N} - t\_{R,n}}\$\$

  - `"kovats"`: Isothermal Kovats logarithmic retention index using
    adjusted retention times \\t'\_R = t_R - t_0\\: \$\$I = I_n + (I_N -
    I_n) \frac{\ln(t_R - t_0) - \ln(t\_{R,n} - t_0)}{\ln(t\_{R,N} -
    t_0) - \ln(t\_{R,n} - t_0)}\$\$

- dead_time:

  Non-negative column dead time (\\t_0\\) in the same units as
  `retention` and `standards$location`. Used when `method = "kovats"`
  (default `0`, assuming pre-adjusted retention times if not supplied).
  All standard and analyte retention times must exceed `dead_time` for
  Kovats indices.

- extrapolate:

  How to handle retention times outside the standard ladder:

  - `"none"` (default): return `NA_real_` outside the ladder range.

  - `"warn"`: extrapolate linearly from the nearest standard pair and
    warn.

  - `"linear"`: extrapolate silently from the nearest standard pair.

## Value

An S3 tibble of class `measure_retention_index` with columns:

- `location`: input retention time

- `retention_index`: computed retention index (`NA_real_` if unbracketed
  and `extrapolate = "none"` or invalid for Kovats)

- `bracketed`: logical indicating whether `location` lies within the
  range of `standards$location`

- `lower_index`, `upper_index`: flanking standard retention indices used

## References

Kovats, E. (1958). Gas-chromatographische Charakterisierung organischer
Verbindungen. *Helvetica Chimica Acta*, 41(7), 1915-1932.

Van den Dool, H., & Kratz, P. D. (1963). A generalization of the
retention index system including linear temperature programmed
gas-liquid partition chromatography. *Journal of Chromatography A*, 11,
463-471.

## See also

[`step_measure_retention_index()`](https://jameshwade.github.io/measure/dev/reference/step_measure_retention_index.md)

## Examples

``` r
# Illustrative temperature-programmed n-alkane ladder (C8-C16) and three
# analyte retention times (min); the last analyte (16.0 min) elutes past C16
# and is therefore flagged as unbracketed (NA) unless extrapolation is enabled.
alkanes <- data.frame(
  carbon = c(8, 10, 12, 14, 16),
  location = c(3.2, 5.8, 8.9, 12.1, 15.0)
)
analyte_rt <- c(4.5, 10.5, 16.0)
ri <- measure_retention_index(analyte_rt, standards = alkanes, method = "linear")

# Inspect the alkane calibration ladder and where each analyte falls
plot(
  alkanes$location,
  alkanes$carbon * 100,
  type = "b",
  pch = 16,
  xlim = c(2.5, 16.5),
  ylim = c(750, 1700),
  xlab = "Retention time (min)",
  ylab = "Retention index (IU)",
  main = "Illustrative n-alkane ladder and Van den Dool-Kratz indices"
)
points(
  ri$location[ri$bracketed],
  ri$retention_index[ri$bracketed],
  pch = 17,
  col = "steelblue",
  cex = 1.3
)
abline(v = ri$location[!ri$bracketed], col = "firebrick", lty = 2)
legend(
  "topleft",
  legend = c("Illustrative n-alkane ladder", "Bracketed analytes", "Unbracketed analyte (NA)"),
  pch = c(16, 17, NA),
  lty = c(1, NA, 2),
  col = c("black", "steelblue", "firebrick"),
  cex = 0.85,
  y.intersp = 1.5,
  bty = "n"
)
```
