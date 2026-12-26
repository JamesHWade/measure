# Read an OmniSEC text export

`measure_read_omnisec()` reads the text file that OmniSEC writes with
*Export* for a triple-detection run and returns the detector signals.
`measure_omnisec_settings()` returns the settings in the same file that
an analysis needs, such as concentration, dn/dc and injection volume.

## Usage

``` r
measure_read_omnisec(
  path,
  signals = c("raw", "adjusted"),
  sample_id = NULL,
  injection_id = NULL,
  max_bytes = 64 * 1024^2
)

measure_omnisec_settings(path, max_bytes = 64 * 1024^2)
```

## Arguments

- path:

  Path of the text export.

- signals:

  `"raw"` or `"adjusted"`.

- sample_id, injection_id:

  Identifiers. `sample_id` defaults to the Sample ID in the file and
  `injection_id` to the file name without its extension.

- max_bytes:

  Largest file to read.

## Value

`measure_read_omnisec()` returns a
[`measure_record()`](https://jameshwade.github.io/measure/dev/reference/measure_record.md)
with one injection. `measure_omnisec_settings()` returns a tibble with
one row and the columns `injection_id`, `sample_id`, `solvent`,
`acquired`, `column_set`, `flow_rate` (mL/min), `injection_volume` (mL),
`detector_temperature` (degrees C), `concentration` (mg/mL) and `dn_dc`
(mL/g).

## Details

Channels are named `ri`, `rals`, `lals`, `uv`, `dp` and `ip`. Detectors
that the file does not have are left out.

OmniSEC lists the two viscometer signals without units and on different
scales: the differential pressure `dp` in mV, where 1 mV is 1 Pa, and
the inlet pressure `ip` in kPa. Both are returned in kPa. After a
baseline is subtracted from `dp`, the specific viscosity is
`4 * dp / (ip - 2 * dp)`. The scale was checked against the specific
viscosities that OmniSEC reports in one of its own exports, which agree
within 0.01%.

A long export, saved after an analysis, also holds OmniSEC's
baseline-adjusted signals and slice results. Use `signals = "adjusted"`
to read those signals. They have delays and baselines already applied.

The settings are those typed into OmniSEC. Check them: a concentration
or dn/dc of zero means that none was entered, and is returned as
missing.

## See also

[`measure_record_table()`](https://jameshwade.github.io/measure/dev/reference/measure_record_table.md)
to use the result in a recipe,
[`measure_read_folder()`](https://jameshwade.github.io/measure/dev/reference/measure_read_folder.md)
to read a folder of exports.

## Examples

``` r
# A short export with simulated signals.
volume <- seq(6, 10, by = 0.02)
peak <- exp(-0.5 * ((volume - 8) / 0.3)^2)
path <- tempfile(fileext = ".txt")
writeLines(c(
  "Sample ID\tPullulan 71k",
  "Solvent\t0.1 M NaNO3",
  "Flow Rate (ml/min)\t0.700",
  "Inj. Vol. (ul)\t100.000",
  "",
  "Ret. Vol.\tRI\tRALS\tLALS\tIV - DP\tIV -  IP",
  sprintf(
    "%.5f\t%.3f\t%.3f\t%.3f\t%.3f\t%.5f",
    volume, 93 + 190 * peak, 34 + 24 * peak, 206 + 14 * peak,
    37 + 38 * peak, 33.4 + 0.1 * peak
  )
), path)

run <- measure_read_omnisec(path)
measure_omnisec_settings(path)
#> # A tibble: 1 × 10
#>   injection_id  sample_id solvent acquired column_set flow_rate injection_volume
#>   <chr>         <chr>     <chr>   <chr>    <chr>          <dbl>            <dbl>
#> 1 file1a4a4a9a… Pullulan… 0.1 M … NA       NA               0.7              0.1
#> # ℹ 3 more variables: detector_temperature <dbl>, concentration <dbl>,
#> #   dn_dc <dbl>

# Look at each trace before using it. The peaks should line up near 8 mL.
curves <- run$curves
old <- par(mfrow = c(1, 2))
for (i in 1:2) {
  plot(
    curves$.measures[[i]]$location, curves$.measures[[i]]$value,
    type = "l", xlab = "Retention volume (mL)",
    ylab = paste(curves$channel_id[i], "(mV)"),
    main = "Simulated OmniSEC export"
  )
}

par(old)
```
