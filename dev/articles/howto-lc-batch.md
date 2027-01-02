# How-to: quantify an externally calibrated scalar chromatography batch

Which samples can you report a concentration for? We’ll use a simulated
batch of 13 HPLC-UV injections to go from chromatograms to
concentrations, check the calibration and flag samples that need a
second look.

``` r

library(measure)
library(dplyr)
library(ggplot2)
```

## Read the batch file and manifest

The control batch (`lc_batch_control.csv`) contains 13 injections on a
single UV 254 nm channel (`3.00` to `7.50` min at `0.02` min spacing,
226 points per injection). Every injection includes a sloping baseline
and an unrelated matrix peak near `3.70` min outside the declared
analyte retention window `[4.8, 5.6]` min.

[`read_measure_record_delim()`](https://jameshwade.github.io/measure/dev/reference/read_measure_record_delim.md)
reads the raw CSV bytes once, records the file’s SHA-256 digest, and
retains the exact parsed row ordinal (`.source_rows`) for every
chromatogram point.

``` r

data_path <- system.file(
  "extdata",
  "lc_batch_control.csv",
  package = "measure",
  mustWork = TRUE
)
manifest_path <- system.file(
  "extdata",
  "lc_batch_manifest.csv",
  package = "measure",
  mustWork = TRUE
)

columns <- c(
  sample_id = "sample_id",
  injection_id = "injection_id",
  channel_id = "channel_id",
  channel_name = "channel_name",
  curve_id = "curve_id",
  axis_name = "axis_name",
  axis_unit = "axis_unit",
  value_name = "value_name",
  value_unit = "value_unit",
  location = "location",
  value = "value"
)

record <- read_measure_record_delim(
  data_path,
  columns = columns,
  source_id = "lc-batch-control"
)
expected_sha256 <- "8a9f439a1e4c413d0e6abc138ff8bc26e36282d2210a7f0573c116c3e8769949"
stopifnot(identical(record$sources$source_sha256[[1]], expected_sha256))

manifest <- utils::read.csv(manifest_path, stringsAsFactors = FALSE)
manifest
```

    ##    batch_order injection_id injection_type nominal_conc dilution_factor
    ## 1            1       INJ-01          blank           NA               1
    ## 2            2       INJ-02       standard            5               1
    ## 3            3       INJ-03       standard           10               1
    ## 4            4       INJ-04       standard           25               1
    ## 5            5       INJ-05       standard           50               1
    ## 6            6       INJ-06       standard          100               1
    ## 7            7       INJ-07             qc           15               1
    ## 8            8       INJ-08             qc           60               1
    ## 9            9       INJ-09        unknown           NA               1
    ## 10          10       INJ-10        unknown           NA               2
    ## 11          11       INJ-11        unknown           NA               1
    ## 12          12       INJ-12        unknown           NA               1
    ## 13          13       INJ-13        unknown           NA               1

The manifest declares:

- **Blank (`INJ-01`)**: zero analyte; checked against a blank ceiling of
  20% of the fitted LLOQ response.
- **Standards (`INJ-02` to `INJ-06`)**: five calibration levels spanning
  `5` to `100` mg/L (`cal-control-v1`).
- **QC injections (`INJ-07`, `INJ-08`)**: low QC (`15` mg/L, passing
  within ±15%) and high QC (`60` mg/L, intentionally biased +22% to
  exercise QC failure).
- **Unknowns (`INJ-09` to `INJ-13`)**: an undiluted in-range sample (~35
  mg/L), a 2x diluted sample (~40 mg/L in vial, ~80 mg/L reported), an
  above-ULOQ sample (~135 mg/L), a missing-peak sample (non-detect), and
  an interfered sample with two resolved peaks inside `[4.8, 5.6]` min.

## Run peak integration, calibration, and QC

[`measure_quantify_batch()`](https://jameshwade.github.io/measure/dev/reference/measure_quantify_batch.md)
extracts the curves via
[`measure_record_curves()`](https://jameshwade.github.io/measure/dev/reference/measure_record_curves.md),
runs
[`step_measure_peaks_detect()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_detect.md)
(prominence ≥ 1.0 mAU) and
[`step_measure_peaks_integrate()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_integrate.md)
(trapezoidal area above a local linear baseline clamped at zero), fits
unweighted linear regression `area ~ nominal_conc` via
[`measure_calibration_fit()`](https://jameshwade.github.io/measure/dev/reference/measure_calibration_fit.md),
checks in-vial concentrations against `[5, 100]` mg/L before applying
`dilution_factor`, and verifies QC injections via
[`measure_calibration_verify()`](https://jameshwade.github.io/measure/dev/reference/measure_calibration_verify.md).

``` r

batch <- measure_quantify_batch(
  record = record,
  manifest = manifest,
  window = c(4.8, 5.6),
  analyte = "caffeine_control",
  conc_unit = "mg/L",
  calibration_revision = "cal-control-v1",
  min_prominence = 1.0,
  integration_method = "trapezoid",
  baseline = "local",
  model = "linear",
  weights = "none",
  qc_acceptance_pct = 15,
  blank_max_pct_lloq = 20
)
batch
```

    ## <measure_batch_results>
    ##   Analyte: caffeine_control (channel: uv254)
    ##   Result type: external_calibrated_concentration (peak_area)
    ##   Window: [4.8, 5.6]
    ##   Calibration: linear (weights = none, revision = cal-control-v1, R² = 0.999996)
    ##   Range: 5 to 100 mg/L
    ##   Injections: 13 (standards = 5, blanks = 1, qc = 2, unknowns = 5)
    ##   Outcomes: above_uloq=1, blank_ok=1, calibrated=5, interfered_peak=1, missing_peak=1, ok=2, qc_fail=1, qc_pass=1

## Which samples give a concentration?

Count the peaks inside the shaded window in each of these simulated
chromatograms. All three have a small peak near 3.7 minutes. It’s
outside the window, so it doesn’t count.

``` r

unknowns <- summary(batch) |>
  filter(sample_id %in% c("UNK-01", "UNK-04", "UNK-05")) |>
  select(injection_id, sample_id, peak_count, area, reported_conc, outcome)
```

![Three simulated UV chromatograms on the same scale. Between 4.8 and
5.6 minutes, UNK-01 has one peak at 5.20, UNK-04 has none and UNK-05 has
two at 5.04 and 5.40
minutes.](howto-lc-batch_files/figure-html/compare-unknowns-1.png)

Only `UNK-01` gives us a single peak to integrate. For `UNK-04` there’s
no peak in the window. For `UNK-05` we can’t tell which of the two peaks
belongs to the analyte. Neither sample gets a concentration.

``` r

unknowns
```

    ## # A tibble: 3 × 6
    ##   injection_id sample_id peak_count  area reported_conc outcome        
    ##   <chr>        <chr>          <int> <dbl>         <dbl> <chr>          
    ## 1 INJ-09       UNK-01             1  51.3          35.0 ok             
    ## 2 INJ-12       UNK-04             0  NA            NA   missing_peak   
    ## 3 INJ-13       UNK-05             2  NA            NA   interfered_peak

## Inspect the batch results

Every row in `summary(batch)` carries the injection identity, peak
bounds, integrated area, calibration revision, estimated in-vial
concentration, dilution-adjusted reported concentration, outcome, QC
status, and exact CSV source-row bounds for both the chromatogram and
the integrated peak.

``` r

res <- summary(batch)
res |>
  select(
    injection_id,
    sample_id,
    injection_type,
    peak_count,
    area,
    calibration_revision,
    dilution_factor,
    estimated_conc,
    reported_conc,
    outcome,
    qc_status,
    peak_source_row_start,
    peak_source_row_end
  )
```

    ## # A tibble: 13 × 13
    ##    injection_id sample_id injection_type peak_count   area calibration_revision
    ##    <chr>        <chr>     <chr>               <int>  <dbl> <chr>               
    ##  1 INJ-01       BLK-01    blank                   0  NA    cal-control-v1      
    ##  2 INJ-02       STD-05    standard                1   7.88 cal-control-v1      
    ##  3 INJ-03       STD-10    standard                1  15.0  cal-control-v1      
    ##  4 INJ-04       STD-25    standard                1  37.0  cal-control-v1      
    ##  5 INJ-05       STD-50    standard                1  73.0  cal-control-v1      
    ##  6 INJ-06       STD-100   standard                1 146.   cal-control-v1      
    ##  7 INJ-07       QC-LOW    qc                      1  22.8  cal-control-v1      
    ##  8 INJ-08       QC-HIGH   qc                      1 107.   cal-control-v1      
    ##  9 INJ-09       UNK-01    unknown                 1  51.3  cal-control-v1      
    ## 10 INJ-10       UNK-02    unknown                 1  58.6  cal-control-v1      
    ## 11 INJ-11       UNK-03    unknown                 1 196.   cal-control-v1      
    ## 12 INJ-12       UNK-04    unknown                 0  NA    cal-control-v1      
    ## 13 INJ-13       UNK-05    unknown                 2  NA    cal-control-v1      
    ## # ℹ 7 more variables: dilution_factor <dbl>, estimated_conc <dbl>,
    ## #   reported_conc <dbl>, outcome <chr>, qc_status <chr>,
    ## #   peak_source_row_start <int>, peak_source_row_end <int>

Notice how failure modes stay explicit rather than collapsing into valid
zeros or silently extrapolated values:

- `INJ-08` (`QC-HIGH`) fails QC (`outcome = "qc_fail"`,
  `qc_status = "fail"`), and `batch$verification` reports
  `overall_pass = FALSE`.
- `INJ-11` (`UNK-03`) retains its raw in-vial estimate (`134.91` mg/L)
  for diagnostics while leaving `reported_conc = NA` with
  `outcome = "above_uloq"`.
- `INJ-12` (`UNK-04`) reports `outcome = "missing_peak"` with
  `area = NA` and `reported_conc = NA`.
- `INJ-13` (`UNK-05`) detects two peaks inside `[4.8, 5.6]` min and
  reports `outcome = "interfered_peak"` rather than silently selecting
  one.

## Inspect chromatograms and calibration

``` r

autoplot(batch, type = "chromatograms")
```

![Batch UV chromatograms faceted by injection type with the 4.8 to 5.6
minute analyte retention window
shaded.](howto-lc-batch_files/figure-html/plots-1.png)

``` r

autoplot(batch, type = "calibration")
```

![External linear calibration curve showing the five standards and
overlaid QC and unknown
responses.](howto-lc-batch_files/figure-html/cal-plot-1.png)

## Compare with an independent calculation

Before running the comparison, we declare tolerances of `1e-9 mAU·min`
for peak areas and calibration parameters, `1e-9 mg/L` for estimated and
reported concentrations, and exact agreement on file SHA-256, peak
counts, outcomes, QC flags, and peak source-row spans.

An independent standard-library Python script reads
`lc_batch_control.csv` and `lc_batch_manifest.csv` directly from raw
bytes and reproduces every quantity. [Independent Python
reference](https://github.com/JamesHWade/measure/blob/main/tools/chromatography/batch-reference.py)

``` r

tol <- 1e-9
coefs <- stats::coef(batch$calibration$model)
stopifnot(
  abs(unname(coefs[[1]]) - 0.5686644570673636) < tol,
  abs(unname(coefs[[2]]) - 1.4511419544975344) < tol,
  abs(res$area[[2]] - 7.878024541962506) < tol,
  abs(res$reported_conc[[9]] - 34.99324700912393) < tol,
  abs(res$reported_conc[[10]] - 79.97846280752921) < tol,
  is.na(res$reported_conc[[11]]),
  identical(res$outcome[[11]], "above_uloq"),
  identical(res$outcome[[12]], "missing_peak"),
  identical(res$outcome[[13]], "interfered_peak")
)
```

## Export a standalone report

To save the report, install the `quarto` R package and the Quarto CLI.
[`render_measure_report()`](https://jameshwade.github.io/measure/dev/reference/render_measure_report.md)
uses
[`measure_report_sections()`](https://jameshwade.github.io/measure/dev/reference/measure_report_sections.md)
to collect the method provenance, quantitation table, calibration plot
and chromatograms.

``` r

render_measure_report(
  batch,
  "lc-batch-control-report.html",
  title = "External Calibration Batch Control (cal-control-v1)",
  open = FALSE
)
```

## What does the simulated batch check?

The 13 injections in `lc_batch_control.csv` use simulated Gaussian peaks
on a sloping baseline. The independent calculation checks how
[`measure_quantify_batch()`](https://jameshwade.github.io/measure/dev/reference/measure_quantify_batch.md)
integrates peaks, fits the calibration, applies dilutions and flags
problems. The batch reports concentrations for `UNK-01` and `UNK-02`
even though `QC-HIGH` failed. Agreement on the arithmetic does not
qualify a method for instrument data. [Issue
\#84](https://github.com/JamesHWade/measure/issues/84) tracks the
comparison with a measured batch and independently known results.

## Working with instrument data

These functions are part of `measure`. None requires a technique pack.

- **Vendor files.**
  [`measure_read_chromatogram()`](https://jameshwade.github.io/measure/dev/reference/measure_read_chromatogram.md)
  uses the optional R package `chromConverter` to read supported files
  into a measurement record. For diode-array data, choose a `wavelength`
  to extract a single trace. The CSV import above needs no vendor
  reader.
- **System suitability.** Give
  [`measure_peak_sst()`](https://jameshwade.github.io/measure/dev/reference/measure_peak_sst.md)
  a trace and its detected peaks to calculate tailing factors, plate
  counts and resolution between adjacent peaks. Compare those values
  with your method’s acceptance limits.
- **Overlapping peaks.**
  [`measure_dad_deconvolve()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_deconvolve.md)
  needs a spectrum at each time point. The single 254 nm trace for
  `UNK-05` cannot supply that information. The [LC-DAD
  guide](https://jameshwade.github.io/measure/dev/articles/howto-lc-dad.md)
  shows how to check whether the data support a separation. The default
  engine runs in R. Only `engine = "mocca2"` needs `reticulate` and the
  Python package `mocca2`.
