# Review candidate ions from mzML

Two library entries can explain the same peak. In this example, two
centroids at m/z 100 contribute seven and three counts to the apex. Both
candidates use those same ten counts. Adding the candidates’ areas would
count the signal twice.

## Read a run and inspect the source

The package includes a synthetic five-scan mzML file. Install the
optional xml2 package to read it. Supply IDs from your experiment so the
sample and injection remain distinct from the filename.

``` r

library(measure)
path <- system.file("extdata", "centroid-ms1.mzML", package = "measure")
run <- measure_read_mzml(
  path, sample_id = "mixture", injection_id = "inj-01",
  channel_id = "ms", stream_id = "ms1", source_id = "export-01"
)
run$streams
```

    ## # A tibble: 1 × 9
    ##   stream_id injection_id channel_id kind  source_id time_unit mz_unit value_name
    ##   <chr>     <chr>        <chr>      <chr> <chr>     <chr>     <chr>   <chr>     
    ## 1 ms1       inj-01       ms         ms    export-01 s         m/z     intensity 
    ## # ℹ 1 more variable: value_unit <chr>

``` r

measure_parser(run)
```

    ## <measure_parser_declaration>
    ##   Parser: measure_read_mzml 0.0.1.9004
    ##   Profile: measure-acquisition v1
    ##   Source format: mzML 1.1.0
    ##   Source digests: 1
    ##   Omitted fields: 3
    ##   Assumptions: 4

The stream declares seconds and counts. The reader keeps the original
spectrum IDs and numbers centroids from one across all spectra. The
input file supplies no saturation assessment. Retain the original mzML
alongside the native acquisition for instrument settings and processing
history.

## Share one centroid stream

To send the MS1 spectra to another reader, select the stream explicitly.
The writer needs a new filename. It stores both arrays as uncompressed
64-bit floats, so even a small source file can expand. Pass the same
local `schema` path to both functions to check XML structure as well.

``` r

exchange <- tempfile(fileext = ".mzML")
measure_write_mzml(run, exchange, "ms1")
copy <- measure_read_mzml(
  exchange, sample_id = "mixture", injection_id = "inj-01",
  channel_id = "ms", stream_id = "ms1", source_id = "shared-copy"
)
stopifnot(identical(copy$scans, run$scans))
copy$record$sources
```

    ## # A tibble: 1 × 3
    ##   source_id   source_name           source_sha256                               
    ##   <chr>       <chr>                 <chr>                                       
    ## 1 shared-copy file35eb3dcb7715.mzML e6d2b7cd376e81686680d49b49900244933ac9232dc…

``` r

unlink(exchange)
```

The copy has a new file digest. Its point numbers refer to centroids in
that file. Keep a native bundle with
[`write_measure_acquisition()`](https://jameshwade.github.io/measure/dev/reference/measure-acquisition-bundle.md)
for other detector streams, annotations and original source links.
Missing scans and known saturation flags prevent this export because
this profile cannot represent them faithfully.

## Compare a candidate with a negative control

Use an inclusive window of 0.01 m/z on either side of each target. The
five sampled times are 0, 1, 2, 4 and 5 seconds. Integrating the
observed counts over these unequal intervals gives
$`2 + 7 + 12 + 1 = 22`$ count-seconds. There is no baseline subtraction
or extrapolation to an unobserved boundary.

``` r

targets <- data.frame(
  candidate_id = c("A", "control"),
  ion_id = c("A1", "C1"),
  mz = c(100, 105)
)
review_ions <- function(targets) {
  measure_ms_targets(
    run, "ms1", "positive", targets, time_range = c(0, 5),
    tolerance = 0.01, tolerance_unit = "mz", min_height = 5
  )
}
result <- review_ions(targets)
fields <- c("candidate_id", "status", "apex_time", "height", "area",
            "saturation_unknown")
result$summary[fields]
```

    ## # A tibble: 2 × 6
    ##   candidate_id status      apex_time height  area saturation_unknown
    ##   <chr>        <chr>           <dbl>  <dbl> <dbl> <lgl>             
    ## 1 A            detected            2     10    22 TRUE              
    ## 2 control      no_evidence        NA      0     0 FALSE

``` r

stopifnot(
  identical(result$summary$status, c("detected", "no_evidence")),
  result$summary$area[[1]] == 22
)
```

``` r

library(ggplot2)
ggplot(dplyr::bind_rows(result$traces),
       aes(retention_time, value, colour = candidate_id)) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 2.5) +
  scale_colour_manual(values = c(A = "#006866", control = "#AD481A")) +
  labs(x = "Time (s)", y = "Extracted signal (counts)", colour = "Candidate") +
  theme_minimal(base_size = 12)
```

![The m/z 100 trace peaks at 10 counts after two seconds. The m/z 105
control stays at
zero.](howto-ms1-targets_files/figure-html/plot-ms1-1.png)

The control has no contributing ions. A missing scan would leave a gap
and prevent an area estimate. The detected peak is evidence for a signal
within the chosen window. Assigning a structure requires independent
evidence.

## Measure a peak on the sampled time grid

Request peak shape to see where the signal crosses half its height above
the higher of the two endpoint values. Here both endpoints are zero. The
first crossing falls between 1 and 2 seconds and the second between 2
and 4 seconds. Interpolate each crossing in time before subtracting
them.

``` r

shape <- measure_ms_targets(
  run, "ms1", "positive", targets, c(0, 5),
  tolerance = 0.01, tolerance_unit = "mz", peak_shape = TRUE
)
shape$summary[c("ion_id", "apex_scan_id", "prominence", "half_height_left",
                "half_height_right", "fwhm", "shape_status")]
```

    ## # A tibble: 2 × 7
    ##   ion_id apex_scan_id prominence half_height_left half_height_right  fwhm
    ##   <chr>  <chr>             <dbl>            <dbl>             <dbl> <dbl>
    ## 1 A1     scan=13              10             1.17              3.25  2.08
    ## 2 C1     NA                   NA            NA                NA    NA   
    ## # ℹ 1 more variable: shape_status <chr>

``` r

left <- 1 + (5 - 4) / (10 - 4)
right <- 2 + 2 * (10 - 5) / (10 - 2)
stopifnot(
  isTRUE(all.equal(shape$summary$fwhm[1], right - left)),
  is.na(shape$summary$fwhm[2])
)
```

The resulting full width at half maximum (FWHM) is about 2.08 seconds.
Changing the window can change the endpoint baseline and the width. The
raw area stays on the original intensity scale. If a second local
maximum appears, inspect the trace before interpreting the feature.

## Check which ions follow the peak

The apex scan also contains m/z 120. Does its signal rise and fall with
m/z 100? Use the latter as the anchor. For this example require the apex
times to agree within one second and a cosine of at least 0.95 between
the two traces after subtracting each endpoint baseline and clipping at
zero.

``` r

panel <- rbind(
  targets,
  data.frame(candidate_id = "background", ion_id = "B1", mz = 120)
)
review <- measure_ms_coherence(
  run, "ms1", "positive", panel, c(0, 5),
  anchor = "A1", tolerance = 0.01, tolerance_unit = "mz",
  max_apex_delta = 1, min_cosine = 0.95
)
review$summary[c("ion_id", "status", "cosine", "decision", "included")]
```

    ## # A tibble: 3 × 5
    ##   ion_id status      cosine decision    included
    ##   <chr>  <chr>        <dbl> <chr>       <lgl>   
    ## 1 A1     detected         1 anchor      TRUE    
    ## 2 C1     no_evidence     NA no_evidence FALSE   
    ## 3 B1     tie             NA tie         FALSE

``` r

review$apex_scan$.measures[[1]]
```

    ## # A measure_tbl: 3 x 2
    ##   location value
    ##      <dbl> <dbl>
    ## 1      100     7
    ## 2      120     3
    ## 3      100     3

``` r

review$spectrum
```

    ## # A tibble: 1 × 3
    ##   ion_id    mz intensity
    ##   <chr>  <dbl>     <dbl>
    ## 1 A1       100        10

``` r

stopifnot(
  identical(review$summary$included, c(TRUE, FALSE, FALSE)),
  nrow(review$apex_scan$.measures[[1]]) == 3,
  review$spectrum$intensity == 10
)
```

The signal at m/z 120 stays at three counts throughout, so it has no
unique apex. The reduced spectrum keeps only the anchor, with the two
contributions at m/z 100 summed. It uses the declared target
coordinates. Inspect the original scan for measured centroid positions.
Even when two traces pass both thresholds, coelution alone cannot
identify a compound.

## Trace the ambiguity back to a scan

Add a competing ion at the same target m/z. Inspect the apex scan using
the trace’s point indices. They are positions within the original
spectrum, including both copies of m/z 100 in their original order.

``` r

competing <- review_ions(rbind(
  targets, data.frame(candidate_id = "B", ion_id = "B1", mz = 100)
))
competing$summary[c("candidate_id", "status", "competing_candidate_ids")]
```

    ## # A tibble: 3 × 3
    ##   candidate_id status      competing_candidate_ids
    ##   <chr>        <chr>       <list>                 
    ## 1 A            ambiguous   <chr [1]>              
    ## 2 control      no_evidence <chr [0]>              
    ## 3 B            ambiguous   <chr [1]>

``` r

trace <- competing$traces[[1]]
apex <- which.max(trace$value)
scan <- match(trace$scan_id[apex], run$scans$scan_id)
points <- trace$.point_indices[[apex]]
run$scans$.measures[[scan]][points, ]
```

    ## # A measure_tbl: 2 x 2
    ##   location value
    ##      <dbl> <dbl>
    ## 1      100     7
    ## 2      100     3

``` r

run$scans$.source_rows[[scan]][points]
```

    ## [1] 4 6

``` r

stopifnot(
  identical(competing$summary$status, c("ambiguous", "no_evidence", "ambiguous")),
  identical(points, c(1L, 3L))
)
```

The two traces match at every scan. Where did the ten counts at the apex
come from?

![Overlapping A1 and B1 traces peak at ten counts after two seconds. The
scan below shows two points at m/z 100 with seven and three counts. Both
candidates use those same
points.](howto-ms1-targets_files/figure-html/plot-ms1-ambiguity-1.png)

At m/z 100, one point contributes seven counts and the other contributes
three. A1 and B1 both use those points. We can measure the peak, but
this scan can’t tell us which candidate produced it.

To save the raw acquisition and parser declaration, pass a new directory
to `write_measure_acquisition(run, "mixture-bundle")`. Keep the target
table, threshold and chosen window with your analysis script so you can
reproduce the review after
[`read_measure_acquisition()`](https://jameshwade.github.io/measure/dev/reference/measure-acquisition-bundle.md).

## Match ions to UV peaks

A mass spectrometer often sees each peak a little later than the UV
detector, because the sample passes through extra tubing. Record that
delay before you decide which ion belongs with which UV peak.

This simulated injection has UV peaks at 2.0 and 2.1 minutes. The mass
spectrometer runs 0.1 minutes late, so ion A1 reaches it at 2.1 minutes,
just as the UV detector sees the second peak. Ion C1 has no UV signal.

``` r

time <- seq(180, 260) / 100
gauss <- function(center, height) {
  height * exp(-0.5 * ((time - center) / 0.02)^2)
}
uv <- data.frame(id = "inj-02", time, absorbance = gauss(2, 80) + gauss(2.1, 60))
counts <- cbind(gauss(2.1, 900), gauss(2.2, 700), gauss(2.4, 500))

paired <- measure_acquisition(
  measure_record(
    samples = tibble::tibble(sample_id = "mixture"),
    injections = tibble::tibble(injection_id = "inj-02", sample_id = "mixture"),
    channels = tibble::tibble(channel_id = c("uv", "ms"))
  ),
  streams = tibble::tibble(
    stream_id = c("uv", "ms1"), injection_id = "inj-02",
    channel_id = c("uv", "ms"), kind = c("nd", "ms"),
    time_unit = c(NA, "min"), mz_unit = c(NA, "m/z")
  ),
  scans = tibble::tibble(
    scan_id = paste0("scan=", seq_along(time)), stream_id = "ms1",
    scan_index = seq_along(time), scan_status = "acquired",
    retention_time = time, polarity = "positive", ms_level = 1L,
    spectrum_type = "centroid",
    .measures = lapply(seq_along(time), function(i) {
      new_measure_tbl(c(200, 300, 400), counts[i, ])
    })
  )
)
paired <- measure_set_ms_metadata(paired, measure_ms_metadata(tibble::tibble(
  stream_id = c("uv", "ms1"),
  detector_offset = c(0, 0.1), detector_offset_unit = "min"
)))
```

Find the peaks in each signal, then compare their apex times. Accept a
distance of up to 0.02 minutes.

``` r

uv_peaks <- recipes::recipe(~., data = uv) |>
  recipes::update_role(id, new_role = "id") |>
  step_measure_input_long(absorbance, location = vars(time)) |>
  step_measure_peaks_detect(min_height = 10, min_prominence = 5) |>
  recipes::prep() |>
  recipes::bake(new_data = NULL)

ions <- measure_ms_targets(
  paired, "ms1", "positive",
  data.frame(
    candidate_id = c("A", "B", "C"), ion_id = c("A1", "B1", "C1"),
    mz = c(200, 300, 400)
  ),
  time_range = c(1.8, 2.6), tolerance = 0.01, tolerance_unit = "mz"
)
matches <- measure_ms_match_peaks(
  paired, ions, uv_peaks$.peaks[[1]], "uv", max_delta = 0.02
)
matches$ions[c("ion_id", "ion_status", "match_status", "peak_ids")]
```

    ## # A tibble: 3 × 4
    ##   ion_id ion_status match_status peak_ids 
    ##   <chr>  <chr>      <chr>        <list>   
    ## 1 A1     detected   one_peak     <int [1]>
    ## 2 B1     detected   one_peak     <int [1]>
    ## 3 C1     detected   no_peak      <int [0]>

``` r

matches$links[c("ion_id", "peak_id", "ion_time", "peak_time", "delta", "decision")]
```

    ## # A tibble: 6 × 6
    ##   ion_id peak_id ion_time peak_time  delta decision     
    ##   <chr>    <int>    <dbl>     <dbl>  <dbl> <chr>        
    ## 1 A1           1      2         2    0     matched      
    ## 2 A1           2      2         2.1 -0.100 time_mismatch
    ## 3 B1           1      2.1       2    0.100 time_mismatch
    ## 4 B1           2      2.1       2.1  0     matched      
    ## 5 C1           1      2.3       2    0.300 time_mismatch
    ## 6 C1           2      2.3       2.1  0.200 time_mismatch

``` r

stopifnot(identical(matches$ions$peak_ids, list(1L, 2L, integer())))
```

![Two stacked panels of scaled signals against time, with dashed lines
at the UV peaks at 2.0 and 2.1 minutes. In the upper panel, with times
as recorded, ion A1 lies on the second UV peak. In the lower panel, with
the 0.1 minute offset removed, A1 lies on the first UV peak and B1 on
the second. Ion C1 matches
neither.](howto-ms1-targets_files/figure-html/plot-uv-ms-1.png)

Simulated UV and ion signals, each scaled to its highest point. Dashed
lines mark the UV peaks.

Without the offset, A1 would match the second UV peak and B1 would match
nothing. If you have not recorded an offset,
[`measure_ms_match_peaks()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_match_peaks.md)
stops and asks for one. Record 0 when the detectors have no delay
between them.

The `links` table also keeps the pairs that failed, with their
distances. A match means two signals occurred together within your
limit. A compound that absorbs no UV light, such as C here, still needs
review, and two compounds that elute together can match the same peak.

## Check a measured run

The [Bioconductor msdata
package](https://bioconductor.org/packages/msdata/) supplies a measured
Bruker micrOTOF-Q UPLC example. The [comparison scripts and per-scan
results](https://github.com/JamesHWade/measure/tree/main/tools/mzml) use
`microtofq/MM8.mzML` from msdata 0.53.1. To repeat the extraction with
that package installed, use the stream’s minute coordinates.

``` r

file <- system.file("microtofq", "MM8.mzML", package = "msdata", mustWork = TRUE)
mm8 <- measure_read_mzml(file, "MM8", "inj", "ms", "ms1", "file")
ion <- data.frame(candidate_id = "unknown", ion_id = "ion-1", mz = 216.092)
measured <- measure_ms_targets(
  mm8, "ms1", "positive", ion, c(0.94, 1.02),
  tolerance = 0.005, tolerance_unit = "mz"
)
measured$summary[fields]
```

The window was chosen after inspecting the data. Its 14 scans span
0.944767 to 1.017680 minutes. Point 187 of `scan=174` contributes 14,936
counts at 0.978433 minutes. The raw area is 724.0986745 count-minutes.
Both ends of the window have positive signal, so this is a partial area.
The comparison tests file interpretation and arithmetic. It leaves
chemical identity, recovery and instrument accuracy open.

### Why the apex scan alone can mislead

At scan 174 the ion near m/z 191.018 reaches its maximum, just like m/z
216.092. Compare both traces over the same 14 scans, together with a
signal near m/z 148.066 and an empty window.

``` r

panel <- data.frame(
  candidate_id = c("first", "second", "third", "control"),
  ion_id = c("anchor", "spike", "split", "absent"),
  mz = c(216.092, 191.018, 148.066, 2000)
)
comparison <- measure_ms_coherence(
  mm8, "ms1", "positive", panel, c(0.94, 1.02),
  anchor = "anchor", tolerance = 0.005, tolerance_unit = "mz",
  max_apex_delta = 0.006, min_cosine = 0.9, min_prominence = 100
)
comparison$summary[c("ion_id", "apex_scan_id", "fwhm", "cosine", "decision")]
```

The spike spans only 0.00387 minutes at half height, compared with
0.03734 minutes for the anchor. Its trace cosine is 0.457, well below
the chosen 0.9 threshold. The trace at m/z 148.066 has two local maxima,
so the comparison withholds both width and cosine. Only the anchor
remains.

For a second exploratory window, the [independent
comparison](https://github.com/JamesHWade/measure/tree/main/tools/mzml)
finds a pair with cosine 0.914 at scan 187. These windows illustrate the
rule on measured signals. Neither supplies ground truth for identity.

When passing reduced spectra to
[`measure_correspondence()`](https://jameshwade.github.io/measure/dev/reference/measure_correspondence.md)
as `ms_spectrum`, keep the same target panel, units and extraction
policy across runs. Matching uses the declared m/z coordinates, so a
single common target can give a perfect cosine even for unrelated
signals. Retain the original scans and excluded alternatives for review.
