# Analytical records: samples, injections, channels, and curves

``` r

library(measure)
library(dplyr)
library(recipes)
```

## Record relationships

A `measure_record` connects four practical levels:

| Table | One row represents | Key relationship |
|:---|:---|:---|
| `samples` | One specimen or prepared sample | `sample_id` |
| `injections` | One acquisition of a sample | `sample_id` links to `samples` |
| `channels` | One declared detector stream | `channel_id`; its name is a label |
| `curves` | One curve in an injection/channel pair | Links to both IDs |

A reinjection gets its own `injection_id` and still points to the same
`sample_id`. The `.measures` column is a `measure_list`, with one
one-dimensional `measure_tbl` per curve. It can have a different number
of points, grid spacing, or direction from another curve. In version 1,
an injection has at most one curve per channel.

## Map an interleaved long table

This synthetic table has two samples, two detector channels, and three
injections. `inj-02` is a reinjection of sample `0007`. Rows from four
curves are interleaved; the curves have unequal grids, including a
descending axis. The literal ID `NA` is text. A blank signal is an
unknown measurement, and a blank unit is an unknown declaration.

``` r

long_data <- tibble::tribble(
  ~sample, ~injection, ~channel, ~curve, ~channel_label, ~axis,
  ~axis_units, ~signal, ~signal_units, ~coordinate, ~response,
  "0007", "inj-01", "uv", "uv-01", "UV β, flow cell",
  "wavelength", "nm", "absorbance", "AU", 250.0, 0.12,
  "0007", "inj-01", "ri", "ri-01", "RI detector",
  "retention time", "min", "response", "RIU", 5.0, 1.20,
  "0007", "inj-02", "uv", "uv-02", "UV β, flow cell",
  "wavelength", "nm", "absorbance", "AU", 250.2, 0.21,
  "NA", "inj-03", "ri", "ri-02", "RI detector",
  "retention time", "min", "response", NA_character_, 0.0, 0.08,
  "0007", "inj-01", "uv", "uv-01", "UV β, flow cell",
  "wavelength", "nm", "absorbance", "AU", 251.0, NA_real_,
  "0007", "inj-01", "ri", "ri-01", "RI detector",
  "retention time", "min", "response", "RIU", 3.0, 1.10,
  "0007", "inj-02", "uv", "uv-02", "UV β, flow cell",
  "wavelength", "nm", "absorbance", "AU", 251.6, 0.18,
  "NA", "inj-03", "ri", "ri-02", "RI detector",
  "retention time", "min", "response", NA_character_, 1.5, 0.10,
  "0007", "inj-01", "uv", "uv-01", "UV β, flow cell",
  "wavelength", "nm", "absorbance", "AU", 253.0, 0.14,
  "0007", "inj-01", "ri", "ri-01", "RI detector",
  "retention time", "min", "response", "RIU", 0.0, 1.00,
  "0007", "inj-02", "uv", "uv-02", "UV β, flow cell",
  "wavelength", "nm", "absorbance", "AU", 252.7, 0.19
)

columns <- c(
  sample_id = "sample",
  injection_id = "injection",
  channel_id = "channel",
  curve_id = "curve",
  location = "coordinate",
  value = "response",
  channel_name = "channel_label",
  axis_name = "axis",
  axis_unit = "axis_units",
  value_name = "signal",
  value_unit = "signal_units"
)
```

Use
[`measure_record_from_long()`](https://jameshwade.github.io/measure/dev/reference/measure_record_from_long.md)
when the table is already in R. The mapping names are canonical record
fields; the values are exact input column names. No identities or units
are guessed.

``` r

prepared_record <- measure_record_from_long(
  data = long_data,
  columns = columns,
  source_id = "prepared-export-01"
)

prepared_record$curves |>
  select(curve_id, injection_id, channel_id, axis_unit, value_unit)
#> # A tibble: 4 × 5
#>   curve_id injection_id channel_id axis_unit value_unit
#>   <chr>    <chr>        <chr>      <chr>     <chr>     
#> 1 uv-01    inj-01       uv         nm        AU        
#> 2 ri-01    inj-01       ri         min       RIU       
#> 3 uv-02    inj-02       uv         nm        AU        
#> 4 ri-02    inj-03       ri         min       NA
```

## Read a CSV or TSV source

[`read_measure_record_delim()`](https://jameshwade.github.io/measure/dev/reference/read_measure_record_delim.md)
reads one local long table. Choose the delimiter and supply a source ID
and column mapping. It retains text identifiers such as `0007` and `NA`,
parses numeric fields with a fixed decimal point, and rejects unmapped
columns unless `allow_extra_columns = TRUE` is set explicitly.

``` r

guide_dir <- tempfile("measure-record-guide-")
if (!dir.create(guide_dir)) {
  stop("Could not create the vignette's temporary directory.")
}
source_file <- file.path(guide_dir, "interleaved-curves.csv")

utils::write.table(
  long_data,
  file = source_file,
  sep = ",",
  row.names = FALSE,
  col.names = TRUE,
  quote = TRUE,
  qmethod = "double",
  na = "",
  fileEncoding = "UTF-8"
)

record <- read_measure_record_delim(
  file = source_file,
  columns = columns,
  source_id = "run-2026-11-11",
  delim = ","
)

stopifnot(
  identical(record$samples$sample_id, c("0007", "NA")),
  identical(record$injections$injection_id, c("inj-01", "inj-02", "inj-03")),
  identical(record$injections$sample_id, c("0007", "0007", "NA")),
  identical(record$curves$curve_id, c("uv-01", "ri-01", "uv-02", "ri-02")),
  identical(record$channels$channel_name[[1]], "UV β, flow cell"),
  identical(record$sources$source_name[[1]], basename(source_file)),
  grepl("^[0-9a-f]{64}$", record$sources$source_sha256[[1]]),
  is.na(record$curves$value_unit[[4]]),
  anyNA(record$curves$.measures[[1]]$value),
  is.na(prepared_record$sources$source_sha256[[1]])
)

record$sources
#> # A tibble: 1 × 3
#>   source_id      source_name            source_sha256                           
#>   <chr>          <chr>                  <chr>                                   
#> 1 run-2026-11-11 interleaved-curves.csv 2b62942cc7484f7a01ac9d3ad280e6fd47d3471…
```

The file reader records the input basename and a SHA-256 digest of the
exact source bytes it parsed. The ID remains the caller’s declaration.
The in-memory converter cannot hash original file bytes, so its source
digest is missing.

`.source_rows` records each point’s 1-based parsed-record ordinal. These
are logical CSV/TSV records, not physical text line numbers: a quoted
field can contain a newline. Because the curves are interleaved, their
references are not a single contiguous range.

``` r

record$channels
#> # A tibble: 2 × 2
#>   channel_id channel_name   
#>   <chr>      <chr>          
#> 1 uv         UV β, flow cell
#> 2 ri         RI detector

record$injections |>
  select(sample_id, injection_id)
#> # A tibble: 3 × 2
#>   sample_id injection_id
#>   <chr>     <chr>       
#> 1 0007      inj-01      
#> 2 0007      inj-02      
#> 3 NA        inj-03

curve_index <- record$curves |>
  mutate(n_points = vapply(.measures, nrow, integer(1))) |>
  select(curve_id, injection_id, channel_id, axis_unit, value_unit, n_points) |>
  left_join(record$injections, by = "injection_id") |>
  select(sample_id, injection_id, channel_id, curve_id, axis_unit, value_unit, n_points)

stopifnot(identical(curve_index$n_points, c(3L, 3L, 3L, 2L)))
curve_index
#> # A tibble: 4 × 7
#>   sample_id injection_id channel_id curve_id axis_unit value_unit n_points
#>   <chr>     <chr>        <chr>      <chr>    <chr>     <chr>         <int>
#> 1 0007      inj-01       uv         uv-01    nm        AU                3
#> 2 0007      inj-01       ri         ri-01    min       RIU               3
#> 3 0007      inj-02       uv         uv-02    nm        AU                3
#> 4 NA        inj-03       ri         ri-02    min       NA                2

source_rows_for <- function(x, id) {
  x$curves$.source_rows[[match(id, x$curves$curve_id)]]
}

stopifnot(
  identical(source_rows_for(record, "uv-01"), c(1L, 5L, 9L)),
  identical(source_rows_for(record, "ri-01"), c(2L, 6L, 10L)),
  identical(source_rows_for(record, "uv-02"), c(3L, 7L, 11L)),
  identical(source_rows_for(record, "ri-02"), c(4L, 8L))
)
```

Each panel below uses one curve’s declared axes and units. Points retain
the recorded coordinates, with parsed input row ordinals beside numeric
signals. The red baseline mark identifies a coordinate whose signal is
missing; it has no y value. No values are interpolated between points.

``` r

curve_plot_parts <- lapply(seq_len(nrow(record$curves)), function(i) {
  curve_row <- record$curves[i, , drop = FALSE]
  curve <- curve_row$.measures[[1L]]
  channel <- record$channels$channel_name[
    match(curve_row$channel_id, record$channels$channel_id)
  ]
  data.frame(
    panel = paste(
      channel,
      curve_row$injection_id,
      curve_row$curve_id,
      sep = " | "
    ),
    axis_name = curve_row$axis_name,
    axis_unit = curve_row$axis_unit,
    value_name = curve_row$value_name,
    value_unit = ifelse(
      is.na(curve_row$value_unit) | !nzchar(curve_row$value_unit),
      "unit unknown",
      curve_row$value_unit
    ),
    coordinate = curve$location,
    signal = curve$value,
    source_record = curve_row$.source_rows[[1L]],
    stringsAsFactors = FALSE
  )
})
curve_plot_data <- dplyr::bind_rows(curve_plot_parts) |>
  dplyr::mutate(
    panel = paste0(
      panel,
      "\n",
      axis_name,
      " (",
      axis_unit,
      ") / ",
      value_name,
      " (",
      value_unit,
      ")"
    )
  )
curve_observed <- dplyr::filter(curve_plot_data, !is.na(signal))
curve_missing <- dplyr::filter(curve_plot_data, is.na(signal))

ggplot2::ggplot(curve_observed, ggplot2::aes(x = coordinate, y = signal)) +
  ggplot2::geom_point(
    ggplot2::aes(colour = "Recorded signal"),
    size = 2.7
  ) +
  ggplot2::geom_text(
    ggplot2::aes(label = paste0("r", source_record)),
    vjust = -0.8,
    size = 2.8,
    show.legend = FALSE
  ) +
  ggplot2::geom_rug(
    data = curve_missing,
    ggplot2::aes(x = coordinate, colour = "Signal missing"),
    sides = "b",
    length = grid::unit(0.06, "npc"),
    inherit.aes = FALSE,
    linewidth = 0.9
  ) +
  ggplot2::facet_wrap(~panel, scales = "free", ncol = 2) +
  ggplot2::scale_colour_manual(
    name = "Observation",
    values = c(
      "Recorded signal" = "#176B87",
      "Signal missing" = "#B4493A"
    )
  ) +
  ggplot2::labs(
    x = "Coordinate (panel-specific axis and declared unit)",
    y = "Signal (panel-specific declared unit)"
  ) +
  ggplot2::scale_y_continuous(
    expand = ggplot2::expansion(mult = c(0.06, 0.28))
  ) +
  guide_plot_theme
```

![Faceted point chart with four panels. The two UV panels use wavelength
in nanometres on the x-axis and absorbance in AU on the y-axis; the two
RI panels use retention time in minutes and response, with RIU declared
for one curve and unknown for the other. The UV curve for inj-01 has
numeric points at 250 and 253 nm and a missing signal at 251 nm, shown
as a red rug on the x-axis. The inj-02 UV curve has points at 250.2,
251.6, and 252.7 nm. The two RI curves have separate retention-time
grids. Point labels give source record ordinals, and no line joins or
interpolates
observations.](analytical-records_files/figure-html/curve-grid-plot-1.png)

Recorded points for the four curves, separated by injection and channel.
Each panel has its own coordinate and signal scales; point labels
identify parsed CSV records. The rug marks the missing UV signal at 251
nm without assigning it a signal value.

`axis_unit` and `value_unit` are declarations only. For example, `nm`,
`min`, and `RIU` are retained as supplied; a missing unit stays missing.
The record does not convert units or treat an unknown unit as
dimensionless. Likewise, `NA_real_` means an unknown signal observation,
not zero, censoring, saturation, or a detection limit.

## Exchange an infrared spectrum with another lab

A JCAMP-DX file can contain both numeric scale factors and free-text
information about who collected and owns the spectrum. Inspect the
declarations before assigning the spectrum to a sample. The installed
example has two simulated absorption bands, a descending wavenumber
axis, and one missing reading.

``` r

ir_file <- system.file("extdata", "ir-film.jdx", package = "measure")
headers <- measure_jcamp_headers(ir_file)
headers[headers$label %in% c("TITLE", "ORIGIN", "OWNER", "XUNITS", "YUNITS"), ]
#> # A tibble: 5 × 2
#>   label  value                  
#>   <chr>  <chr>                  
#> 1 TITLE  Simulated film spectrum
#> 2 ORIGIN measure examples       
#> 3 OWNER  measure contributors   
#> 4 XUNITS 1/CM                   
#> 5 YUNITS ABSORBANCE
ir <- measure_read_jcamp(
  ir_file, sample_id = "film", injection_id = "scan-01", channel_id = "ir",
  curve_id = "film-ir", source_id = "file-01"
)
spectrum <- ir$curves$.measures[[1]]
spectrum[which.max(spectrum$value), ]
#> # A measure_tbl: 1 x 2
#>   location value
#>      <dbl> <dbl>
#> 1     1736 0.455
```

The integer ordinates in this file carry a scale factor of 0.0001. The
plot uses the decoded absorbance and retains the missing reading at its
original coordinate.

``` r

ggplot2::autoplot(spectrum) +
  ggplot2::scale_x_reverse() +
  ggplot2::labs(title = "Simulated film spectrum", x = "Wavenumber (1/cm)", y = "Absorbance")
```

![Two simulated absorption bands at roughly 1736 and 1716 inverse
centimeters on a descending axis, with a gap at
1670.](analytical-records_files/figure-html/infrared-film-1.png)

To send the selected spectrum to a colleague, write explicit coordinate
pairs. This representation also works for irregular grids. Supply the
original attribution when sharing the same measurement. Keep the
acquisition file with the digest in `ir$sources` for its full instrument
and sample description.

``` r

field <- function(label) headers$value[headers$label == label]
export <- file.path(guide_dir, "film-spectrum.jdx")
measure_write_jcamp(ir, export, "film-ir", field("TITLE"), field("ORIGIN"), field("OWNER"))
received <- measure_read_jcamp(export, "film", "scan-01", "ir", "film-ir", "exchange-01")
stopifnot(identical(received$curves$.measures, ir$curves$.measures))
```

When exchanging missing values, check how the receiving software treats
`?`. For an explicit pair such as `1670,?`, measure keeps the coordinate
1670 and a missing absorbance. In our interoperability test, readJDX
0.6.4 reported both entries in that pair as missing.

Some spectrometers use compressed ordinates (SQZ, DIF, or DUP). The
[readJDX format
guide](https://bryanhanson.github.io/readJDX/articles/readJDX.html)
lists an R reader for those encodings. For a file in the plain-number
profile,
[`measure_read_jcamp()`](https://jameshwade.github.io/measure/dev/reference/measure_read_jcamp.md)
checks each line’s coordinate against the declared grid before creating
the record. The original file digest remains available even when a
second export uses a different text layout.

## Write and read the native bundle

[`write_measure_record()`](https://jameshwade.github.io/measure/dev/reference/record-bundle.md)
writes a new directory in the fixed version 1 bundle format. It is
distinct from reading or writing one delimited long table. The bundle
contains a manifest and fixed CSV or TSV tables for sources, samples,
injections, channels, curves, and points. The source file itself is not
embedded.

``` r

bundle_dir <- file.path(guide_dir, "record-bundle")
write_measure_record(record, path = bundle_dir, delim = ",")
restored <- read_measure_record(bundle_dir, max_bytes = 10 * 1024^2)

stopifnot(identical(restored, record))

list.files(bundle_dir)
#> [1] "channels.csv"   "curves.csv"     "injections.csv" "manifest.dcf"  
#> [5] "points.csv"     "samples.csv"    "sources.csv"
```

The full-object check confirms exact roundtrip of values and missing
positions, axes, IDs, units, source declarations, and logical row
references. The bundle reader checks the fixed schema version and member
digests; its default `max_bytes` is 100 MiB for the total bundle bytes
read. The delimited-file reader has the same default for its one input
file. Both readers enforce the limit while reading.

## Use the curves in a recipe

The curves already contain `measure_list` payloads, so a recipe can use
a channel-consistent selection directly. This example retains the two UV
injections as separate rows and applies an existing sample-wise
normalization step without a long-to-wide conversion.

``` r

uv_curves <- record$curves |>
  filter(channel_id == "uv")

uv_sample_ids <- record$injections$sample_id[
  match(uv_curves$injection_id, record$injections$injection_id)
]

recipe_data <- tibble::tibble(
  sample_id = uv_sample_ids,
  injection_id = uv_curves$injection_id,
  .measures = uv_curves$.measures
)
record_before_recipe <- record
original_locations <- lapply(
  recipe_data$.measures,
  function(curve) curve$location
)
original_missing <- lapply(
  recipe_data$.measures,
  function(curve) is.na(curve$value)
)

record_recipe <- recipes::recipe(~ ., data = recipe_data) |>
  recipes::update_role(sample_id, injection_id, new_role = "id") |>
  step_measure_normalize_vector() |>
  recipes::prep()

processed_curves <- recipes::bake(record_recipe, new_data = NULL)
processed_curves
#> # A tibble: 2 × 3
#>   sample_id injection_id .measures
#>   <chr>     <chr>           <meas>
#> 1 0007      inj-01         [3 × 2]
#> 2 0007      inj-02         [3 × 2]

processed_locations <- lapply(
  processed_curves$.measures,
  function(curve) curve$location
)
processed_missing <- lapply(
  processed_curves$.measures,
  function(curve) is.na(curve$value)
)
normalized_norms <- vapply(
  processed_curves$.measures,
  function(curve) sqrt(sum(curve$value^2, na.rm = TRUE)),
  numeric(1)
)

stopifnot(
  identical(processed_locations, original_locations),
  identical(processed_missing, original_missing),
  all(is.finite(normalized_norms)),
  all(abs(normalized_norms - 1) < 1e-12),
  identical(record, record_before_recipe)
)
```

Keep the input record as the acquisition record. A recipe step returns
derived curve data; arbitrary recipe transformations do not promise to
retain the record’s units, source hashes, or source-row references.

## Annotate records with published vocabularies

Record columns such as `axis_name` and `axis_unit` preserve caller text
verbatim. When records need to be indexed or compared across labs and
techniques, attach optional, explicitly declared vocabulary annotations
with
[`measure_annotate()`](https://jameshwade.github.io/measure/dev/reference/measure_annotate.md).
Nothing is inferred: every term records its vocabulary, identifier,
checked release version, and declarer (`declared_by`).

Core `measure` ships eight registered vocabularies
([`measure_vocabularies()`](https://jameshwade.github.io/measure/dev/reference/measure_vocabularies.md)):
`chmo`, `qudt`, `ucum`, `afo`, `prov`, and `local` (owned by core for
technique-neutral terms), plus `psi-ms` and `nmrcv` (owned by technique
packs). When no published term matches a laboratory convention exactly,
prefer an explicit `local:<slug>` term over a near match. Annotations
are written to a dedicated sidecar (`annotations.csv`/`.tsv` +
`annotations-manifest.dcf`) so unannotated bundles stay byte-identical
and existing v1 readers continue to work. See
`inst/specs/measure-vocabularies-v1.md` for the full five-point design
specification.

| Record element | Annotatable `target_type` | `element` | Checked vocabulary & release | Example term |
|:---|:---|:---|:---|:---|
| Technique | `record`, `injection`, `channel` | `technique` | `chmo` (`2024-06-01`) | `CHMO:0000630` (FTIR spectroscopy) |
| Axis quantity | `curve`, `axis` | `axis_quantity_kind`, `quantity_kind` | `qudt` (`2.1.40`) | `quantitykind:Wavenumber` |
| Axis unit | `curve`, `axis` | `axis_unit`, `unit` | `ucum` (`2.1`), `qudt` (`2.1.40`) | `cm-1`, `unit:PER-CentiM` |
| Signal quantity | `curve`, `value`, `result` | `value_quantity_kind`, `quantity_kind` | `qudt` (`2.1.40`), `local` (`local`) | `quantitykind:Transmittance`, `local:endpoint-baseline-band-area` |
| Signal unit | `curve`, `value`, `result` | `value_unit`, `unit` | `ucum` (`2.1`) | `1`, `cm-1` |
| Sample role | `sample` | `sample_role` | `afo` (`2024-09`) | `AFR_0001119` (sample role) |
| MS scan metadata | `scan`, `stream` | `scan_property` | `psi-ms` (`4.1.150`) | `MS:1000127` (centroid spectrum) |
| Processing step | `processing`, `result` | `processing_step` | `prov` (`2013-04-30`) | `prov:Activity` |

The example below annotates the measured FTIR spectrum (`SBO.jdx`),
writes the annotated record to a native bundle, reads it back, and
verifies that every declared term survives the round trip unchanged.

``` r

sbo_path <- system.file("extdata", "SBO.jdx", package = "measure", mustWork = TRUE)
sbo_record <- measure_read_jcamp(
  sbo_path,
  sample_id = "sbo-original",
  injection_id = "ftir-2016-11-22",
  channel_id = "ir",
  curve_id = "sbo-ftir",
  source_id = "SBO.jdx"
)

sbo_annotated <- sbo_record |>
  measure_annotate(
    target_type = "record",
    element = "technique",
    term = measure_term(
      "chmo",
      "CHMO:0000630",
      vocabulary_version = "2024-06-01",
      label = "Fourier transform infrared spectroscopy"
    ),
    declared_by = "analyst"
  ) |>
  measure_annotate(
    target_type = "curve",
    target_id = "sbo-ftir",
    element = "axis_quantity_kind",
    term = measure_term(
      "qudt",
      "quantitykind:Wavenumber",
      vocabulary_version = "2.1.40",
      label = "Wavenumber"
    ),
    declared_by = "analyst"
  ) |>
  measure_annotate(
    target_type = "curve",
    target_id = "sbo-ftir",
    element = "axis_unit",
    term = measure_term(
      "ucum",
      "cm-1",
      vocabulary_version = "2.1",
      label = "reciprocal centimeter"
    ),
    declared_by = "analyst"
  ) |>
  measure_annotate(
    target_type = "curve",
    target_id = "sbo-ftir",
    element = "value_quantity_kind",
    term = measure_term(
      "qudt",
      "quantitykind:Transmittance",
      vocabulary_version = "2.1.40",
      label = "Transmittance"
    ),
    declared_by = "analyst"
  ) |>
  measure_annotate(
    target_type = "curve",
    target_id = "sbo-ftir",
    element = "value_unit",
    term = measure_term("ucum", "1", vocabulary_version = "2.1", label = "unity"),
    declared_by = "analyst"
  )

sbo_bundle <- file.path(guide_dir, "sbo-annotated-bundle")
write_measure_record(sbo_annotated, path = sbo_bundle, delim = ",")
sbo_restored <- read_measure_record(sbo_bundle)

stopifnot(
  identical(sbo_restored, sbo_annotated),
  identical(measure_annotations(sbo_restored), measure_annotations(sbo_annotated))
)
measure_annotations(sbo_restored)[, c("target_type", "element", "vocabulary", "term_id")]
#> <measure_annotations [5 terms]>
#> # A tibble: 5 × 4
#>   target_type element             vocabulary term_id                   
#>   <chr>       <chr>               <chr>      <chr>                     
#> 1 record      technique           chmo       CHMO:0000630              
#> 2 curve       axis_quantity_kind  qudt       quantitykind:Wavenumber   
#> 3 curve       axis_unit           ucum       cm-1                      
#> 4 curve       value_quantity_kind qudt       quantitykind:Transmittance
#> 5 curve       value_unit          ucum       1
```

## Scope and limits

This interchange format covers scalar, one-dimensional curves. It does
not represent full multidimensional measurements such as a DAD surface
or an MS spectrum at every chromatographic point. It also does not
encode uncertainty, censoring, saturation, or missingness reasons. Use
the existing n-dimensional classes for nD payloads and retain additional
scientific semantics separately until they have a defined schema.

The CSV and TSV files are machine-interchange text, not spreadsheet-safe
exports; spreadsheet software may interpret formula-like text. A SHA-256
value can help identify accidental byte changes, but it is not
authentication or proof of scientific provenance. The bundle uses a
fixed schema version, rejects unsupported versions, and reads only its
fixed member names.
