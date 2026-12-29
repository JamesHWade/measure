# Import an MS run from mzML

Read an unindexed or indexed mzML 1.1.0 run from a trusted local file.
Supply the experimental identifiers explicitly. Requires the optional
package xml2. Use
[`measure_ms_trace()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_trace.md)
to calculate centroid TIC and XIC values,
[`measure_ms_targets()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_targets.md)
to examine candidate MS1 ions, and
[`measure_get_ms_metadata()`](https://jameshwade.github.io/measure/dev/reference/measure_get_ms_metadata.md)
to inspect extracted instrument context and MS/MS precursor metadata.

## Usage

``` r
measure_read_mzml(
  path,
  sample_id,
  injection_id,
  channel_id,
  stream_id,
  source_id,
  max_bytes = 64 * 1024^2,
  schema = NULL,
  profile = c("general", "centroid_ms1")
)
```

## Arguments

- path:

  Path to an uncompressed local mzML file.

- sample_id, injection_id, channel_id, stream_id, source_id:

  Single nonblank character identifiers for the sample, injection,
  detector, stream and file.

- max_bytes:

  Maximum input file size in bytes. Defaults to 64 MiB. This in-memory
  reader also limits the run to ten million declared points. Neither
  limit bounds the memory needed for decompression.

- schema:

  Optional local path to the unmodified [HUPO-PSI mzML 1.1.0
  schema](https://raw.githubusercontent.com/HUPO-PSI/mzML/47c499dad822c63e86c0c2d030ccfffa9f6c28f5/schema/schema_1.1/mzML1.1.0.xsd).
  The SHA-256 of this file is checked before parsing. For
  `<indexedmzML>` inputs, the inner `<mzML>` element is validated
  against this schema. With `NULL` (the default), only the reader's mzML
  1.1.0 profile checks are applied.

- profile:

  Validation profile to enforce:

  - `"general"` (default): accepts unindexed `<mzML>` and
    `<indexedmzML>` version 1.1.0, resolves
    `<referenceableParamGroupRef>`, preserves mixed polarities, MS1 and
    MSn spectra (`ms_level >= 1`), centroid/profile/ unknown spectrum
    representations, `<precursorList>` metadata, and non-generic
    `<instrumentConfiguration>` metadata. Any `<chromatogramList>`
    alongside a non-empty `<spectrumList>` is omitted and recorded in
    the parser declaration.

  - `"centroid_ms1"`: restricts import to unindexed mzML 1.1.0
    containing only acquired centroid MS1 spectra in one polarity with
    counts intensity units and no `<referenceableParamGroupRef>`,
    `<chromatogramList>`, or `<precursorList>`.

## Value

A
[`measure_acquisition()`](https://jameshwade.github.io/measure/dev/reference/measure_acquisition.md)
with the SHA-256 of the input bytes, a
[`measure_parser()`](https://jameshwade.github.io/measure/dev/reference/measure_parser.md)
declaration, and (when non-empty instrument context or precursor
metadata is present) attached
[`measure_ms_metadata()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_metadata.md).
Both scan identifiers retain the spectrum ID verbatim. The zero-based
spectrum index becomes a one-based scan index. Source rows count points
from one across spectra in file order. They do not refer to XML lines.
Saturation stays unknown. Keep the source file for full instrument
settings and processing history.

## Details

Each spectrum must declare a valid MS level (`>= 1`), one scan start
time (seconds or minutes, consistent across the run), and exactly two
binary arrays (m/z and intensity). Arrays support little-endian 32- or
64-bit floating point and 32-bit signed integers, with zlib or no
compression. Numpress compression, `<productList>`, chromatogram-only
MRM/SRM files without spectra, and `mzXML` are outside this profile (use
an optional external adapter such as Bioconductor `Spectra`/`mzR` in
`measure.ms`).

Profile spectra and spectra without a declared centroid/profile CV term
are retained as raw coordinates;
[`measure_ms_trace()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_trace.md)
refuses centroid summation on them. Broadband MS/MS spectra that encode
`selected ion m/z` as `0` retain `NA_real_` in
`precursors$selected_ion_mz` and record that handling in the parser
declaration.

The schema checks document structure and references. It does not
establish that controlled vocabulary terms or numerical observations are
correct. The reader never downloads a schema or follows a document's
schema URL.

## References

[HUPO PSI mass spectrometry standards](https://www.psidev.info/mzML)

## Examples

``` r
path <- system.file("extdata", "centroid-ms1.mzML", package = "measure")
run <- measure_read_mzml(path, "mix", "inj-1", "ms", "ms1", "file-1")
measure_ms_trace(run, "ms1", "positive", 1L, c(99.99, 100.01))
#> # A tibble: 5 × 9
#>   scan_id scan_index source_scan_id retention_time value status  selected_points
#>   <chr>        <int> <chr>                   <dbl> <dbl> <chr>             <int>
#> 1 scan=11          1 scan=11                     0     0 empty_…               0
#> 2 scan=12          2 scan=12                     1     4 calcul…               1
#> 3 scan=13          3 scan=13                     2    10 calcul…               2
#> 4 scan=14          4 scan=14                     4     2 calcul…               1
#> 5 scan=15          5 scan=15                     5     0 empty_…               0
#> # ℹ 2 more variables: saturation_unknown <lgl>, .point_indices <list>
```
