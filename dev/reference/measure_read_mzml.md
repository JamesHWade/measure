# Import a centroid MS1 run from mzML

Read a single, unindexed mzML 1.1.0 run from a trusted local file.
Supply the experimental identifiers explicitly. Requires the optional
package xml2. Use
[`measure_ms_trace()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_trace.md)
to calculate TIC and XIC values from the centroids or
[`measure_ms_targets()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_targets.md)
to examine candidate ions.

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
  schema = NULL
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
  reader also limits the run to ten million declared centroids. Neither
  limit bounds the memory needed for decompression.

- schema:

  Optional local path to the unmodified [HUPO-PSI mzML 1.1.0
  schema](https://raw.githubusercontent.com/HUPO-PSI/mzML/47c499dad822c63e86c0c2d030ccfffa9f6c28f5/schema/schema_1.1/mzML1.1.0.xsd).
  The SHA-256 of this file is checked before parsing. With `NULL` (the
  default), only the reader's centroid MS1 profile is checked.

## Value

A
[`measure_acquisition()`](https://jameshwade.github.io/measure/dev/reference/measure_acquisition.md)
with the SHA-256 of the input bytes and a
[`measure_parser()`](https://jameshwade.github.io/measure/dev/reference/measure_parser.md)
declaration. Both scan identifiers retain the spectrum ID verbatim. The
zero-based spectrum index becomes a one-based scan index. Source rows
count centroids from one across spectra in file order. They do not refer
to XML lines. Saturation stays unknown. Keep the source file for
instrument settings and processing history.

## Details

Each spectrum must declare centroid MS1, polarity, one scan start time
(seconds or minutes) and exactly two arrays (m/z and counts). The stream
must use one polarity and time unit. Arrays use little-endian 32- or
64-bit floating point, with zlib or no compression. CV terms must appear
directly on their elements. Indexed files, profile data, mixed modes,
chromatogram lists, parameter group references, precursor and product
lists and other binary encodings are outside this profile. The reader
checks this subset even when XML Schema validation succeeds. The schema
checks document structure and references. It does not establish that
controlled vocabulary terms or numerical observations are correct. The
reader never downloads a schema or follows a document's schema URL.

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
