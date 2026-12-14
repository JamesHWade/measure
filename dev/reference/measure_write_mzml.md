# Write a centroid MS1 stream to mzML

Export one explicitly selected stream as an unindexed mzML 1.1.0 file.
The optional xml2 package is required. Use
[`write_measure_acquisition()`](https://jameshwade.github.io/measure/dev/reference/measure-acquisition-bundle.md)
to retain the full acquisition alongside this exchange file.

## Usage

``` r
measure_write_mzml(x, path, stream_id, max_bytes = 64 * 1024^2, schema = NULL)
```

## Arguments

- x:

  A
  [`measure_acquisition()`](https://jameshwade.github.io/measure/dev/reference/measure_acquisition.md).

- path:

  Local path for a new file in an existing directory. Publication
  requires a filesystem supporting hard links. Existing files are never
  replaced.

- stream_id:

  One exact MS stream identifier.

- max_bytes:

  Maximum size of the encoded file in bytes. Defaults to 64 MiB. This
  in-memory writer also limits the stream to ten million centroids.
  Allow additional memory for XML and Base64 encoding.

- schema:

  Optional local path to the same pinned mzML 1.1.0 XSD used by
  [`measure_read_mzml()`](https://jameshwade.github.io/measure/dev/reference/measure_read_mzml.md).
  Supply it to check the encoded document against the schema before
  publication. No schema is downloaded.

## Value

The supplied `path`, invisibly.

## Details

The stream must declare seconds (`"s"`) or minutes (`"min"`), m/z
(`"m/z"`) and intensity in `"counts"`. Every scan must be acquired
centroid MS1 with one common polarity and a finite nonnegative start
time. Scan indices must run from one without gaps. Spectrum IDs must
already have mzML key-value form such as `scan=11`. Spectra follow scan
index order. Within spectra, finite positive m/z and finite nonnegative
counts retain point order, duplicates and empty arrays. Both arrays are
written as uncompressed little-endian 64-bit floats.

Missing scans, missing values and known point saturation flags are
rejected. The sample name is the sample ID. Run user parameters record
injection, channel and stream IDs, plus the source ID and SHA-256 when
known. Spectrum IDs come from `scan_id`. Source scan IDs, when known,
are user parameters. The export records the measure version and
conversion step. It omits other streams, curves, annotations, source row
numbers, parser declarations and instrument settings. The instrument
entry is generic.

On reimport, supply experimental IDs explicitly. The new source digest
and point ordinals refer to the exported file. User parameters are for
external inspection and are not restored by
[`measure_read_mzml()`](https://jameshwade.github.io/measure/dev/reference/measure_read_mzml.md).

## Examples

``` r
input <- system.file("extdata", "centroid-ms1.mzML", package = "measure")
run <- measure_read_mzml(input, "mix", "inj-1", "ms", "ms1", "original")
output <- tempfile(fileext = ".mzML")
measure_write_mzml(run, output, "ms1")
copy <- measure_read_mzml(output, "mix", "inj-1", "ms", "ms1", "exchange")
identical(run$scans$.measures, copy$scans$.measures)
#> [1] TRUE
unlink(output)
```
