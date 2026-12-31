# Choose the reader for a JCAMP-DX or vendor file

JCAMP-DX text and Agilent OpenLab runs share the `.dx` extension.
`measure_file_format()` tells them apart, so that other tools can pick
the same reader as
[`measure_read_folder()`](https://jameshwade.github.io/measure/dev/reference/measure_read_folder.md).

## Usage

``` r
measure_file_format(path)
```

## Arguments

- path:

  Path of a file, or of a vendor folder such as `run-01.D`.

## Value

One string:

- `"jcamp"`: read it with
  [`measure_read_jcamp()`](https://jameshwade.github.io/measure/dev/reference/measure_read_jcamp.md).

- `"vendor"`: read it with
  [`measure_read_chromatogram()`](https://jameshwade.github.io/measure/dev/reference/measure_read_chromatogram.md).

- `NA`: the extension belongs to neither, as for `.csv` and `.mzML`.

## Details

Only a `.dx` file is opened. An Agilent run is a ZIP archive and
JCAMP-DX is plain text. A `.dx` file that is empty or holds other binary
data is an error. Every other answer comes from the extension alone. The
function does not check that the rest of the file is valid or that
chromConverter is installed. The reader reports those problems.

## See also

[`measure_read_folder()`](https://jameshwade.github.io/measure/dev/reference/measure_read_folder.md)

## Examples

``` r
spectrum <- system.file("extdata", "ir-film.jdx", package = "measure")
measure_file_format(spectrum)
#> [1] "jcamp"

# The same text under the extension that Agilent also uses
renamed <- tempfile(fileext = ".dx")
file.copy(spectrum, renamed)
#> [1] TRUE
measure_file_format(renamed)
#> [1] "jcamp"
```
