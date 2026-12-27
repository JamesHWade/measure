# Read a chromatogram from a vendor file

`measure_read_chromatogram()` reads Agilent, Waters, Shimadzu, Thermo
Chromeleon, Varian, ANDI and Allotrope chromatograms with the
chromConverter package and returns a
[`measure_record()`](https://jameshwade.github.io/measure/dev/reference/measure_record.md).
A file with several detectors gives one channel for each.

## Usage

``` r
measure_read_chromatogram(
  path,
  format = NULL,
  wavelength = NULL,
  sample_id = NULL,
  injection_id = sample_id,
  use_sample_name = FALSE
)
```

## Arguments

- path:

  Path of a file, or of a vendor folder such as `run-01.D`.

- format:

  chromConverter format name, or `NULL` to detect it. See the
  `format_in` argument of
  [`chromConverter::read_chroms()`](https://ethanbass.github.io/chromConverter/reference/read_chroms.html).

- wavelength:

  Wavelengths in nm to extract from diode-array data. The nearest
  recorded wavelength is used and must lie within 2 nm.

- sample_id, injection_id:

  Identifiers. Both default to the file name without its extension.

- use_sample_name:

  Whether to use the sample name stored in the file as the `sample_id`.
  Repeat injections, or detectors exported to separate files, then share
  one sample. Leave it off if different samples can carry the same name.

## Value

A
[`measure_record()`](https://jameshwade.github.io/measure/dev/reference/measure_record.md)
with one injection and one curve per channel.

## Details

Channel IDs are the detector or channel names in the file. A wavelength
taken from diode-array data is added to the name, as in `dad_uv280`.
Units are those that chromConverter reports, with `"Minutes"` and
`"Seconds"` written as `"min"` and `"s"`. A unit that is not in the file
stays missing.

The function reads two-dimensional traces only: a signal against time.
Mass spectra are left out and reported; read them with
[`measure_read_mzml()`](https://jameshwade.github.io/measure/dev/reference/measure_read_mzml.md).
A diode-array file needs `wavelength`.

Conversion and source hashes use the same temporary copy of the file or
run directory. Allow enough temporary space for one run. Complete the
export before reading it. Run directories must contain ordinary files
and folders only.

chromConverter interprets the vendor formats. Compare a few files with
the vendor software before you rely on a new format.

## See also

[`measure_read_folder()`](https://jameshwade.github.io/measure/dev/reference/measure_read_folder.md),
[`measure_read_delim()`](https://jameshwade.github.io/measure/dev/reference/measure_read_delim.md)

## Examples

``` r
run <- system.file(
  "extdata/benzoxazinoid_standards/BENZOS_250PPM.D",
  package = "chromConverter"
)
if (nzchar(run)) {
  record <- measure_read_chromatogram(run)
  record$channels
}
#> # A tibble: 5 × 2
#>   channel_id channel_name
#>   <chr>      <chr>       
#> 1 dad1A      DAD 254 nm  
#> 2 dad1B      DAD 230 nm  
#> 3 dad1C      DAD 320 nm  
#> 4 dad1D      DAD 360 nm  
#> 5 dad1E      DAD 210 nm  
```
