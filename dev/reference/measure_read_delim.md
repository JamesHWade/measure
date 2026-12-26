# Read chromatograms or spectra from a delimited text export

`measure_read_delim()` reads the text files that instrument software
exports: a preamble of settings, an optional header and unit row, then
columns of numbers. You name the elution or wavelength column and the
signal columns.

## Usage

``` r
measure_read_delim(
  path,
  location = 1L,
  value = 2L,
  sample_id = NULL,
  injection_id = sample_id,
  axis_name = NULL,
  axis_unit = NULL,
  value_unit = NULL,
  delim = NULL,
  decimal = ".",
  max_bytes = 64 * 1024^2
)
```

## Arguments

- path:

  Path of the file.

- location:

  Name or position of the column with elution times, volumes,
  wavelengths, or another axis.

- value:

  Names or positions of one or more signal columns. The names of this
  vector become channel IDs, as in `c(ri = "RI (mV)", uv = "UV 254")`.

- sample_id, injection_id:

  Identifiers. Both default to the file name without its extension.

- axis_name, axis_unit:

  Declared name and unit of the axis.

- value_unit:

  Declared signal units: one for all channels, or a vector named by
  channel ID.

- delim:

  Field delimiter, or `NULL` to find it.

- decimal:

  Decimal mark, `"."` or `","`.

- max_bytes:

  Largest file to read.

## Value

A
[`measure_record()`](https://jameshwade.github.io/measure/dev/reference/measure_record.md)
with one injection and one curve per channel.

## Details

The delimiter is found from the data unless you set `delim`. UTF-8,
UTF-16 with a byte-order mark, and Latin-1 files are accepted, with any
line ending. With column names, reading starts below the first line that
contains all of them. Up to three lines without numbers may follow, such
as a row of units. With column positions, it starts at the first line
that has a number in every position, or above it where only the signal
is blank. Reading stops at the first line without numbers after the
data.

Nothing is guessed about meaning. Units are stored only when you declare
them, and a cell that is neither blank nor a number is an error.

## See also

[`measure_read_folder()`](https://jameshwade.github.io/measure/dev/reference/measure_read_folder.md)
for many files,
[`measure_record_table()`](https://jameshwade.github.io/measure/dev/reference/measure_record_table.md)
to use the result in a recipe, and
[`read_measure_record_delim()`](https://jameshwade.github.io/measure/dev/reference/read_measure_record_delim.md)
for one long table that holds many curves.

## Examples

``` r
# Write a small export. The two detector signals are simulated.
volume <- seq(8, 16, by = 0.05)
ri <- 40 * exp(-0.5 * ((volume - 12) / 0.6)^2) + 2
uv <- 25 * exp(-0.5 * ((volume - 11.9) / 0.6)^2) + 0.5
path <- tempfile(fileext = ".txt")
writeLines(c(
  "Sample:\tPS 100k",
  "Flow:\t1.0 mL/min",
  "Volume\tRI\tUV",
  "mL\tmV\tmAU",
  sprintf("%.2f\t%.3f\t%.3f", volume, ri, uv)
), path)

record <- measure_read_delim(
  path,
  location = "Volume",
  value = c(ri = "RI", uv = "UV"),
  axis_unit = "mL",
  value_unit = c(ri = "mV", uv = "mAU")
)
measure_record_table(record)
#> # A tibble: 1 × 4
#>   injection_id     sample_id               ri        uv
#>   <chr>            <chr>               <meas>    <meas>
#> 1 file194d48bfcf99 file194d48bfcf99 [161 × 2] [161 × 2]

# Check the import by eye: both peaks should sit near 12 mL, and the lines
# should start and end at the volumes in the file.
curves <- record$curves$.measures
plot(
  curves[[1]]$location, curves[[1]]$value,
  type = "l",
  xlab = "Elution volume (mL)",
  ylab = "Signal (RI in mV, UV in mAU)",
  main = "Simulated SEC export, as imported"
)
lines(curves[[2]]$location, curves[[2]]$value, lty = 2)
legend("topright", c("RI", "UV"), lty = 1:2, bty = "n")
```
