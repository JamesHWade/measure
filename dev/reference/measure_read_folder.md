# Read every run in a folder

`measure_read_folder()` reads each run with one reader and combines them
into a single
[`measure_record()`](https://jameshwade.github.io/measure/dev/reference/measure_record.md),
with one injection per file. Files that cannot be read do not stop the
others. They are listed in a warning and in
[`measure_import_problems()`](https://jameshwade.github.io/measure/dev/reference/measure_import_problems.md).

## Usage

``` r
measure_read_folder(
  path,
  reader = NULL,
  pattern = NULL,
  recursive = FALSE,
  on_error = c("warn", "stop")
)
```

## Arguments

- path:

  Path of the folder.

- reader:

  Function that takes a path and returns a
  [`measure_record()`](https://jameshwade.github.io/measure/dev/reference/measure_record.md)
  with one injection.

- pattern:

  Optional regular expression for the file names to read. The default
  reads files with an extension that the default reader knows, or every
  file when you supply `reader`.

- recursive:

  Whether to look in subfolders.

- on_error:

  `"warn"` to continue past unreadable files, or `"stop"`.

## Value

A
[`measure_record()`](https://jameshwade.github.io/measure/dev/reference/measure_record.md).

## Details

The default reader handles JCAMP-DX files and the vendor formats covered
by
[`measure_read_chromatogram()`](https://jameshwade.github.io/measure/dev/reference/measure_read_chromatogram.md).
[`measure_file_format()`](https://jameshwade.github.io/measure/dev/reference/measure_file_format.md)
chooses between them. Text exports need a column mapping, so pass a
reader for them, as in the example.

Vendor folders such as `run-01.D` count as one run. With
`recursive = TRUE` the relative path becomes part of each ID, so runs
that share a file name in different subfolders stay apart.

All runs must agree on what a channel ID means. If `dad1A` is 254 nm in
one run and 280 nm in another, reading stops.

## See also

[`measure_record_table()`](https://jameshwade.github.io/measure/dev/reference/measure_record_table.md)
to use the result in a recipe.

## Examples

``` r
folder <- tempfile("runs-")
dir.create(folder)
for (run in c("ps-100k", "ps-20k")) {
  writeLines(
    c("time,ri", "10,0.1", "11,0.9", "12,0.2"),
    file.path(folder, paste0(run, ".csv"))
  )
}
runs <- measure_read_folder(folder, reader = function(path) {
  measure_read_delim(path, location = "time", value = c(ri = "ri"))
})
measure_record_table(runs)
#> # A tibble: 2 × 3
#>   injection_id sample_id      ri
#>   <chr>        <chr>      <meas>
#> 1 ps-100k      ps-100k   [3 × 2]
#> 2 ps-20k       ps-20k    [3 × 2]
```
