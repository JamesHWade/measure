# Save and read the evidence behind a DAD result

`write_measure_dad_evidence()` saves a DAD result as a directory of CSV
and JSON files. People and other programs can open them, and
`read_measure_dad_evidence()` restores the same object.

## Usage

``` r
write_measure_dad_evidence(x, path)

read_measure_dad_evidence(path)
```

## Arguments

- x:

  A result of
  [`measure_dad_prepare()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_prepare.md),
  [`measure_dad_peaks()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_peaks.md),
  [`measure_dad_deconvolve()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_deconvolve.md),
  [`measure_dad_process()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_process.md)
  or
  [`measure_dad_batch()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_process.md).

- path:

  Directory to create. It must not exist, or must be empty.

## Value

`write_measure_dad_evidence()` returns `path` invisibly.
`read_measure_dad_evidence()` returns the saved object. The errors kept
in a batch come back as plain errors with the same message.

## Files

- `manifest.json` names the format and its version, and holds the
  SHA-256 digest of every other file.

- `state.json` holds the object. Each number is text with 17 significant
  digits, so it reads back exactly.

- `arrays/` holds the large numeric matrices, one CSV each, without
  headers.

- For one decomposition, `components.csv`, `candidates.csv`,
  `conditions.csv`, `operations.csv`, `profiles.csv`, `spectra.csv` and
  `descriptors.csv` are copies for other software. For a run or batch
  there are `components.csv` and `windows.csv`. They are not read back.

Reading checks every digest and stops if a file is missing, added or
changed. The digests catch accidents. They are not a signature, because
somebody who edits a file can also edit the manifest.

## See also

Other dad-analysis:
[`autoplot.measure_dad_deconvolution()`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_dad_deconvolution.md),
[`autoplot.measure_dad_peaks()`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_dad_peaks.md),
[`autoplot.measure_dad_run()`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_dad_run.md),
[`autoplot.measure_dad_signal()`](https://jameshwade.github.io/measure/dev/reference/autoplot.measure_dad_signal.md),
[`measure_dad_candidate()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_candidate.md),
[`measure_dad_deconvolve()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_deconvolve.md),
[`measure_dad_engines()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_engines.md),
[`measure_dad_observations()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_observations.md),
[`measure_dad_peaks()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_peaks.md),
[`measure_dad_prepare()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_prepare.md),
[`measure_dad_process()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_process.md),
[`measure_dad_purity()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_purity.md),
[`measure_dad_quantify()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_quantify.md),
[`measure_dad_refine()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_refine.md),
[`measure_dad_settings()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_settings.md),
[`measure_dad_trace()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_trace.md),
[`measure_dad_verify()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_verify.md)

## Examples

``` r
values <- outer(dnorm(1:60, 30, 4), dnorm(1:8, 4, 2)) * 100
fit <- measure_dad_deconvolve(values, shape = "gaussian")
path <- file.path(tempdir(), "dad-evidence")
write_measure_dad_evidence(fit, path)
list.files(path)
#>  [1] "arrays"          "candidates.csv"  "components.csv"  "conditions.csv" 
#>  [5] "descriptors.csv" "manifest.json"   "operations.csv"  "profiles.csv"   
#>  [9] "spectra.csv"     "state.json"     
identical(read_measure_dad_evidence(path), fit)
#> [1] TRUE
unlink(path, recursive = TRUE)
```
