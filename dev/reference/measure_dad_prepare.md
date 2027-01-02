# Prepare a diode-array run for analysis

`measure_dad_prepare()` reads a time by wavelength array and applies
only the changes you ask for. It keeps the raw array, its units, where
it came from, and a record of every change in the order it was made.

## Usage

``` r
measure_dad_prepare(
  data,
  times = NULL,
  wavelengths = NULL,
  ...,
  run_id = NULL,
  sample_id = NULL,
  detector_id = NULL,
  units = NULL,
  array_id = NULL,
  time_axis = 1L,
  saturated = NULL,
  saturation_limit = NULL,
  time_range = NULL,
  wavelength_range = NULL,
  missing = c("error", "interpolate"),
  blank = NULL,
  blank_alignment = c("exact", "interpolate"),
  time_grid = NULL,
  wavelength_grid = NULL,
  bands = NULL,
  band_summary = c("mean", "sum", "max"),
  baseline = c("none", "linear", "als", "arpls", "flatfit"),
  baseline_lambda = NULL,
  baseline_p = NULL,
  baseline_engine = c("native", "mocca2"),
  keep_raw = TRUE
)
```

## Arguments

- data:

  A numeric matrix with one row per time and one column per wavelength,
  or a
  [`measure_acquisition()`](https://jameshwade.github.io/measure/dev/reference/measure_acquisition.md)
  with a two-dimensional array.

- times, wavelengths:

  Coordinates of a matrix. They default to its row and column names,
  then to positions. Leave them out for an acquisition.

- ...:

  Reserved; must be empty.

- run_id, sample_id, detector_id:

  Names for the run, the sample and the detector. An acquisition
  supplies its injection, sample and channel IDs.

- units:

  Named character vector with any of `time`, `wavelength` and `value`,
  for example `c(time = "min", wavelength = "nm", value = "mAU")`.
  Undeclared units stay missing; nothing is converted.

- array_id, time_axis:

  For an acquisition, which array to read and which of its two axes is
  time.

- saturated:

  Optional logical matrix like `data`. `TRUE` is saturated, `FALSE` is
  not, and `NA` means nobody has checked. An acquisition supplies its
  own.

- saturation_limit:

  Optional detector limit in the units of the values. Readings at or
  above it are saturated, and every other reading then counts as
  checked. Use `Inf` to declare that the detector never saturated.

- time_range, wavelength_range:

  Optional increasing pairs. Readings outside them are dropped.

- missing:

  What to do with missing cells: stop (`"error"`), or fill gaps by
  linear interpolation in time at the same wavelength (`"interpolate"`).

- blank:

  Optional blank or reference run to subtract. Prepare it with this
  function and give it a `run_id`, so the result can name it.

- blank_alignment:

  `"exact"` needs the blank on the same grid. `"interpolate"` reads the
  blank at the times and wavelengths of the sample by linear
  interpolation. It never extrapolates.

- time_grid, wavelength_grid:

  Optional new coordinates, reached by linear interpolation inside the
  measured range. A single number is a step size.

- bands:

  Optional named list of wavelength pairs, for example
  `list(uv254 = c(250, 258))`. Each band becomes one column.

- band_summary:

  How to combine the wavelengths in a band.

- baseline:

  Baseline fitted to each wavelength on its own, after all other
  changes: `"none"`, `"linear"` (through the first and last scan),
  `"als"`, `"arpls"` or `"flatfit"`. This is separate from subtracting a
  blank.

- baseline_lambda:

  Smoothness of the baseline. See *Baselines*.

- baseline_p:

  For `"als"`, the weight of points above the baseline. For MOCCA2
  `"arpls"`, the offset of the weights. For `"flatfit"`, the derivative
  filter length as a fraction of the run.

- baseline_engine:

  `"native"`, or `"mocca2"` to run the MOCCA2 version.

- keep_raw:

  Keep the raw array in the result? With `FALSE`, the result holds its
  SHA-256 digest, and
  [`measure_dad_verify()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_verify.md)
  checks a copy against it.

## Value

A `measure_dad_signal`: a list with

- `matrix`, `times`, `wavelengths`, `saturated`: the prepared array.

- `time_index`, `wavelength_index`: the raw row behind each time and the
  raw columns behind each wavelength. After resampling, `time_index` is
  the nearest raw row.

- `raw`: the array as supplied, with its coordinates, saturation, digest
  and, for an acquisition, the position and source row of every point.

- `source`: run, sample, detector and source-file identifiers.

- `units`, `operations`, `blank`, `baseline`.

## Order of operations

Crop, fill missing cells, subtract the blank, resample, combine bands,
then fit the baseline. The `operations` table lists the ones that ran,
with their settings and a digest of the array after each.

## Baselines

The native `"als"` and `"arpls"` use the penalty as it is, so the same
`baseline_lambda` (default `1e5`) is stiffer on a finely sampled run.
MOCCA2 scales its penalty with the number of scans, and so does
`"flatfit"` in both engines (default `1`).

- `"als"` and `"arpls"` suit runs where most scans are baseline. Inside
  a narrow window around a peak they bend up into it, so correct the
  whole run before you cut out a peak. `"arpls"` copes better with
  noise.

- `"flatfit"` trusts flat stretches most. It needs smooth data and some
  flat baseline, and it can follow a broad, flat-topped peak.

- `"linear"` assumes the first and last scans are baseline.

## Saturation

A combined band is saturated if any reading in it is, and a resampled
reading if either neighbor is. Readings nobody checked stay `NA`.

## See also

[`measure_dad_peaks()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_peaks.md),
[`measure_dad_deconvolve()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_deconvolve.md)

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
[`measure_dad_process()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_process.md),
[`measure_dad_purity()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_purity.md),
[`measure_dad_quantify()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_quantify.md),
[`measure_dad_refine()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_refine.md),
[`measure_dad_settings()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_settings.md),
[`measure_dad_trace()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_trace.md),
[`measure_dad_verify()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_verify.md),
[`write_measure_dad_evidence()`](https://jameshwade.github.io/measure/dev/reference/write_measure_dad_evidence.md)

## Examples

``` r
times <- seq(0, 4, by = 0.02)
wavelengths <- seq(220, 320, by = 4)
peak <- outer(
  dnorm(times, 2, 0.12), dnorm(wavelengths, 260, 15) * 1000
)
run <- measure_dad_prepare(
  peak, times, wavelengths,
  run_id = "run-1",
  units = c(time = "min", wavelength = "nm", value = "mAU"),
  time_range = c(1, 3)
)
run
#> <measure_dad_signal>
#>   Run:         run-1
#>   Time:        101 scans, 1 to 3 min
#>   Wavelength:  26 channels, 220 to 320 nm
#>   Values:      2.469e-17 to 88.419 mAU
#>   Saturation:  not assessed for any readings
#>   Operations:  read > crop
run$operations[c("step", "operation", "detail")]
#> # A tibble: 2 × 3
#>    step operation detail                     
#>   <int> <chr>     <chr>                      
#> 1     1 read      201 scans by 26 wavelengths
#> 2     2 crop      time 1 to 3                
```
