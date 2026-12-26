# Interval-Correlated Shifting (icoshift) Alignment

`step_measure_align_icoshift()` creates a *specification* of a recipe
step that aligns chromatograms or spectra using FFT-based
interval-correlated shifting (*icoshift*). Each signal is optionally
globally co-shifted first, then divided into contiguous intervals whose
local shifts relative to a training reference are found via \\O(N \log
N)\\ FFT cross-correlation.

## Usage

``` r
step_measure_align_icoshift(
  recipe,
  measures = NULL,
  intervals = 10L,
  max_shift = "auto",
  co_shift = TRUE,
  reference = c("median", "mean", "first", "max_corr"),
  fill = c("edge", "zero", "na"),
  role = NA,
  trained = FALSE,
  skip = FALSE,
  id = recipes::rand_id("measure_align_icoshift")
)
```

## Arguments

- recipe:

  A recipe object.

- measures:

  An optional character vector of measure column names.

- intervals:

  Either a positive integer giving the number of equal-length intervals
  (default `10L`, or `1L` for global co-shift only), or a list of
  length-2 numeric vectors `c(start, end)` specifying explicit intervals
  in axis units.

- max_shift:

  Maximum shift per interval in sample points: either a non-negative
  integer or `"auto"` (default, uses `floor(interval_length / 3)`).

- co_shift:

  Logical. Apply a preliminary whole-trace global FFT co-shift before
  local interval alignment? Default is `TRUE`.

- reference:

  How to compute the reference trace from training data: `"median"`
  (default), `"mean"`, `"first"`, or `"max_corr"` (trace with highest
  average correlation to all other training traces).

- fill:

  Boundary fill strategy for shifted segments: `"edge"` (default,
  constant extension from segment boundary), `"zero"`, or `"na"`.

- role:

  Not used.

- trained:

  Logical indicating if the step has been trained.

- skip:

  Logical. Should the step be skipped when baking?

- id:

  Unique step identifier.

## Value

An updated recipe with the new step added.

## Details

Unlike dynamic or correlation-optimized warping (DTW/COW), *icoshift*
applies rigid integer-point shifts per interval rather than non-uniform
interpolation stretching. As a result it runs in \\O(N \log N)\\ time
via [`stats::fft()`](https://rdrr.io/r/stats/fft.html) and preserves
integrated peak areas inside each shifted interval.

All selected columns must share a common coordinate grid between
training and baking; resample upstream with
[`step_measure_resample()`](https://jameshwade.github.io/measure/dev/reference/step_measure_resample.md)
if grids differ.

## References

Savorani, F., Tomasi, G., & Engelsen, S. B. (2010). icoshift: A
versatile tool for the rapid alignment of 1D NMR spectra. *Journal of
Magnetic Resonance*, 202(2), 190-202.

## See also

[`step_measure_align_shift()`](https://jameshwade.github.io/measure/dev/reference/step_measure_align_shift.md),
[`step_measure_align_cow()`](https://jameshwade.github.io/measure/dev/reference/step_measure_align_cow.md)

Other measure-align:
[`step_measure_align_cow()`](https://jameshwade.github.io/measure/dev/reference/step_measure_align_cow.md),
[`step_measure_align_dtw()`](https://jameshwade.github.io/measure/dev/reference/step_measure_align_dtw.md),
[`step_measure_align_ptw()`](https://jameshwade.github.io/measure/dev/reference/step_measure_align_ptw.md),
[`step_measure_align_reference()`](https://jameshwade.github.io/measure/dev/reference/step_measure_align_reference.md),
[`step_measure_align_shift()`](https://jameshwade.github.io/measure/dev/reference/step_measure_align_shift.md)

## Examples

``` r
library(recipes)

# Measure before-and-after alignment on the measured NIR transmittance data
raw_rec <- recipe(water + fat + protein ~ ., data = meats_long) |>
  update_role(id, new_role = "id") |>
  step_measure_input_long(transmittance, location = vars(channel)) |>
  prep()

aligned_rec <- raw_rec |>
  step_measure_align_icoshift(intervals = 5L, max_shift = 5L) |>
  prep()

raw_sample <- bake(raw_rec, new_data = NULL)$.measures[[1]]
aligned_sample <- bake(aligned_rec, new_data = NULL)$.measures[[1]]

# Compare the same measured spectrum before and after interval alignment on
# common axes; inspect how band positions shift without distorting peak height.
y_lim <- range(c(raw_sample$value, aligned_sample$value), na.rm = TRUE)
plot(
  raw_sample$location,
  raw_sample$value,
  type = "l",
  col = "grey55",
  ylim = y_lim,
  xlab = "Spectral channel (index)",
  ylab = "Measured NIR transmittance (AU)",
  main = "Measured NIR spectrum before vs. after icoshift alignment"
)
lines(aligned_sample$location, aligned_sample$value, col = "steelblue", lwd = 1.5)
legend(
  "topright",
  legend = c("Raw measured spectrum", "icoshift-aligned spectrum"),
  col = c("grey55", "steelblue"),
  lty = 1,
  bty = "n"
)
```
