# Integrate Peak Areas

`step_measure_peaks_integrate()` creates a *specification* of a recipe
step that calculates the area under each detected peak.

## Usage

``` r
step_measure_peaks_integrate(
  recipe,
  method = c("trapezoid", "simpson"),
  baseline = c("local", "none", "global"),
  skim = c("none", "tangent", "exponential"),
  skim_ratio = 10,
  measures = NULL,
  role = NA,
  trained = FALSE,
  skip = FALSE,
  id = recipes::rand_id("measure_peaks_integrate")
)
```

## Arguments

- recipe:

  A recipe object.

- method:

  Integration method. One of `"trapezoid"` (default) or `"simpson"`.

- baseline:

  Baseline handling. One of `"local"` (linear interpolation between peak
  bases), `"none"` (integrate to zero), or `"global"` (use minimum value
  as baseline).

- skim:

  Rider-peak skimming mode for minor peaks eluting on the tail of a
  larger parent peak: `"none"` (default), `"tangent"` (straight tangent
  chord from valley to rider right base), or `"exponential"`
  (exponential decay matched to the parent peak's trailing tail).
  Skimmed tail area is credited to the parent peak so total
  chromatographic area is conserved.

- skim_ratio:

  Minimum parent-to-rider height ratio (greater than 1) required to
  trigger skimming when `skim != "none"`. Default is `10`.

- measures:

  Optional character vector of measure column names.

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

This step calculates the area under each peak detected by
[`step_measure_peaks_detect()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_detect.md).
The areas are stored in the `area` column of the `.peaks` tibble.

**Integration methods:**

- `"trapezoid"`: Trapezoidal rule integration. Fast and accurate for
  well-resolved peaks.

- `"simpson"`: Simpson's rule integration. More accurate for smooth
  curves but requires odd number of points.

**Baseline handling:**

- `"local"`: Subtracts a linear baseline connecting the left and right
  peak bases before integration.

- `"none"`: Integrates directly to y=0.

- `"global"`: Subtracts the minimum value in the peak region.

By default for prominence-based detection, `left_base` and `right_base`
are clipped to the lowest sampled value between adjacent retained peaks.
Ties use the first sample in acquisition order. Only retained peaks
define these bounds: an adjacent peak removed by a detection threshold
does not split the interval. Consequently a bound can remain wide or
include baseline/noise, and `baseline = "none"` retains any background
signal within the interval. When the detector uses `boundary_baseline`
and `boundary_tolerance`, integration uses the sampled return bounds
from
[`step_measure_peaks_detect()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_detect.md).
The supplied reference sets the window only. With `baseline = "local"`,
the integrator draws its baseline through the observed window endpoints.
Deconvolution uses current `left_base` and `right_base` as finite
limits, so fitted areas omit model tails outside them.

Peaks with fitted model metadata from
[`step_measure_peaks_deconvolve()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_deconvolve.md)
are integrated from their individual fitted component over the finite
bounds stored in `left_base` and `right_base`. The method and baseline
settings apply only to observed-signal integration. The `area_basis`
column records whether each area came from the fitted component or the
observed signal.

## See also

Other peak-operations:
[`measure_peak_sst()`](https://jameshwade.github.io/measure/dev/reference/measure_peak_sst.md),
[`step_measure_peaks_deconvolve()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_deconvolve.md),
[`step_measure_peaks_detect()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_detect.md),
[`step_measure_peaks_filter()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_filter.md),
[`step_measure_peaks_properties()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_properties.md),
[`step_measure_peaks_to_table()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_to_table.md),
[`step_measure_retention_index()`](https://jameshwade.github.io/measure/dev/reference/step_measure_retention_index.md)

## Examples

``` r
library(recipes)

rec <- recipe(water + fat + protein ~ ., data = meats_long) |>
  update_role(id, new_role = "id") |>
  step_measure_input_long(transmittance, location = vars(channel)) |>
  step_measure_peaks_detect(min_height = 0.5) |>
  step_measure_peaks_integrate() |>
  prep()

result <- bake(rec, new_data = NULL)
```
