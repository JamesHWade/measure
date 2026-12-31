# Autoplot Methods for Measure Objects

Create ggplot2 visualizations of spectral/chromatographic data stored in
measure objects.

## Usage

``` r
# S3 method for class 'measure_tbl'
autoplot(object, ...)

# S3 method for class 'measure_list'
autoplot(object, summary = FALSE, max_spectra = 50, alpha = 0.3, ...)

# S3 method for class 'recipe'
autoplot(
  object,
  n_samples = 10,
  which = c("before_after", "summary"),
  data = NULL,
  ...
)
```

## Arguments

- object:

  A `measure_tbl`, `measure_list`, or `recipe` object.

- ...:

  Additional arguments passed to specific plot types.

- summary:

  Logical. If TRUE, add mean +/- SD ribbon. Default FALSE.

- max_spectra:

  Maximum number of individual spectra to plot. Default 50. Set to NULL
  for no limit.

- alpha:

  Transparency for individual spectrum lines. Default 0.3.

- n_samples:

  Number of samples to show in before/after comparison. Default 10.

- which:

  Which comparison to show: `"before_after"` (default) shows
  side-by-side before/after comparison, `"summary"` shows summary
  statistics (mean +/- SD) for the processed data.

- data:

  Data to plot, in the layout that the recipe was prepared with, such as
  the original training data. The default, `NULL`, uses the processed
  training spectra that the recipe holds and shows no *Before* panel.

## Value

A ggplot2 object.

## Details

For `measure_tbl` (single spectrum):

- Plots location vs value as a line

For `measure_list` (multiple spectra):

- Plots all spectra with optional summary ribbon

- Use `summary = TRUE` for mean +/- SD ribbon

- Use `max_spectra` to limit number of individual lines

For `recipe`:

- Requires a prepped recipe

- Shows spectra before and after preprocessing when you supply `data`

- Use `n_samples` to control number of samples shown

## Spectra before preprocessing

[`recipes::prep()`](https://recipes.tidymodels.org/reference/prep.html)
replaces the training data with the processed result, so a prepped
recipe no longer holds the original spectra. Supply them as `data`, in
the layout that the recipe expects, to see both stages. Without `data`
the plot shows the processed training spectra and a message says so.

Both panels come from `data`. *Before* shows the spectra as the input
step creates them. *After* shows the same samples after the remaining
steps, in the same colors. A sample that a later step removes is left
out of both panels. As in
[`recipes::bake()`](https://recipes.tidymodels.org/reference/bake.html),
steps with `skip = TRUE` do not run, so *After* can differ from the
training spectra that the recipe holds.

A recipe prepared with `retain = FALSE` holds no spectra, so it always
needs `data`.

## Examples

``` r
library(ggplot2)
library(recipes)

# Single spectrum
spec <- new_measure_tbl(location = 1:50, value = sin(1:50 / 8))
autoplot(spec)


# Multiple spectra with summary
sub_meats <- meats_long[meats_long$id <= 5, ]
rec <- recipe(water + fat + protein ~ ., data = sub_meats) |>
  update_role(id, new_role = "id") |>
  step_measure_input_long(transmittance, location = vars(channel)) |>
  prep()
baked <- bake(rec, new_data = NULL)
autoplot(baked$.measures, summary = TRUE)


# Recipe before/after comparison
rec_snv <- recipe(water + fat + protein ~ ., data = sub_meats) |>
  update_role(id, new_role = "id") |>
  step_measure_input_long(transmittance, location = vars(channel)) |>
  step_measure_snv() |>
  prep()
autoplot(rec_snv, data = sub_meats)

```
