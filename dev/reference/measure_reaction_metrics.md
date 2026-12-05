# Compute reaction conversion, selectivity, and analytical yield

`measure_reaction_metrics()` calculates molar/concentration-basis
reaction conversion, selectivity, and analytical yield from quantified
batch results only when declared starting amounts, stoichiometry, and
valid calibration or response factors are supplied.

## Usage

``` r
measure_reaction_metrics(
  batch,
  product,
  starting_conc,
  substrate = NULL,
  stoichiometry = 1,
  response_factors = NULL,
  conc_unit = NULL,
  molecular_weights = NULL
)

# S3 method for class 'measure_reaction_metrics'
print(x, ...)

# S3 method for class 'measure_reaction_metrics'
summary(object, ...)

# S3 method for class 'measure_reaction_metrics'
tidy(x, ...)
```

## Arguments

- batch:

  One of:

  - A `measure_batch_results` object from
    [`measure_quantify_batch()`](https://jameshwade.github.io/measure/dev/reference/measure_quantify_batch.md)
    (for single-analyte analytical yield with `substrate = NULL`).

  - A named list of `measure_batch_results` objects (one per analyte,
    e.g., `list(substrate = batch_sub, product = batch_prod)`).

  - A `measure_batch_integrals` object from
    [`measure_batch_integrals()`](https://jameshwade.github.io/measure/dev/reference/measure_batch_integrals.md)
    with `result_type` in
    `c("uncalibrated_integral", "istd_relative_integral")` paired with
    explicit `response_factors`.

- product:

  Single non-empty string naming the product analyte.

- starting_conc:

  Positive finite starting concentration/amount of the limiting reagent:
  either a scalar (constant across all injections), a named numeric
  vector keyed by `injection_id`, or a data frame with columns
  `injection_id` and `starting_conc`.

- substrate:

  Optional single non-empty string naming the limiting reagent analyte
  used to calculate conversion and selectivity. Set to `NULL` to
  calculate analytical yield only.

- stoichiometry:

  Positive finite stoichiometric molar ratio `nu_product / nu_limiting`
  (default `1`, meaning 1 mol limiting reagent theoretically forms 1 mol
  product). Theoretical product concentration is
  `starting_conc * stoichiometry`.

- response_factors:

  Named positive finite numeric vector of response factors
  (`signal_or_ratio / in_vial_conc`) required when `batch` is a
  `measure_batch_integrals` object; disallowed for calibrated
  `measure_batch_results` inputs.

- conc_unit:

  Optional single non-empty string declaring concentration units.
  Inferred from `measure_batch_results` when available; supplying a
  different unit than the calibrated batch errors rather than relabeling
  without conversion.

- molecular_weights:

  Optional named positive finite numeric vector of molecular weights (in
  g/mol) required to convert mass-basis concentrations (e.g., `"mg/L"`,
  `"g/L"`, `"ug/mL"`, `"ppm"`) to a molar basis before applying
  `stoichiometry`. Must name `product` and either `substrate` (when
  supplied) or `"limiting"` (when `substrate = NULL`). Disallowed when
  concentrations are already declared on a molar basis.

- x:

  A `measure_reaction_metrics` object.

- ...:

  Additional arguments (unused).

- object:

  A `measure_reaction_metrics` object.

## Value

A `measure_reaction_metrics` object with components:

- `results`: Per-injection tibble with `batch_order`, `sample_id`,
  `injection_id`, `starting_conc`, `stoichiometry`, `conc_unit`,
  `substrate_conc`, `substrate_outcome`, `product_conc`,
  `product_outcome`, `conversion_pct`, `yield_pct`, `selectivity_pct`,
  `status`, `flags`, `basis_result_type`, and `source_sha256`.

- `method`: Named list of declared stoichiometry, analytes, response
  factors, molecular weights, molar conversion basis, calibration
  revisions, and units.

## Details

Uncalibrated peak areas and detector-channel area percentages are NOT
molar fractions, concentrations, or chemical purity:

- Passing a `measure_batch_integrals` object with
  `result_type = "channel_area_fraction"` is always rejected.

- Passing a `measure_batch_integrals` object with
  `result_type = "uncalibrated_integral"` or `"istd_relative_integral"`
  requires explicit positive `response_factors` (signal or ratio per
  concentration unit) for every analyte used in the calculation.

- Passing a
  [`measure_quantify_batch()`](https://jameshwade.github.io/measure/dev/reference/measure_quantify_batch.md)
  result (or a named list of `measure_batch_results` objects, one per
  analyte) uses the calibrated `reported_conc` values directly.

Missing peaks, interfered peaks, failed internal standards, and
out-of-range concentrations remain `NA` with explicit status columns
rather than being replaced by zero (which would falsely report 100%
conversion or 0% yield). Out-of-bounds physical values (e.g., yield \>
100% or negative conversion) are preserved unclipped and annotated in
`flags`.

## See also

[`measure_quantify_batch()`](https://jameshwade.github.io/measure/dev/reference/measure_quantify_batch.md),
[`measure_batch_integrals()`](https://jameshwade.github.io/measure/dev/reference/measure_batch_integrals.md)

## Examples

``` r
times <- seq(3, 8.5, by = 0.05)
make_rxn <- function(sub_a, prod_a, istd_a) {
  g <- function(a, rt) {
    if (a > 0) (a / (0.12 * sqrt(2 * pi))) * exp(-0.5 * ((times - rt) / 0.12)^2) else 0
  }
  new_measure_tbl(times, 0.2 + g(sub_a, 4.5) + g(prod_a, 6.0) + g(istd_a, 7.5))
}
rec <- measure_record(
  samples = tibble::tibble(sample_id = c("RXN-1", "RXN-2")),
  injections = tibble::tibble(
    injection_id = c("INJ-1", "INJ-2"),
    sample_id = c("RXN-1", "RXN-2")
  ),
  channels = tibble::tibble(channel_id = "uv", channel_name = "UV"),
  curves = tibble::tibble(
    curve_id = c("C-1", "C-2"),
    injection_id = c("INJ-1", "INJ-2"),
    channel_id = c("uv", "uv"),
    .measures = list(
      make_rxn(20, 60, 40),
      make_rxn(5, 72, 40)
    )
  )
)
ints <- measure_batch_integrals(
  rec,
  windows = list(ester = c(4.1, 4.9), acid = c(5.6, 6.4)),
  result_type = "istd_relative_integral",
  istd_window = c(7.1, 7.9),
  min_prominence = 1.0
)
measure_reaction_metrics(
  ints,
  product = "acid",
  substrate = "ester",
  starting_conc = 100,
  response_factors = c(ester = 0.02, acid = 0.02),
  conc_unit = "mM"
)
#> <measure_reaction_metrics>
#>   Product: acid (substrate: ester)
#>   Stoichiometry: 1 | Basis: istd_relative_integral_with_response_factors
#>   Injections: 2 (ok = 2, flagged = 0)
```
