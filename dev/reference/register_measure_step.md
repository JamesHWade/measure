# Register a Step from a Technique Pack

Registers a recipe step with the measure package. This function should
be called from the `.onLoad()` function of technique pack packages after
registering the pack with
[`register_measure_pack()`](https://jameshwade.github.io/measure/dev/reference/register_measure_pack.md).

## Usage

``` r
register_measure_step(
  step_name,
  pack_name,
  category = "processing",
  description = "",
  technique = NULL,
  applicability = NULL
)
```

## Arguments

- step_name:

  Full step function name (e.g., `"step_sec_mw_averages"`).

- pack_name:

  Source package name. Use `pkgname` from `.onLoad()`.

- category:

  Step category (e.g., `"preprocessing"`, `"calculation"`).

- description:

  Brief description of what the step does.

- technique:

  Technique name. If `NULL`, inherits from the registered pack.

- applicability:

  Optional
  [`measure_step_applicability()`](https://jameshwade.github.io/measure/dev/reference/measure_step_applicability.md)
  metadata describing structural inputs, required context, effect,
  preconditions, and maturity for
  [`measure_applicable_steps()`](https://jameshwade.github.io/measure/dev/reference/measure_applicable_steps.md).

## Value

Invisible `TRUE`.

## Details

Registration is idempotent: calling this function multiple times with
the same `pack_name` and `step_name` will update rather than duplicate
the entry.

Call `register_measure_step()` from your technique pack's `.onLoad()`
hook (typically in `R/zzz.R`):

    measure::register_measure_step(
      step_name = "step_sec_mw_averages",
      pack_name = pkgname,
      category = "calculation",
      description = "Calculate Mn, Mw, Mz, dispersity",
      applicability = measure::measure_step_applicability(
        data_format = "measure_list",
        ndim = "1d",
        effect = "calculate_mw"
      )
    )

## See also

[`register_measure_pack()`](https://jameshwade.github.io/measure/dev/reference/register_measure_pack.md),
[`measure_steps()`](https://jameshwade.github.io/measure/dev/reference/measure_steps.md),
[`measure_step_applicability()`](https://jameshwade.github.io/measure/dev/reference/measure_step_applicability.md),
[`measure_applicable_steps()`](https://jameshwade.github.io/measure/dev/reference/measure_applicable_steps.md)
