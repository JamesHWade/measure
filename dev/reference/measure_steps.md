# List Available Steps

Returns a tibble of all registered recipe steps from measure and any
loaded technique packs. Results can be filtered by pack, category, or
technique.

## Usage

``` r
measure_steps(
  packs = NULL,
  categories = NULL,
  techniques = NULL,
  include_applicability = FALSE
)
```

## Arguments

- packs:

  Character vector of pack names to include. If `NULL`, includes all
  packs.

- categories:

  Character vector of step categories to include. If `NULL`, includes
  all categories.

- techniques:

  Character vector of techniques to include. If `NULL`, includes all
  techniques.

- include_applicability:

  Logical. If `TRUE`, includes `effect`, `maturity`, and the
  `applicability` list-column holding each step's
  [`measure_step_applicability()`](https://jameshwade.github.io/measure/dev/reference/measure_step_applicability.md)
  metadata. Defaults to `FALSE`.

## Value

A tibble with columns:

- `step_name`: Function name (e.g., "step_measure_baseline_als")

- `pack_name`: Source package name

- `category`: Step category (e.g., "baseline", "smoothing")

- `description`: Brief description

- `technique`: Technique (e.g., "general", "SEC/GPC")

- `effect`, `maturity`, `applicability` (only when
  `include_applicability = TRUE`).

## See also

[`measure_packs()`](https://jameshwade.github.io/measure/dev/reference/measure_packs.md),
[`register_measure_step()`](https://jameshwade.github.io/measure/dev/reference/register_measure_step.md),
[`measure_applicable_steps()`](https://jameshwade.github.io/measure/dev/reference/measure_applicable_steps.md)

## Examples

``` r
# List all steps
measure_steps()
#> # A tibble: 101 × 5
#>    step_name                    pack_name category  description        technique
#>    <chr>                        <chr>     <chr>     <chr>              <chr>    
#>  1 step_measure_input_long      measure   io        Convert long data… general  
#>  2 step_measure_input_wide      measure   io        Convert wide data… general  
#>  3 step_measure_output_long     measure   io        Convert measure t… general  
#>  4 step_measure_output_wide     measure   io        Convert measure t… general  
#>  5 step_measure_savitzky_golay  measure   smoothing Savitzky-Golay sm… general  
#>  6 step_measure_smooth_ma       measure   smoothing Moving average sm… general  
#>  7 step_measure_smooth_median   measure   smoothing Median filter smo… general  
#>  8 step_measure_smooth_gaussian measure   smoothing Gaussian smoothing general  
#>  9 step_measure_smooth_wavelet  measure   smoothing Wavelet smoothing  general  
#> 10 step_measure_filter_fourier  measure   smoothing Fourier filtering  general  
#> # ℹ 91 more rows

# List only baseline correction steps
measure_steps(categories = "baseline")
#> # A tibble: 18 × 5
#>    step_name                           pack_name category description  technique
#>    <chr>                               <chr>     <chr>    <chr>        <chr>    
#>  1 step_measure_baseline_als           measure   baseline Asymmetric … general  
#>  2 step_measure_baseline_poly          measure   baseline Polynomial … general  
#>  3 step_measure_baseline_rf            measure   baseline Robust fitt… general  
#>  4 step_measure_baseline_custom        measure   baseline Custom base… general  
#>  5 step_measure_baseline_py            measure   baseline Python pyba… general  
#>  6 step_measure_baseline_rolling       measure   baseline Rolling bal… general  
#>  7 step_measure_baseline_airpls        measure   baseline AirPLS base… general  
#>  8 step_measure_baseline_snip          measure   baseline SNIP baseli… general  
#>  9 step_measure_baseline_arpls         measure   baseline arPLS basel… general  
#> 10 step_measure_baseline_aspls         measure   baseline asPLS basel… general  
#> 11 step_measure_baseline_iarpls        measure   baseline IarPLS base… general  
#> 12 step_measure_baseline_fastchrom     measure   baseline FastChrom c… general  
#> 13 step_measure_baseline_tophat        measure   baseline Top-hat mor… general  
#> 14 step_measure_baseline_morph         measure   baseline Morphologic… general  
#> 15 step_measure_baseline_morphological measure   baseline Morphologic… general  
#> 16 step_measure_baseline_minima        measure   baseline Local minim… general  
#> 17 step_measure_baseline_auto          measure   baseline Automatic b… general  
#> 18 step_measure_baseline_gpc           measure   baseline GPC/SEC bas… general  

# List steps with applicability declarations
measure_steps(categories = "smoothing", include_applicability = TRUE)
#> # A tibble: 6 × 8
#>   step_name             pack_name category description technique effect maturity
#>   <chr>                 <chr>     <chr>    <chr>       <chr>     <chr>  <chr>   
#> 1 step_measure_savitzk… measure   smoothi… Savitzky-G… general   smoot… referen…
#> 2 step_measure_smooth_… measure   smoothi… Moving ave… general   smoot… stable  
#> 3 step_measure_smooth_… measure   smoothi… Median fil… general   smoot… stable  
#> 4 step_measure_smooth_… measure   smoothi… Gaussian s… general   smoot… stable  
#> 5 step_measure_smooth_… measure   smoothi… Wavelet sm… general   smoot… stable  
#> 6 step_measure_filter_… measure   smoothi… Fourier fi… general   smoot… stable  
#> # ℹ 1 more variable: applicability <list>
```
