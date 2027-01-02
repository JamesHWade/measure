# Create Fraser-Suzuki Skewed Gaussian Peak Model

Creates a Fraser-Suzuki asymmetric peak model with four parameters:
`height` (exact apex height), `center` (exact apex location), `width`
(Gaussian width parameter), and `asymmetry` (skew parameter; positive
for tailing, negative for fronting, zero for symmetric Gaussian).

## Usage

``` r
fraser_suzuki_peak_model()
```

## Value

A `fraser_suzuki_peak_model` object.

## Details

The Fraser-Suzuki function is: \$\$f(x) = h \exp\left(-\frac{1}{2
a^2}\left\[\ln\left(1 + \frac{a(x - c)}{w}\right)\right\]^2\right)\$\$
for \\1 + a(x - c)/w \> 0\\, and 0 otherwise.

Unlike EMG, `center` is always the exact peak apex and `height` is
always the exact apex height. As \\a \to 0\\, the model converges
smoothly to a symmetric Gaussian with standard deviation `width`.
Positive `asymmetry` produces right-tailing peaks and negative
`asymmetry` produces left-fronting peaks. The analytical area over
\\(-\infty, \infty)\\ is \\h w \sqrt{2\pi} \exp(a^2 / 2)\\.

## References

Fraser, R. D. B., & Suzuki, E. (1969). Resolution of overlapping bands:
functions for simulating band shapes. *Analytical Chemistry*, 41(1),
37-39.

Di Marco, V. B., & Bombi, G. G. (2001). Mathematical functions for the
representation of chromatographic peaks. *Journal of Chromatography A*,
931(1-2), 1-30.

## See also

Other peak-models:
[`bemg_peak_model()`](https://jameshwade.github.io/measure/dev/reference/bemg_peak_model.md),
[`bigaussian_peak_model()`](https://jameshwade.github.io/measure/dev/reference/bigaussian_peak_model.md),
[`emg_peak_model()`](https://jameshwade.github.io/measure/dev/reference/emg_peak_model.md),
[`gaussian_peak_model()`](https://jameshwade.github.io/measure/dev/reference/gaussian_peak_model.md),
[`ghvl_peak_model()`](https://jameshwade.github.io/measure/dev/reference/ghvl_peak_model.md),
[`lorentzian_peak_model()`](https://jameshwade.github.io/measure/dev/reference/lorentzian_peak_model.md)

## Examples

``` r
# Simulate a right-tailing Fraser-Suzuki chromatographic peak (asymmetry > 0);
# inspect how the apex remains exactly at center = 5 min while the trailing
# half-width exceeds the leading half-width.
model <- fraser_suzuki_peak_model()
x <- seq(0, 10, by = 0.05)
params <- list(height = 100, center = 5, width = 0.4, asymmetry = 0.25)
y <- peak_model_value(model, x, params)
plot(
  x,
  y,
  type = "l",
  xlab = "Retention time (min)",
  ylab = "Simulated detector response (mAU)",
  main = "Simulated Fraser-Suzuki peak (asymmetry = 0.25)"
)

```
