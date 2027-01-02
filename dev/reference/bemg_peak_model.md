# Create Bi-Exponentially Modified Gaussian (BEMG) Peak Model

Creates a Bi-Exponentially Modified Gaussian peak model with five
parameters: height, center, width (Gaussian sigma), `tau_left` (fronting
exponential time constant), and `tau_right` (tailing exponential time
constant).

## Usage

``` r
bemg_peak_model()
```

## Value

A `bemg_peak_model` object.

## Details

The BEMG distribution is the convolution of a Gaussian \\\mathcal{N}(c,
\sigma^2)\\ with an asymmetric Laplace kernel having fronting decay
\\\tau\_{\mathrm{left}} \ge 0\\ and tailing decay
\\\tau\_{\mathrm{right}} \ge 0\\. It models symmetric, fronting,
tailing, and doubly asymmetric chromatographic peaks within a single
smooth family:

\$\$f(x) = \frac{\tau\_{\mathrm{left}}}{\tau\_{\mathrm{left}} +
\tau\_{\mathrm{right}}} f\_{\mathrm{EMG}}(-x; -c, \sigma,
\tau\_{\mathrm{left}}) +
\frac{\tau\_{\mathrm{right}}}{\tau\_{\mathrm{left}} +
\tau\_{\mathrm{right}}} f\_{\mathrm{EMG}}(x; c, \sigma,
\tau\_{\mathrm{right}})\$\$

When \\\tau\_{\mathrm{left}} = 0\\, the model reduces to the
right-tailing EMG
([`emg_peak_model()`](https://jameshwade.github.io/measure/dev/reference/emg_peak_model.md));
when \\\tau\_{\mathrm{right}} = 0\\, it reduces to a left-fronting
reflected EMG; when both are zero, it reduces to a symmetric Gaussian
([`gaussian_peak_model()`](https://jameshwade.github.io/measure/dev/reference/gaussian_peak_model.md)).
The total area over \\(-\infty, \infty)\\ is \\h \sigma \sqrt{2\pi}\\.

## References

Oboril, J., Haas, C. P., Lubbesmeyer, M., Nicholls, R., Gressling, T.,
Jensen, K. F., Volpin, G., & Hillenbrand, J. (2024). Automated
processing of chromatograms: a comprehensive python package with a GUI
for intelligent peak identification and deconvolution in chemical
reaction analysis. *Digital Discovery*, 3(10), 2041-2051.
[doi:10.1039/D4DD00214H](https://doi.org/10.1039/D4DD00214H)

Lan, K., & Jorgenson, J. W. (2001). A hybrid of exponential and Gaussian
functions as a simple model of asymmetric chromatographic peaks.
*Journal of Chromatography A*, 915(1-2), 1-13.

## See also

Other peak-models:
[`bigaussian_peak_model()`](https://jameshwade.github.io/measure/dev/reference/bigaussian_peak_model.md),
[`emg_peak_model()`](https://jameshwade.github.io/measure/dev/reference/emg_peak_model.md),
[`fraser_suzuki_peak_model()`](https://jameshwade.github.io/measure/dev/reference/fraser_suzuki_peak_model.md),
[`gaussian_peak_model()`](https://jameshwade.github.io/measure/dev/reference/gaussian_peak_model.md),
[`ghvl_peak_model()`](https://jameshwade.github.io/measure/dev/reference/ghvl_peak_model.md),
[`lorentzian_peak_model()`](https://jameshwade.github.io/measure/dev/reference/lorentzian_peak_model.md)

## Examples

``` r
# Simulate an asymmetric chromatographic peak with mild fronting (tau_left)
# and pronounced tailing (tau_right); inspect the broader right-hand tail
# relative to the leading edge and the shifted mode past center = 5 min.
model <- bemg_peak_model()
x <- seq(0, 10, by = 0.05)
params <- list(
  height = 100,
  center = 5,
  width = 0.3,
  tau_left = 0.1,
  tau_right = 0.5
)
y <- peak_model_value(model, x, params)
plot(
  x,
  y,
  type = "l",
  xlab = "Retention time (min)",
  ylab = "Simulated detector response (mAU)",
  main = "Simulated BEMG chromatographic peak (fronting + tailing)"
)

```
