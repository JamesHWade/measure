# Create a generalized Haarhoff-Van der Linde peak model

Describes peaks from an overloaded column, which rise steeply and trail
off, or the reverse. It has two kinds of skew: `asymmetry` of the band
itself, and `distortion` from a retention that depends on concentration.

## Usage

``` r
ghvl_peak_model()
```

## Value

A `ghvl_peak_model` object.

## Details

With \\z = (x - c)/w\\, asymmetry \\a\\ and distortion \\d\\, let \\u =
\ln(1 + az)/a\\. The model is \$\$f(x) = \frac{h}{\|d\|}
\frac{\exp(-u^2/2)/(1 + az)}{1/(e^{\|d\|} - 1) + \Phi(\pm u)}\$\$ where
\\\Phi\\ is the standard normal distribution function and the sign is
that of \\d\\. It is 0 where \\1 + az \le 0\\.

A positive `distortion` gives a tailing peak and a negative one a
fronting peak. With \\a = 0\\ this is the Haarhoff-Van der Linde
function, and with \\d = 0\\ it is a log-normal peak of the
Fraser-Suzuki family. With both at 0 it is a Gaussian.

`center`, `width` and `height` describe the band without distortion, so
the apex lies elsewhere when `distortion` is not 0. The area over the
whole axis is always \\h w \sqrt{2\pi}\\.

## References

Haarhoff, P. C., & Van der Linde, H. J. (1966). Concentration dependence
of elution curves in non-ideal gas chromatography. *Analytical
Chemistry*, 38(4), 573-582.

## See also

Other peak-models:
[`bemg_peak_model()`](https://jameshwade.github.io/measure/dev/reference/bemg_peak_model.md),
[`bigaussian_peak_model()`](https://jameshwade.github.io/measure/dev/reference/bigaussian_peak_model.md),
[`emg_peak_model()`](https://jameshwade.github.io/measure/dev/reference/emg_peak_model.md),
[`fraser_suzuki_peak_model()`](https://jameshwade.github.io/measure/dev/reference/fraser_suzuki_peak_model.md),
[`gaussian_peak_model()`](https://jameshwade.github.io/measure/dev/reference/gaussian_peak_model.md),
[`lorentzian_peak_model()`](https://jameshwade.github.io/measure/dev/reference/lorentzian_peak_model.md)

## Examples

``` r
model <- ghvl_peak_model()
x <- seq(3, 7, by = 0.01)
light <- list(
  height = 20, center = 5, width = 0.2, asymmetry = 0, distortion = 0.1
)
heavy <- utils::modifyList(light, list(height = 100, distortion = 8))
plot(
  x,
  peak_model_value(model, x, heavy),
  type = "l",
  xlab = "Retention time (min)",
  ylab = "Simulated detector response (mAU)",
  main = "Simulated peaks: small load (dashed) and overload (solid)"
)
lines(x, peak_model_value(model, x, light), lty = 2)

```
