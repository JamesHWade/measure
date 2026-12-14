# Reproduce the measured LC comparison

Run from the repository root with the package's development dependencies,
Pandoc and Python 3.12. The guide works offline with the three packaged CSVs.
See the [source notes and license](../../../inst/extdata/lc-scouting/README.md)
for the derivation and attribution.

## Render and verify

```sh
WORK=$(mktemp -d)
mkdir "$WORK/lib"
R CMD INSTALL --library="$WORK/lib" .
R_LIBS="$WORK/lib" Rscript tools/chromatography/scouting/report.R "$WORK"

python3 -m venv "$WORK/oracle"
"$WORK/oracle/bin/python" -m pip install scipy
"$WORK/oracle/bin/python" tools/chromatography/scouting/verify.py \
  inst/extdata/lc-scouting "$WORK/report.csv"
"$WORK/oracle/bin/python" tools/chromatography/scouting/verify_widths.py \
  inst/extdata/lc-scouting "$WORK"
```

Open `$WORK/howto-lc-retention.html` to inspect the split, assumptions and
errors. In CI the `lc-retention` artifact includes the guide and five
tables exported from the same render.

| File | Rows | Contents |
| --- | ---: | --- |
| `report.csv` | 350 | Retention results for every target and injection |
| `width-report.csv` | 350 | Reported and usable widths, predicted FWHM, uncertainty, support and training median |
| `panel-report.csv` | 50 | Critical resolutions, threshold comparisons, substitutions and gradient costs |
| `pairs.csv` | 492 | Six ordered adjacent pairs for each of 32 complete observed and 50 predicted panels |
| `decisions.csv` | 50 | Measured review criteria, evidence counts, score components, warnings and decision for each injection |

The two Gaussian calculations use the same seven targets. The archive's
resolution is a separate source field. Pair identities can change with
the elution order, so join pairs by run and analytes before comparing.
An incomplete panel has no pairs. Its blank observed critical resolution
is an unknown outcome, even when the archive reports a value.

### Review the measured objective

Join `decisions.csv` to `width-report.csv` by `run_id` to recover the seven
UV assignments, feature IDs and individual widths. The illustrative
`seven-target-uv-v1` rule requires seven observed targets, a minimum
Gaussian resolution of 1.5 and at most 12 minutes of gradient time. For
the separate utility score, runtime credit declines to zero at 15 minutes.
The score cannot override a failed requirement. The archive does not
establish instrument feasibility or extra wash and equilibration costs.
The exported durations and solvent volumes cover the recorded gradient
in minutes and mL at 0.4 mL/min.

### Independent checks

The Python check reconstructs the split from the gradient profiles and
fits both coefficients together by nonlinear least squares. It uses
adaptive quadrature between knots, a bracketed root search for each
peak, and a finite-difference Jacobian for the covariance. It starts from
the data and assumed clock, independently of the R estimates.

All 350 keys must be unique and accounted for. IDs, observation reasons,
split, prediction statuses and support flags must match. Numeric comparisons
use the larger of `1e-5` absolute and `2e-6` relative tolerance to allow
for different optimizers. This checks numerical agreement. Judge model
performance separately from the measured errors on the 16 new gradients.

The width check integrates `(1 + k)^2 / k^3` directly by quadrature. It
fits a log-width multiplier per target on the first 30 distinct gradients
and reorders the peaks separately for each comparison. The substitution
columns change only the values used to score resolution. They never feed
observations from held-out gradients back into the fit.

The width check keeps the same relative tolerance. Absolute tolerances
are `1e-5` minutes for times, `1e-6` minutes for widths and `1e-7` minutes
for their standard errors. The resolution tolerance is `5e-5` because
dividing small time differences by narrow widths amplifies timing error.
Ordered pair identities, threshold decisions, missingness and support
flags must match exactly.

## Rebuild the input tables

The optional extraction uses the Python 3.11+ standard library. Download
the original archive once (about 1.5 GB). The script checks its SHA-256
digest before reading the campaign summary, experiment records and
individual annotated peak tables.

```sh
curl -fLsS https://zenodo.org/api/records/22109729/files/results.zip/content \
  -o "$WORK/results.zip"
python3 tools/chromatography/scouting/extract.py "$WORK/results.zip" "$WORK/input"
cmp "$WORK/input/methods.csv" inst/extdata/lc-scouting/methods.csv
cmp "$WORK/input/peaks.csv" inst/extdata/lc-scouting/peaks.csv
cmp "$WORK/input/widths.csv" inst/extdata/lc-scouting/widths.csv
```
