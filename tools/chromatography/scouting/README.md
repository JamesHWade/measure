# Reproduce the measured LC comparison

Run from the repository root with the package's development dependencies,
Pandoc and Python 3.12. The guides work offline with the packaged CSVs.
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
"$WORK/oracle/bin/python" tools/chromatography/scouting/verify_timing.py \
  inst/extdata/lc-scouting "$WORK"
"$WORK/oracle/bin/python" tools/chromatography/scouting/verify_transfer.py \
  inst/extdata/lc-scouting "$WORK"
"$WORK/oracle/bin/python" tools/chromatography/scouting/verify_models.py \
  inst/extdata/lc-scouting "$WORK"
"$WORK/oracle/bin/python" tools/chromatography/scouting/verify_floor.py \
  inst/extdata/lc-scouting "$WORK"
```

Open `$WORK/howto-lc-retention.html` to inspect the split, assumptions and
errors. Open `$WORK/howto-lc-timing.html` to compare the timing assumptions.
Open `$WORK/howto-lc-models.html` to compare retention laws and fitting
losses at the same clock settings. Open `$WORK/howto-lc-widths.html` to
inspect UV traces and compare width models. The `lc-retention` CI artifact
includes these guides and the tables exported from their renders.

| File | Rows | Contents |
| --- | ---: | --- |
| `report.csv` | 350 | Retention results for every target and injection |
| `width-report.csv` | 350 | Reported and usable widths, predicted FWHM, uncertainty, support and training median |
| `panel-report.csv` | 50 | Critical resolutions, threshold comparisons, substitutions and gradient costs |
| `pairs.csv` | 492 | Six ordered adjacent pairs for each of 32 complete observed and 50 predicted panels |
| `decisions.csv` | 50 | Measured review criteria, evidence counts, score components, warnings and decision for each injection |
| `timing-grid.csv` | 48 | Candidate hold-up and dwell times, study stage, coverage and pooled out-of-fold MAE in minutes |
| `timing-folds.csv` | 10,080 | All 210 training rows per candidate, including excluded assignments and predicted non-elution |
| `timing-transfer.csv` | 1,400 | Ten timing scenarios, 16 new gradients and four repeats, with seven predicted times and widths per run |
| `timing-panels.csv` | 200 | Minimum resolution, critical pair and elution order agreement on those runs |
| `model-folds.csv` | 840 | Out-of-fold predictions for all 210 training rows and four model and loss combinations |
| `model-fits.csv` | 28 | Seven targets per combination with coefficients, curvature uncertainty, conditioning, residual scale and effective plates |
| `model-transfer.csv` | 560 | Predicted and measured times and widths, support flags and observation status on 20 injections |
| `model-panels.csv` | 80 | Minimum resolution, threshold decisions, order and closest pair for the four comparisons |
| `width-checks.csv` | 350 | Width controls, plate and floor predictions, floor uncertainty and support by fold or transfer |
| `width-swaps.csv` | 12 | Critical resolutions after replacing predicted times or widths with measured values on complete new gradients |
| `uv-checks.csv` | 9 | Archived fitted widths and two interpolated signal widths per feature, in seconds |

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

### Timing sensitivity

Reconstruct the five consecutive groups of six distinct training programs
from the input order. For each of 42 initial candidates and seven targets, fit on
the other four groups and check the omitted group's predictions. Require
predictions for every observed peak before assigning
a score. An unobserved peak predicted beyond the window has no error term.

Select the unique lowest complete score on this grid. Combine its hold-up
and dwell times with the original timings in a two-by-two comparison.
In a separate sensitivity check, vary the allocation of that same total
time between hold-up and dwell. The six extra candidates bring the total
to 1,680 fold fits. The Python check uses Gauss–Legendre quadrature between
knots, two starting slopes for nonlinear least squares and bracketed roots.

For each control and sensitivity scenario, refit each
analyte's retention and width models on all 30 training programs. Check
the transfer to new gradients and repeats separately, including observed
and predicted resolution, full order and the unordered closest pair.
No repeat or held-out outcome enters the score or these fits.

### Retention law and fitting loss

Keep the same training folds and fix hold-up and inlet delay at 0.50 and
1.00 minutes. Cross linear solvent strength and quadratic retention with
log transport and detector-time loss. The quadratic convention is
`ln(k) = ln_k0 - slope * fraction + curvature * fraction^2`. A blank
curvature or second-moment support flag denotes an LSS model.

The Python check makes 168 independent fits, covering five training
folds and the full set of 30 training programs for each target and
combination. SciPy estimates all coefficients jointly. Three-point
finite differences with a relative step of `1e-6` check the analytical
sensitivities through the condition number and curvature standard error.
The check solves for each crossing by bracketing, then integrates the
width equation directly. It uses the same numeric tolerances as the
width check. Compare observations only after prediction. Keep all missing and unresolved targets and withhold
observed pair and order comparisons for incomplete panels. The same
16 new gradients and four repeats were examined during the timing
investigation, so these results are retrospective.

### Width and decision diagnostics

Refit the detector-time quadratic model in the same five folds and on all
training programs. Independently fit squared plate and floor contributions
by bounded least squares on log widths. Compare to the R profile solution
including the estimated standard error of the predicted width. The power
and pooled quadratic controls use the same calibration peaks. Widths and
times in `width-checks.csv` are in minutes. A zero floor selects the nested
plate model. The signal check uses SciPy half-prominence widths after
subtracting a line through the two endpoints. The sensitivity analysis
never replaces a training outcome.

## Rebuild the input tables

The optional extraction uses Python 3.11+ and NumPy for the UV windows. Download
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
"$WORK/oracle/bin/python" tools/chromatography/scouting/extract_uv.py \
  "$WORK/results.zip" "$WORK/input/uv-windows.csv"
cmp "$WORK/input/uv-windows.csv" inst/extdata/lc-scouting/uv-windows.csv
```
