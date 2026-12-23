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
"$WORK/oracle/bin/python" tools/chromatography/scouting/verify_benchmark.py \
  inst/extdata/lc-scouting "$WORK"
"$WORK/oracle/bin/python" tools/chromatography/scouting/verify_neighbors.py \
  inst/extdata/lc-scouting "$WORK"
```

Start with `$WORK/lc-separation.html`. It works through Experiments 124
and 187 and links to the analyses in the same directory. The report
checks the tutorial's resolutions against `width-swaps.csv` and verifies
that the two width models give different decisions for Experiment 187.

Read `howto-lc-retention.html` for the training split and initial errors.
Then compare the timing assumptions in `howto-lc-timing.html` and the
retention laws and losses in `howto-lc-models.html`. Next,
`howto-lc-widths.html` checks the UV traces and compares the predictions
with Neue-Kuss and MoSeS. `howto-lc-review.html` looks at the measured
decisions again, this time with unnamed neighbors and full cycle times.
The `lc-retention` CI artifact includes all six guides and the tables below.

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
| `benchmark-peaks.csv` | 1,400 | Ten methods on 140 transfer targets each, with prediction status, absolute errors in seconds and a common subset flag |
| `benchmark-panels.csv` | 200 | Critical resolution, order and critical pair on 20 runs for each method |
| `benchmark-scores.csv` | 20 | Coverage, full and matched mean absolute errors in seconds, with repeats scored separately |
| `neighbor-review.csv` | 50 | Closest unnamed neighbor, archived critical resolution and the decision with and without neighbors |
| `neighbor-widths.csv` | 150 | Neighbor resolution and decision with unnamed widths multiplied by 0.8, 1 and 1.25 |
| `cycle-times.csv` | 19 | Gradient length and time to the next start, in minutes, for consecutive experiments |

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
establish instrument feasibility or separate wash, equilibration and
injection times. `cycle-times.csv` gives their combined cost.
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

### Unassigned neighbors and cycle times

`neighbor-review.csv` applies the target-only rule and then requires a
resolution of at least 1.5 from every unnamed feature next to a target.
Unnamed times and widths come from the 240–280 nm signal, measured above a
line joining the ends of the study's integration window. Target times and
widths are the archived values. The target-only decisions must match
`decisions.csv`.

The Python check searches outward from each target for its nearest feature
on both sides, where R sorts one merged list. It remeasures the features
inside the four packaged signals with SciPy. A feature hidden under a
target has no row in `features.csv`, so neither calculation can flag it.

Cycle times are the differences between start times of consecutively
numbered experiments. Starts are recorded to the minute, and a difference
includes any pause between the two runs.

## External comparators

The width guide loads `comparators.csv` for offline rendering. The CI
check refits both fixed-clock controls, validates the six archived
simulator outputs against their time windows and minimum widths and
independently rescores all ten methods. Running PyTorch is optional.

The control uses the [Neue–Kuss equation and bounds](https://gitlab.com/aspuru-guzik-group/self-driving-lab/instruments/moses/-/blob/f8aaa937591548dacf8b669657bc4d7dfb4a997a/src/moses/simulator/retention_models.py#L120-168)
from MoSeS. For solvent fraction `p`, use
`ln(k) = a + 2 ln(1 + c p) - b p / (1 + c p)`.
Start at `(5, 15, c)` for `c` equal to 0.5, 2 and 5. Fit log transport,
then refine in minutes and keep the lowest training loss. Require interior
coefficients and check Jacobian conditioning. As with the R quadratic,
set hold-up to 0.5 minutes and dwell to 1 minute. Fit both width choices
to the same 187 assigned peaks.

### Optional upstream refits

Use a separate environment. The reference run used Python 3.12 on Apple
silicon with the numerical dependencies below. Each refit may take
several minutes. The wrapper calls the original `Simulator.from_data()`
and `calculate_peak()`. It counts optimizer exit messages without
changing any inputs or results. The upstream code tries several starts
and selects by loss. Abnormal exits include discarded attempts and do
not identify which fitted components converged.

Use the 30 training programs in order, with seven positions in the
source target order. Supply NaN for unassigned times and widths. Unit
areas fill the required amplitude field, which enters neither objective.
Start every candidate from scratch with seed 271, a 0.1 m column and the
upstream iteration limits. Pass the recorded program, its end time and
0.4 mL/min flow. Convert predicted Gaussian sigma to FWHM by multiplying
by `sqrt(8 ln(2))`. A finer grid requires a fresh fit.

```sh
python3 -m venv "$WORK/upstream"
UP="$WORK/upstream/bin/python"
"$UP" -m pip install numpy==2.5.5 scipy==1.18.1 pandas==3.1.2 torch==2.15.0 \
  pybaselines==1.2.1 bidict==0.24.1 obonet==1.4.0 IsoSpecPy==2.6.1 pysmiles==2.1.1 \
  'git+https://gitlab.com/aspuru-guzik-group/self-driving-lab/instruments/moses.git@f8aaa937591548dacf8b669657bc4d7dfb4a997a'
export OMP_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1 MKL_NUM_THREADS=1 VECLIB_MAXIMUM_THREADS=1
SCOUT=tools/chromatography/scouting
INPUT=inst/extdata/lc-scouting
"$WORK/oracle/bin/python" "$SCOUT/benchmark_nk.py" "$INPUT" "$WORK/comparators.csv"
for law in linear quadratic neue-kuss; do
  for step in 0.01 0.002; do
    prefix="$WORK/$law-$step"
    "$UP" "$SCOUT/benchmark_moses.py" "$INPUT" "$prefix.csv" "$law" "$step" > "$prefix.log" &&
      tail -n +2 "$prefix.csv" >> "$WORK/comparators.csv" || exit 1
  done
done
```

Compare by `candidate_id`, `run_id` and `analyte_id`. Optimization may
vary with platform and library versions. To score a new run, replace
only the copy of `comparators.csv` in the temporary installed package
under `$WORK/lib/measure/extdata/lc-scouting`. Render again and run
`verify_benchmark.py` with that directory as the data argument.

The reference fits gave the following solver diagnostics. Invalid
times include all 140 transfer positions per case, even unassigned
targets. One of the linear failures was an unassigned peak.

| Upstream law | Step (min) | Abnormal exits / calls | Invalid times |
| --- | ---: | ---: | ---: |
| Linear | 0.010 | 63 / 262 | 0 |
| Linear | 0.002 | 38 / 146 | 3 |
| Quadratic | 0.010 | 46 / 175 | 0 |
| Quadratic | 0.002 | 95 / 465 | 1 |
| Neue–Kuss | 0.010 | 212 / 465 | 0 |
| Neue–Kuss | 0.002 | 214 / 378 | 0 |

## Rebuild the input tables

The optional extraction uses Python 3.11+ and NumPy for the UV signals. Download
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
"$WORK/oracle/bin/python" tools/chromatography/scouting/extract_features.py \
  "$WORK/results.zip" "$WORK/input"
for file in features early-uv run-times; do
  cmp "$WORK/input/$file.csv" "inst/extdata/lc-scouting/$file.csv"
done
```
