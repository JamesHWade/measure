# Reproduce the measured LC comparison

Run from the repository root with the package's development dependencies,
Pandoc and Python 3.12. The guide works offline with the two packaged CSVs.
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
```

Open `$WORK/howto-lc-retention.html` to inspect the split, assumptions and
errors. The CSV comes from that same render. It has one row per target
and injection, including observations withheld from estimation. In CI
both files are in the `lc-retention` artifact.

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
```
