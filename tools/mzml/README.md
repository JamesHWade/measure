# mzML reader qualification

This comparison checks the installed `measure::measure_read_mzml()` on
the Bioconductor `msdata` `MM8.mzML` run.  The R producer reads the file with
the declared identifiers, then extracts a positive MS1 TIC and the closed XIC
window `[216.087, 216.097]`.  `oracle.py` independently decodes every spectrum
with Pyteomics and checks both decoded arrays exactly, scan metadata, retention
time units, one-based flattened `.source_rows`, trace contributor links, the
source SHA-256, and independently summed TIC/XIC values.

The original mzML, R capture (which contains decoded arrays), and comparison
report belong in a temporary run directory and are not repository fixtures.
The concise actual per-scan result is [MM8-per-scan.csv](MM8-per-scan.csv).

## Re-run

The following uses a temporary working directory and retrieves the frozen
Bioconductor source archive.  Run it from the repository root with the R package dependencies and xml2 installed.

```sh
WORK=$(mktemp -d)
curl -fLsS \
  https://bioconductor.org/packages/3.24/data/experiment/src/contrib/msdata_0.53.1.tar.gz \
  -o "$WORK/msdata.tar.gz"
tar -xzf "$WORK/msdata.tar.gz" -C "$WORK"

python3 -m venv "$WORK/oracle"
"$WORK/oracle/bin/python" -m pip install \
  "pyteomics==5.0.2" numpy lxml psims

LIB="$WORK/measure-library"
mkdir -p "$LIB"
R CMD INSTALL --library="$LIB" .
INPUT="$WORK/msdata/inst/microtofq/MM8.mzML"
RUN="$WORK/mzml-run"

mkdir -p "$RUN"
Rscript tools/mzml/qualify.R "$INPUT" "$RUN/measure-capture.json" "$LIB"
"$WORK/oracle/bin/python" tools/mzml/oracle.py \
  --input "$INPUT" \
  --capture "$RUN/measure-capture.json" \
  --csv tools/mzml/MM8-per-scan.csv \
  --report "$RUN/comparison.json"
```

The oracle also has a deliberate negative-control mode.  It changes one
captured m/z value in memory, so a zero exit status is unexpected:

```sh
if "$WORK/oracle/bin/python" tools/mzml/oracle.py \
  --input "$INPUT" \
  --capture "$RUN/measure-capture.json" \
  --csv "$RUN/negative-control.csv" \
  --report "$RUN/negative-control.json" \
  --negative-control; then
  echo "negative control unexpectedly passed" >&2
  exit 1
fi
```

The R command loads the newly installed `measure` package from `LIB`; it does
not use `devtools::load_all()`.  The Python environment contains
`pyteomics==5.0.2`, NumPy, lxml and psims.  If the repository package has
additional local dependencies, install those before `R CMD INSTALL` in the
usual project-specific way.

## Findings for MM8

The run contains 198 positive centroid MS1 spectra and 298,157 decoded
centroids.  Retention times are in minutes, spectrum IDs are `scan=1` through
`scan=198`, and the source SHA-256 is
`6bbe5aed4aa800f9d8b46d125760f832d7f5f38ef455251dff265fc208e16ad0`.

The independent sums are TIC `15,914,791` and XIC `149,578` from 37 points in
the requested window.  The generated CSV records per-scan TIC, XIC,
contributor counts, and absolute/relative errors.  A successful oracle run
reports exact equality for all 396 decoded arrays and all contributor links;
the maximum TIC and XIC absolute errors are zero for this integer-count run.

## What the reader preserves

| Source | Native representation |
| --- | --- |
| Spectrum ID and zero-based index | Both scan IDs retain the source string. The scan index starts at one. |
| Scan start time, polarity and MS level | Original minutes, positive polarity and MS1 on all 198 scans. |
| Zlib-compressed binary32 m/z and count arrays | Numeric values in original order, with one-based point links and cumulative source ordinals. |
| Reported TIC and base peak | Omitted. Both readers sum the same decoded centroids independently. |
| Saturation | Unknown. A finite sum gives no assurance against saturation. |
| Vendor configuration, processing history, auxiliary metadata | Retain the original file. The native parser declaration records omissions, assumptions and source digest. |

The exploratory 0.94–1.02 minute window contains scans 168–181. The
raw trapezoid sum over their sampled times is 724.0986745 count-minutes.
The apex at 0.978433 minutes is point 187 in scan 174, with 14,936 counts.
The window was selected after inspection. It covers part of the peak and
does not establish identity or validate instrument response.
