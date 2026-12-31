# mzML reader and writer qualification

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

Repeat the negative control with `--negative-coherence-control` in place
of `--negative-control` to change the first anchor width in memory. Check
that the report identifies `coherence[0].summary[0].fwhm` as the mismatch.

The R command loads the newly installed `measure` package from `LIB`; it does
not use `devtools::load_all()`.  The Python environment contains
`pyteomics==5.0.2`, NumPy, lxml and psims.  If the repository package has
additional local dependencies, install those before `R CMD INSTALL` in the
usual project-specific way.

## Verify an outbound file

Continue in the same shell with the installed package and Python environment
from the steps above. Use Python 3.12 and a new output directory for each run.
The [HUPO-PSI schema](https://raw.githubusercontent.com/HUPO-PSI/mzML/47c499dad822c63e86c0c2d030ccfffa9f6c28f5/schema/schema_1.1/mzML1.1.0.xsd)
is pinned by SHA-256 in R and Python. Neither tool follows schema URLs
inside the mzML file.

```sh
XSD="$WORK/mzML1.1.0.xsd"
curl -fLsS -o "$XSD" \
  https://raw.githubusercontent.com/HUPO-PSI/mzML/47c499dad822c63e86c0c2d030ccfffa9f6c28f5/schema/schema_1.1/mzML1.1.0.xsd
export R_LIBS="$LIB${R_LIBS:+:$R_LIBS}"
for case in synthetic mm8; do
  source=inst/extdata/centroid-ms1.mzML
  if [ "$case" = mm8 ]; then source="$INPUT"; fi
  output="$RUN/$case.mzML"
  Rscript tools/mzml/export.R "$case" "$source" "$output" "$XSD"
  "$WORK/oracle/bin/python" tools/mzml/verify_export.py --case "$case" \
    --input "$source" --output "$output" --schema "$XSD" \
    --report "$RUN/$case.json"
done
```

The R script checks the complete reopened scan table, units and new file
digest. Pyteomics 5.0.2 decodes both original and exported bytes. The
comparison requires exact equality of the decoded arrays and binary64 start
times, spectrum IDs and indices, scan order, polarity, MS level and units.
The XML checks resolve the sample and conversion references and compare
experimental IDs and the original file digest. The JSON report records the
software versions and digests. As a control, the verifier changes the first
m/z in memory. The altered document must still pass the schema and fail
the numerical comparison at that scan.

| Source | Spectra | Centroids | Arrays matched exactly | Control detected |
| --- | ---: | ---: | ---: | --- |
| Bundled example, seconds | 5 | 9 | 10 | `scan=11` |
| MM8, minutes | 198 | 298,157 | 396 | `scan=1` |

CI runs the bundled case against the installed package. MM8 is a separate
measured check. Both sources contain acquired, positive centroid MS1 spectra.
R tests also cover negative polarity, acquired-empty spectra and rejection
of missing scans or known saturation. See the [field mapping](../../vignettes/acquisition-ms.Rmd#which-format-should-i-share)
for omissions and the native alternative.

## What OpenMS keeps from an exported file

This check answers one question in one direction: what does
[OpenMS](https://openms.de) hold after it opens a file from
`measure_write_mzml()`? It does not test files that OpenMS writes.

`export_openms.R` writes two streams and records what R held.
`openms_fields.py` opens both files in pyOpenMS 3.6.0 and compares every field.
Continue in the same shell as above.

```sh
"$WORK/oracle/bin/python" -m pip install "pyopenms==3.6.0"
Rscript tools/mzml/export_openms.R "$XSD" "$RUN/openms"
"$WORK/oracle/bin/python" tools/mzml/openms_fields.py "$RUN/openms" \
  --expected tools/mzml/openms-fields.csv
```

[openms-fields.csv](openms-fields.csv) is the script's output. CI runs both
steps on the installed package and fails if any status changes. The `seconds`
stream is the bundled example. The `minutes` stream is constructed. It has an
empty scan, a scan time that steps back, unsorted and repeated m/z, and counts
that need more than 24 bits.

| Status | Meaning |
| --- | --- |
| exact | OpenMS holds the same value. |
| converted | OpenMS holds minutes multiplied by 60. |
| sorted | OpenMS holds the same points, ordered by m/z. |
| rounded | OpenMS holds the nearest 32-bit float. |
| changed | OpenMS holds something else. |
| not read | The file has the value. OpenMS does not hold it. |
| not exported | measure had the information and left it out of the file. |
| not present | This stream has no such value. |
| refused | measure stops before it writes a file. |

Four results need care in an OpenMS workflow:

- **Point order.** OpenMS sorts each scan by m/z when it loads the file. Point
  indices from R then refer to different points. To keep the order, call
  `setSortSpectraByMZ(False)` on the `PeakFileOptions` before loading.
- **Intensity.** OpenMS stores intensity as a 32-bit float. Whole counts are
  exact up to 16,777,216. Above that they can round: 16,777,217 becomes
  16,777,216. m/z keeps all 64 bits.
- **Units.** OpenMS holds retention time in seconds and does not record the
  original unit. It does not hold the m/z or intensity unit.
- **Software.** OpenMS shows the name as "data processing software". The
  measure version and the conversion step are kept.

Injection, channel, stream and source IDs and the source digest arrive as
metadata on the experiment, named `measure:injection_id` and so on. As a
control, the script raises one recorded m/z by the smallest possible step and
requires only the m/z rows to change.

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

## Which ions follow the anchor peak?

The same capture also checks two exploratory windows selected after inspecting
MM8. For each declared target, sum raw positive MS1 counts within ±0.005 m/z.
Use the higher endpoint as a constant baseline. A single peak must rise at
least 100 counts above that level. Compare the sampled traces after subtracting
their respective baselines and clipping negative differences to zero. Require
a cosine of at least 0.9 and an absolute apex offset of at most 0.006 minutes.
These choices illustrate the decision rule. They have no established error
rate for this mixture.

| Window (min) | Target (m/z) | Observation | Decision |
| --- | ---: | --- | --- |
| 0.94–1.02 | 216.092 | Anchor at scan 174, FWHM 0.037338 min | Keep |
| | 191.018 | Same apex scan, cosine 0.4572 | Exclude |
| | 148.066 | Two local maxima | Exclude |
| | 2000 | No contributors | Exclude |
| 1.034–1.069 | 198.187 | Anchor at scan 187, FWHM 0.024021 min | Keep |
| | 126.039 | Same apex scan, cosine 0.9142 | Keep |
| | 144.050 | Same apex scan, cosine 0.8231 | Exclude |

The second reduced spectrum contains 326 and 1,295 counts at the two
declared target coordinates. The original scan retains all its centroids.
No compound assignments or saturation assessments are available. A passing
comparison indicates similar sampled signals in this window. It cannot
establish that both ions came from one molecule.

The oracle compares 77 target-by-scan rows, including empty windows and
one-based contributor indices. It recomputes endpoint levels, maxima,
crossings, cosines and decisions from the Pyteomics arrays. The comparison
requires exact identifiers, indices, ordering, statuses and missingness.
The relative and absolute tolerances for numerical coherence fields are
both `2e-12`.

A separate [two-run test](../../tests/testthat/test-ms-tracking.R) uses a
synthetic mixture with one common anchor and different companion ions.
When the first two features swap order and the signals increase tenfold,
the matched pairs have cosine 1 and the other pairs have cosine 0.2.
The third feature has no match in the second run and its area stays missing.

## LC-MS/MS, indexed mzML, and mixed-mode qualification

`qualify_ms2.R` and `oracle_ms2.py` verify `measure_read_mzml()` (default
`profile = "general"`) on `<indexedmzML>`, `<referenceableParamGroupRef>`,
mixed polarities, profile retention, MS1/MS2/MS3 scans, and extracted
`measure_ms_metadata()` precursor tables against Pyteomics 5.0.2, with
native bundle round-trip and `check_measure_bundle()` validation.

```sh
Rscript tools/mzml/qualify_ms2.R inst/extdata/lc-ms2-mixed.mzML \
  "$RUN/lc-ms2-mixed.json" "$XSD" "$LIB"
"$WORK/oracle/bin/python" tools/mzml/oracle_ms2.py \
  --input inst/extdata/lc-ms2-mixed.mzML \
  --capture "$RUN/lc-ms2-mixed.json" \
  --report "$RUN/lc-ms2-mixed-report.json"

for rel in iontrap/extracted.mzML microtofq/MSMSpos20_6.mzML; do
  base=$(basename "$rel" .mzML)
  Rscript tools/mzml/qualify_ms2.R "$WORK/msdata/inst/$rel" \
    "$RUN/$base.json" "$XSD" "$LIB"
  "$WORK/oracle/bin/python" tools/mzml/oracle_ms2.py \
    --input "$WORK/msdata/inst/$rel" \
    --capture "$RUN/$base.json" \
    --report "$RUN/$base-report.json"
done
```

Pass `--negative-control` to `oracle_ms2.py` to perturb a captured precursor
m/z or collision energy and verify non-zero exit status.

| Source | Format | Spectra | MS levels | Points | Arrays exact | Precursors matched | Source SHA-256 (prefix) |
| --- | --- | ---: | --- | ---: | ---: | ---: | --- |
| `inst/extdata/lc-ms2-mixed.mzML` | `indexedmzML` 1.1.0 | 4 | 1, 2 (pos+neg, centroid+profile) | 8 | 8 | 1 | `589a23ee5625` |
| `msdata` `iontrap/extracted.mzML` | `indexedmzML` 1.1.0 | 144 | 1, 2, 3 (undeclared rep.) | 159,214 | 288 | 44 | `a39ac1a87cc7` |
| `msdata` `microtofq/MSMSpos20_6.mzML` | `mzML` 1.1.0 | 1,973 | 1, 2 (centroid, 982 empty zlib) | 505,730 | 3,946 | 1,612 | `ce4557c136a2` |

Note that `MSMSpos20_6.mzML` is a broadband CID run that encodes
`selected ion m/z = 0`; `measure_read_mzml()` stores `NA_real_` for
`selected_ion_mz`, preserves `collision_energy = 20 eV` and activation method,
and records the broadband assumption in `measure_parser()`.

## GC-MS ANDI-MS NetCDF-3 qualification

`qualify_gcms.R` and `oracle_gcms.py` verify the pure-R `measure_read_andi_ms()`
reader against `scipy.io.netcdf_file` on bundled `inst/extdata/gcms-ei.cdf`
and measured Bioconductor GC-MS EI archives (`gcspikelite` 1.52.0 LGPL and
`metaMSdata` 1.50.0 GPL >= 2):

```sh
"$WORK/oracle/bin/python" -m pip install scipy
curl -fLsS \
  https://bioconductor.org/packages/3.24/data/experiment/src/contrib/gcspikelite_1.52.0.tar.gz \
  -o "$WORK/gcspikelite.tar.gz"
tar -xzf "$WORK/gcspikelite.tar.gz" -C "$WORK"

Rscript tools/mzml/qualify_gcms.R inst/extdata/gcms-ei.cdf \
  "$RUN/gcms-ei.json" "$LIB"
"$WORK/oracle/bin/python" tools/mzml/oracle_gcms.py \
  --input inst/extdata/gcms-ei.cdf \
  --capture "$RUN/gcms-ei.json" \
  --report "$RUN/gcms-ei-report.json"

Rscript tools/mzml/qualify_gcms.R "$WORK/gcspikelite/data/0709_468.CDF" \
  "$RUN/0709_468.json" "$LIB"
"$WORK/oracle/bin/python" tools/mzml/oracle_gcms.py \
  --input "$WORK/gcspikelite/data/0709_468.CDF" \
  --capture "$RUN/0709_468.json" \
  --report "$RUN/0709_468-report.json"
```

| Source | Layout & types | Spectra | Points | Arrays exact (SHA-256) | Max TIC / XIC error | Source SHA-256 (prefix) |
| --- | --- | ---: | ---: | ---: | ---: | --- |
| `inst/extdata/gcms-ei.cdf` | NetCDF-3 v1, 2 record vars (`f4`/`f4`) | 8 | 17 | 16 | `0.0` / `0.0` | `2859fd4f115b` |
| `gcspikelite` `0709_468.CDF` | NetCDF-3 v1, 3 record vars (`f4`/`f4`) | 3,238 | 508,641 | 6,476 | `0.0` / `0.0` | `0e863147bae3` |
| `metaMSdata` `STDmix_GC_01.CDF` | NetCDF-3 v1, 2 record vars (`f8`/`i4`) | 10,136 | 3,004,471 | 20,272 | `0.0` / `0.0` | `b0eba20810a8` |

Pass `--negative-control` to `oracle_gcms.py` to alter a captured array digest
and confirm non-zero exit status. CI runs both bundled synthetic checks
(`lc-ms2-mixed.mzML` and `gcms-ei.cdf`, plus negative controls) alongside the
existing mzML export verification.
