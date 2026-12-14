# Measured MS1 separation

[ms-resolution.Rmd](ms-resolution.Rmd) renders a self-contained report and
exports one row per candidate and panel. [ms-resolution.py](ms-resolution.py)
checks the exported rows independently from the original centroid arrays.
The files exercise `measure_ms_separation()` on the Bruker MM8 run distributed
in [Bioconductor msdata](https://bioconductor.org/packages/msdata/) 0.53.1.

## Reproduce from the repository root

Use R with the package dependencies, xml2, knitr and rmarkdown installed,
plus Pandoc and Python 3. The two readers verify the SHA-256 of the input
before interpreting it. The raw file stays in the temporary directory.

```sh
WORK=$(mktemp -d)
export WORK
curl -fLsS \
  https://bioconductor.org/packages/3.24/data/experiment/src/contrib/msdata_0.53.1.tar.gz \
  -o "$WORK/msdata.tar.gz"
tar -xzf "$WORK/msdata.tar.gz" -C "$WORK" msdata/inst/microtofq/MM8.mzML
export INPUT="$WORK/msdata/inst/microtofq/MM8.mzML"
mkdir "$WORK/lib"
R CMD INSTALL --library="$WORK/lib" .
Rscript -e '
  work <- normalizePath(Sys.getenv("WORK"))
  .libPaths(c(file.path(work, "lib"), .libPaths()))
  rmarkdown::render(
    "tools/chromatography/ms-resolution.Rmd", output_dir = work,
    params = list(input = Sys.getenv("INPUT"), observed = file.path(work, "observed.csv"))
  )'
python3 -m venv "$WORK/oracle"
"$WORK/oracle/bin/python" -m pip install "pyteomics==5.0.2" numpy lxml psims
"$WORK/oracle/bin/python" tools/chromatography/ms-resolution.py \
  --input "$INPUT" --observed "$WORK/observed.csv"
```

Open `$WORK/ms-resolution.html` to inspect the half-height crossings and
apex contributors. The [seven observed rows](MM8-resolution.csv) are also
available here for comparison. The [reader comparison](../mzml/README.md) checks the
underlying spectra and scan links in more detail.

As a negative control, repeat the Python command with `--negative-control`.
It deliberately changes the reference width for the early peak. Expect a
nonzero exit and a mismatch for both panels that use that peak. The numerical
checks use absolute and relative tolerances of 2e-12 to allow for decimal
serialization and floating-point rounding. Identifiers, missing values and
pass decisions must agree exactly.

## Interpretation

Each extraction uses ±0.005 m/z and requires a prominence of 100 counts
above the higher endpoint. The selected windows are 0.94–1.02 minutes for
the early signal and empty control, and 1.034–1.069 minutes for the later
signals. A minimum resolution of 1.25 is an illustrative decision rule.

| Required m/z | Apex scans | Critical resolution | Decision |
| --- | --- | ---: | --- |
| 216.092, 198.187 | 174 and 187 | 1.3988 | Pass at 1.25, fail at 1.50 |
| 198.187, 126.039 | Both 187 | 0 | Fail |
| 216.092, 2000, 198.187 | 174, absent, 187 | Undefined | Fail |

The windows were selected after inspecting the trace. This exercise checks
the arithmetic and the distinction between zero and unavailable resolution.
It cannot validate a method, identify the ions or rule out saturation.

## Check LC method resource accounting

[method-resources.R](method-resources.R) reports the same constructed ternary
gradient in four representations. It varies absolute minutes versus segment
durations in seconds and mL/min versus µL/min. The gradient reverses direction
and changes flow, and each overhead phase has a different flow and mixture.

[method-resources.py](method-resources.py) calculates the reference directly
from the canonical inputs using the independent
[measure-methods kernel](https://github.com/JamesHWade/measure-methods/tree/335bbfe77fe7e9c84aad403318498075021f694c).
Run from the repository root with R, devtools, package dependencies and
Python 3.10 or later.

```sh
WORK=$(mktemp -d)
git clone https://github.com/JamesHWade/measure-methods.git "$WORK/methods"
git -C "$WORK/methods" checkout --detach 335bbfe77fe7e9c84aad403318498075021f694c
Rscript tools/chromatography/method-resources.R "$WORK/resources.json"
PYTHONPATH="$WORK/methods/src" python3 tools/chromatography/method-resources.py \
  "$WORK/resources.json"
```

The comparison checks all 48 phase and solvent rows, each channel total
and the four resource summaries. The cycle occupies 11.5 minutes, including
2.5 minutes of overhead. The 0.2-minute detector delay is recorded separately.
The numerical tolerances are 2e-12 absolute and relative in the reported
units. This checks the integration and unit conversions. It gives no evidence
about the delivery accuracy of an instrument.

## Check LC retention from known coefficients

With the checked-out package installed, run the following from the repository
root. Python uses only the standard library.

```sh
WORK=$(mktemp -d)
Rscript tools/chromatography/retention-time.R "$WORK/times.json"
python3 tools/chromatography/retention-time.py "$WORK/times.json"
```

The R capture covers 15 constructed programs and coefficient sets, including
a flat segment, near-flat ramps, changes of direction, a late crossing after
a reversal, an exact endpoint and right censoring. The Python reference uses
80-digit decimal arithmetic and 100 bisections of the acquisition window.
It checks status, time, an isolated detector shift and a negative control
that omits the dwell hold. The time comparison allows absolute and relative
tolerances of 2e-12 in minutes. The comparison checks transport arithmetic
under declared inputs. It does not measure instrument delays.
