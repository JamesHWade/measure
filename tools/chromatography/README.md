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
