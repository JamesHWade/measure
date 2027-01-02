# Mass-spectrometry backend evaluation and package boundary (v1)

This note records the reader/backend evaluation and package-boundary decision
for LC-MS, LC-MS/MS, and GC-MS support in `measure` (#53, #85).
See the [technique pack review](technique-pack-reuse-v1.md#mass-spectrometry)
for library import candidates and the checks on MassBank attribution.

## Candidate libraries evaluated

| Candidate | Ecosystem & license | Primary strengths | Dependencies & limits | Role in `measure` |
| --- | --- | --- | --- | --- |
| `xml2` | CRAN (MIT, libxml2) | Lightweight, cross-platform XML + XSD validation (`NONET`); already in `measure` `Suggests` | In-memory DOM; no numpress, mzXML, or vendor formats | **Core `measure`** mzML 1.1.0 reader/writer (`measure_read_mzml()`, `measure_write_mzml()`) |
| Pure-R NetCDF-3 (`readBin`) | Base R (zero deps) | Reads classic ASTM E2077 / AIA ANDI-MS (`.cdf` `CDF\x01`/`CDF\x02`) on every OS without C headers | Classic NetCDF-3 only; rejects NetCDF-4/HDF5 | **Core `measure`** ANDI-MS GC-MS/LC-MS reader (`measure_read_andi_ms()`) |
| `Spectra` + `MsBackendMzR` / `mzR` | Bioconductor ([Spectra](https://bioconductor.org/packages/release/bioc/html/Spectra.html) and [mzR](https://bioconductor.org/packages/release/bioc/html/mzR.html) both declare Artistic-2.0) | Full mzML, indexedmzML, numpress, mzXML, netCDF, on-disk lazy/paginated access | Heavy C++/Bioconductor/Boost/HDF5 toolchain. Check the bundled ProteoWizard code separately | **Optional `measure.ms` pack** backend, through `mzR`, for numpress, mzXML, and large on-disk runs. NetCDF-4 goes through `ncdf4` instead |
| `xcms` | Bioconductor (GPL >= 2) | Mature untargeted feature detection (`centWave`, `matchedFilter`), retention alignment (`obiwarp`), grouping | Pulls Bioconductor MS stack | **Optional `measure.ms` pack** backend for feature detection, through its functions that take plain vectors. `measure.ms` has its own retention alignment and uses `obiwarp` as an independent check |
| `pyOpenMS` | PyPI (BSD-3, OpenMS C++) | Broad MS algorithms, mzML/mzXML/TraML, feature/identification workflows | Large binary wheels; requires Python runtime via `reticulate` | **Independent check** of `measure.ms` feature detection, not a runtime dependency |
| `matchms` | PyPI (Apache-2.0) | MS/MS metadata harmonization, cosine, modified cosine, neutral-loss similarity | Python runtime; MS/MS library scoring only | **Independent check** of the library scores that `measure.ms` calculates in R, not a runtime dependency |
| `pyteomics` | PyPI (Apache-2.0) | Pure-Python mzML/mzXML decoding independent of ProteoWizard/R | Python runtime; in-memory XML | **Independent verification oracle** in `tools/mzml/` and `measure.ms`, not a required runtime dependency |

## Package boundary: core `measure` vs. `measure.ms`

- **Core `measure` (CRAN-safe, zero Bioconductor dependencies)** owns:
  - Bounded acquisition storage (`measure_acquisition()`), native v1 bundle I/O
    (`write_measure_acquisition()`, `read_measure_acquisition()`), and the
    optional `measure-ms-metadata` v1 sidecar (`measure_ms_metadata()`).
  - Lightweight, strict open-format I/O with explicit field-loss declarations:
    `measure_read_mzml()`, `measure_write_mzml()`, and `measure_read_andi_ms()`.
  - Explicit centroid extraction and MS1 evidence primitives:
    `measure_ms_trace()`, `measure_ms_targets()`, `measure_ms_coherence()`,
    `measure_ms_match_peaks()`, `measure_ms_separation()`,
    `measure_correspondence()`, and GC `measure_retention_index()`.
  - Vocabulary annotations (`psi-ms`, `chmo`, `ucum`, `qudt`, `prov`) and
    external parser conformance (`measure_parser_declaration()`,
    `check_measure_bundle()`).

- **[`measure.ms`](https://github.com/JamesHWade/measure.ms) technique pack** owns:
  - `mzR` and `ncdf4` readers for mzXML, numpress compression, stored
    chromatograms, NetCDF-4, and extraction from runs too large to load.
  - Profile centroiding, untargeted LC-MS and GC-MS feature detection with
    `xcms`, and retention alignment across runs.
  - Formula, adduct, and isotope-pattern calculation (`#99`), and MS/MS
    spectral-library scores.
  - Vendor conversion bridges and quantitative MRM/SRM workflows, which are not
    built yet.

`measure.ms` calculates library scores and retention alignment in R, so neither
needs Python or the `xcms` run classes. Its
[qualification notes](https://github.com/JamesHWade/measure.ms/blob/main/tools/qualification/README.md)
compare them with `matchms` and `obiwarp` on measured runs and record the
reasons for each choice.

## Security, resource budgets, and data ownership

All core MS readers enforce:

1. **Local regular files only:** URLs (`http://`, `file://`, etc.) and
   non-regular files are rejected before reading; XML parsing always runs with
   `options = "NONET"` and rejects `<!DOCTYPE` declarations and NUL bytes.
2. **Explicit byte and point budgets:** `max_bytes` (default 64 MiB for file
   readers, 100 MiB cumulative for native bundles) and a 10,000,000-centroid
   ceiling bound in-memory decoding.
3. **No untrusted deserialization or code execution:** Readers parse only
   declared binary/XML/DCF/CSV structures; no Python pickles, arbitrary file
   paths from manifests, or remote schema URLs are evaluated.
4. **Explicit provenance and omissions:** Every reader records the input
   SHA-256 digest and attaches a `measure_parser_declaration()` listing omitted
   fields and assumptions. Neither file import nor MS1 mass matching asserts
   chemical identity.
