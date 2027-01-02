# Choosing software for the five measurement packs

Keep the original R code MIT. Start with existing readers for mass spectra
and diffraction files. Use independent implementations to check SEC fits,
thermal events and NMR integration before adding another runtime dependency.

This review covers the five public packs on January 2, 2027. The linked
revisions identify the code examined. New checks used synthetic XRDML,
thermal, SEC and qNMR inputs and six published MassBank records.
Other numerical results come from the linked qualification records.
The [LC-DAD evaluation](dad-backend-boundary-v1.md) illustrates how to
compare engines on the same measurements before choosing one.
In the source repository, `tools/technique-pack-reuse.Rmd` reproduces the
diffraction, thermal and calibration plots from the synthetic inputs.

| Pack | First comparison to run next | Decision it informs |
| --- | --- | --- |
| [MS](#mass-spectrometry) | Read the same MGF and MSP files through Bioconductor and matchms. | Can two small adapters replace new parsers? |
| [XRD](#powder-diffraction) | Compare rxylib and FAIRmat on a measured XRDML export. | Which metadata must we recover separately? |
| [Thermal](#thermal-analysis) | Check TRIOS step boundaries, then compare mass loss on one TGA segment. | Which import and mass conventions are transferable? |
| [SEC](#size-exclusion-chromatography) | Compare OpenMALS on the same angle selection and detector calibration. | Does a discrepancy start in concentration or in the fit? |
| [NMR](#proton-nmr) | Compare two integrations on the same ppm grid before calculating purity. | How much does baseline choice change the result? |

## Mass spectrometry

[measure.ms](https://github.com/JamesHWade/measure.ms/blob/89c36dac621ac590c9c29715c1fb14117ebc729c/DESCRIPTION) already delegates feature
detection to [xcms](https://doi.org/10.18129/B9.bioc.xcms), file access
to [mzR](https://doi.org/10.18129/B9.bioc.mzR) and
[ncdf4](https://cran.r-project.org/package=ncdf4), and isotope work to
[enviPat](https://cran.r-project.org/package=enviPat). Its
[comparisons](https://github.com/JamesHWade/measure.ms/blob/89c36dac621ac590c9c29715c1fb14117ebc729c/tools/qualification/README.md) support
keeping the R library scores. On 120 measured spectra the largest score
difference from [matchms](https://doi.org/10.21105/joss.02411) 1.0.0
([Apache-2.0](https://github.com/matchms/matchms/blob/02b738133e1af2d7a24d96ae2b643df4771e2ed5/LICENSE)) was 1e-15. The comparison used exact
matching on neutral losses. A greedy assignment can pair different peaks.

In a methods report, use the [xcms citation file](https://github.com/bioc/xcms/blob/c0168a409bc28aa5f942f27948a45b4f7e66bc48/inst/CITATION)
to select the paper for the algorithm used. The [mzR citation file](https://github.com/bioc/mzR/blob/a0b65af95d03797e59b49f451d09853612be906c/inst/CITATION)
also credits ProteoWizard. Check the installed versions when reporting a run.

For [library import](https://github.com/JamesHWade/measure.ms/issues/13),
try [MsBackendMgf 1.22.0](https://doi.org/10.18129/B9.bioc.MsBackendMgf)
and [MsBackendMsp 1.18.0](https://doi.org/10.18129/B9.bioc.MsBackendMsp)
first. Both are Artistic-2.0. Compare the records before and after conversion
to [the scoring input](https://github.com/JamesHWade/measure.ms/blob/89c36dac621ac590c9c29715c1fb14117ebc729c/R/match.R). Require exact
identifiers and peak counts. Check precursor, adduct, polarity, collision
energy and missing fields. Include duplicate names and multiple collision
energies. Set numerical tolerances from the input precision. Keep matchms
as a separate reader and record fields that either reader changes or drops.

**Data check.** All 50 peak pairs in the [six bundled spectra](https://github.com/JamesHWade/measure.ms/blob/89c36dac621ac590c9c29715c1fb14117ebc729c/inst/extdata/README.md)
matched [MassBank at a35b088](https://github.com/MassBank/MassBank-data/tree/a35b0885ace0b48a497650695c31893d10a3b032)
in source order, allowing half a unit in the fourth decimal of m/z and
requiring equal intensity. All six records specify CC BY. Keep the
[BGC Munich](https://github.com/MassBank/MassBank-data/blob/a35b0885ace0b48a497650695c31893d10a3b032/BGC_Munich/MSBNK-BGC_Munich-RP001001.txt) and
[Antwerp](https://github.com/MassBank/MassBank-data/blob/a35b0885ace0b48a497650695c31893d10a3b032/Antwerp_Univ/MSBNK-Antwerp_Univ-METOX_P100902_F638.txt)
credits, accessions and change notes. Check the
[license field](https://massbank.github.io/MassBank-documentation/MassBankRecordFormat.html)
on every new record. Other entries can carry different terms.

## Powder diffraction

[measure.xrd](https://github.com/JamesHWade/measure.xrd/blob/15faa96cb3f251866689b0d9525b4d96fa222384/tools/nist/README.md) has measured
position checks on 40 NIST scans. Preserve the reported silicon profile
miss. Line widths and phase fractions need separate evidence.

**Comparison run.** [Kreutzer and Friedrich’s rxylib 0.2.14](https://doi.org/10.32614/CRAN.package.rxylib)
is a candidate for decoding arrays. Its [package terms](https://github.com/cran/rxylib/blob/7a712953e6ce1eb65c32cc1c1c6a95db0ae16d83/DESCRIPTION)
list GPL-3 or LGPL-2.1. Its [XRDML implementation](https://github.com/cran/rxylib/blob/7a712953e6ce1eb65c32cc1c1c6a95db0ae16d83/src/xylib/xrdml.cpp)
carries an LGPL-2.1 header. Evaluate it through its R API.

Each ring falls on its input dot. In this synthetic XRDML scan,
`read_xyData(metaData = TRUE)` recovered the angles and counts exactly.

![Synthetic XRDML scan. All three reader markers coincide with the input at 10, 40 and 20 counts for 10, 11 and 12 degrees 2θ.](figures/reuse-xrd-1.png)

Both metadata tables were empty. Changing only `commonCountingTime` from
2 to 4 seconds, changing only `kAlpha1` from 1.5406 to 1.789 Å, or
omitting `usedWavelength` produced
identical R objects. Require an explicit source for counting time before
converting counts to rates and for wavelength before calculating spacings.
Test a complete instrument export next.

* Compare [Kapoor and colleagues’ FAIRmat readers](https://github.com/FAIRmat-NFDI/readers-xrd/blob/a534bbc9309e4ab4a639da2f81286bc64724a3c5/src/fairmat_readers_xrd/readers.py#L140-L237)
  with a core reader for [import work](https://github.com/JamesHWade/measure/issues/58).
  Start with XRDML. Compare scan order, axis units, intensity, counting
  time and whether the wavelength came from the instrument. The
  [RAW4 module](https://github.com/FAIRmat-NFDI/readers-xrd/blob/a534bbc9309e4ab4a639da2f81286bc64724a3c5/src/fairmat_readers_xrd/bruker_raw_parser.py#L158-L192) can substitute reference wavelengths.
  Distinguish substitutions from recorded values. The project carries
  [Apache-2.0](https://github.com/FAIRmat-NFDI/readers-xrd/blob/a534bbc9309e4ab4a639da2f81286bc64724a3c5/LICENSE) while the [RAW4 file header](https://github.com/FAIRmat-NFDI/readers-xrd/blob/a534bbc9309e4ab4a639da2f81286bc64724a3c5/src/fairmat_readers_xrd/bruker_raw_parser.py#L1-L13)
  says MIT. Check file provenance and imported helpers before reusing code.
* For [profile work](https://github.com/JamesHWade/measure/issues/56),
  compare fit results externally with [GSAS-II, Toby and Von Dreele](https://doi.org/10.1107/S0021889813003531).
  Match doublet wavelengths, intensity ratio, background, width units and
  [axial divergence model](https://doi.org/10.1107/S0021889894004218).
  A [separate license](https://github.com/AdvancedPhotonSource/GSAS-II/blob/dba7ffb13acc41c1d2d8d054c3c0351710fb7b93/LICENSE#L7-L43) requires acknowledgment and
  imposes conditions on distributing modified code and binaries. Keep
  GSAS-II outside the pack.

Keep the [NIST source notices](https://github.com/JamesHWade/measure.xrd/blob/15faa96cb3f251866689b0d9525b4d96fa222384/inst/COPYRIGHTS),
original digests, changes and dataset DOIs with each example. Check the
[NIST terms](https://www.nist.gov/open/license) for each specific product.

## Thermal analysis

[measure.thermal](https://github.com/JamesHWade/measure.thermal/blob/e52449482bbc97dc8d2b73c05219171aa5d563d1/tools/qualify-dsc-melt.R) checks
one DSC melting peak and its enthalpy against six TRIOS evaluations.

**Comparison run.** [Windecker and Golding’s mixchar 0.1.0](https://doi.org/10.32614/CRAN.package.mixchar)
([MIT](https://github.com/cran/mixchar/blob/63a795566d84215d2f58c189c51ff5cc4b568068/DESCRIPTION)) provides a useful TGA derivative
comparison. Both synthetic traces start at 10 mg and lose 0.1 mg per reading.
Compare the rings and triangles at the same mass. On the left, the triangles
shift to the right. On the finer grid, only one triangle remains.

![Synthetic mass falls 0.1 mg per reading. Kelvin input shifts the coarse grid right by 0.15 °C. On the fine grid only one kelvin result remains, at 20.55 °C, versus five Celsius results.](figures/reuse-thermal-1.png)

For 20 to 23 °C in 1 °C steps, [`process()`](https://github.com/cran/mixchar/blob/63a795566d84215d2f58c189c51ff5cc4b568068/R/process.R)
gave the expected fractional loss rate of 0.01 per °C. Passing the same
temperatures as kelvin by adding 273.15 shifted its reported temperatures
by +0.15 °C, outside the preset absolute tolerance of 1e-10 °C. From 20 to
21 °C in 0.2 °C steps, the Celsius input yielded five derivative rows
and the kelvin input yielded one. The function subtracts 273 and, when
the first converted value is fractional, drops duplicates by rounded
temperature. Preserve the original grid and test equivalent units in the
pack. Use mixchar only for comparisons with matched preprocessing.

Two MIT projects offer import checks.

* [Sebastian Rejman’s pyTGA 0.3.0](https://github.com/MyonicS/pyTGA/blob/4b384698e3d9aa9f20ec6cae808d8a9209fc68d4/pyproject.toml) ([license](https://github.com/MyonicS/pyTGA/blob/4b384698e3d9aa9f20ec6cae808d8a9209fc68d4/LICENSE))
  reads [TRIOS text](https://github.com/MyonicS/pyTGA/blob/4b384698e3d9aa9f20ec6cae808d8a9209fc68d4/pyTGA/pyTGA.py#L706-L782). It takes the first step and
  parses the rest as one table. For [the DSC text reader](https://github.com/JamesHWade/measure/issues/378),
  test two steps, rounded duplicate times and a missing sample interval.
  Use the reader to compare headers and units only where the formats agree.
  For [TGA](https://github.com/JamesHWade/measure/issues/52), compare
  start mass, interval loss and final residue on a known segment. Record
  the actual version alongside the [requested citation](https://github.com/MyonicS/pyTGA/blob/4b384698e3d9aa9f20ec6cae808d8a9209fc68d4/docs/source/citing.rst).
* [TA Instruments’ tadatakit 0.1.1](https://github.com/TA-Instruments/tadatakit/blob/b5efbc2e55fde67d492d49a3e396433ab71d4f17/pyproject.toml) ([license](https://github.com/TA-Instruments/tadatakit/blob/b5efbc2e55fde67d492d49a3e396433ab71d4f17/LICENSE))
  targets TRIOS JSON. Compare procedure steps and raw versus processed
  values against its [data model](https://github.com/TA-Instruments/tadatakit/blob/b5efbc2e55fde67d492d49a3e396433ab71d4f17/tadatakit/classes/__init__.py). Its [schema loader](https://github.com/TA-Instruments/tadatakit/blob/b5efbc2e55fde67d492d49a3e396433ab71d4f17/tadatakit/class_generator/schema_loader.py)
  reads a [separate distribution](https://pypi.org/project/tainstruments-triosdataschema/0.1.17/).
  No redistribution grant was established for the schema. Leave it out.

The [PA66 notice](https://github.com/JamesHWade/measure.thermal/blob/e52449482bbc97dc8d2b73c05219171aa5d563d1/inst/COPYRIGHTS) credits
[Krause, 2025](https://doi.org/10.5281/zenodo.15845146) and records
trimming, redaction and encoding changes under CC BY 4.0. The six
[teaching traces](https://github.com/CHM343/Calorimetry/tree/d07c6f6bdf74799da6118e35b644fa995c45d752)
have no identified redistribution license. Keep them out of the package.

## Size exclusion chromatography

[measure.sec](https://github.com/JamesHWade/measure.sec/blob/2f22a2d2f0b38e48a94ee5c2b42ccafc89f7a896/R/step_sec_mals.R#L37-L79) already
has multi-angle fits and calibration uncertainty. It calls
[mgcv](https://cran.r-project.org/package=mgcv),
[IDPmisc](https://cran.r-project.org/package=IDPmisc) and
[changepoint](https://cran.r-project.org/package=changepoint) for selected
operations. Keep the existing calibration API.

**Comparison run.** Compare the fitted log10 mass from
[`step_sec_conventional_cal()`](https://github.com/JamesHWade/measure.sec/blob/2f22a2d2f0b38e48a94ee5c2b42ccafc89f7a896/R/step_sec_conventional_cal.R)
with [Benjamin Trueman’s `fffprocessr::calibrate_mw()`](https://github.com/bentrueman/fffprocessr/blob/58f8301775654b56ff3dad09a00933ba27095204/R/calibrate_mw.R)
([MIT](https://github.com/bentrueman/fffprocessr/blob/58f8301775654b56ff3dad09a00933ba27095204/LICENSE.md), revision 58f8301). For retention times 10 through 15
minutes use 800000, 435000, 180000, 86400, 30000 and 12900 g/mol.
For each linear and quadratic fit, compare predictions at 0.1-minute
intervals including both endpoints. Use `predict = FALSE` in fffprocessr
and predict from both models. The two polynomial bases have different
coefficients.

All 102 predictions agreed within the preset absolute limit of 1e-10
in log10 mass. The largest difference was 1.78e-15. Both use R's
`lm()`, so this checks fitting conventions only. Look at the gap between
each curve and the standards. The linear fit overestimates the mass at
10 minutes by 15.4% and the quadratic fit overestimates it at 14 minutes
by 9.4%. The SEC step flagged both deviations.

![Six synthetic SEC standards fall from 800,000 to 12,900 g/mol over 10 to 15 minutes. The linear fit overshoots the first standard and the quadratic fit overshoots the fifth.](figures/reuse-sec-1.png)

**Next comparison.** Use the [OpenMALS contributors’ Zimm, Debye and
Berry fits](https://github.com/gavinbrow/GPC_Reader/blob/3af8c7e22759d20d03b515c8f3710924d9f8b4c3/src/analysis/ls.ts#L45-L135) ([MIT](https://github.com/gavinbrow/GPC_Reader/blob/3af8c7e22759d20d03b515c8f3710924d9f8b4c3/LICENSE)) on shared concentrations,
Rayleigh ratios and angle exclusions. Compare the concentration first,
then molar mass and radius of gyration. The authors’ [ASTRA example](https://github.com/gavinbrow/GPC_Reader/blob/3af8c7e22759d20d03b515c8f3710924d9f8b4c3/docs/VALIDATION.md#L60-L94)
has a factor-of-two concentration discrepancy. The [existing protein
runs](https://github.com/JamesHWade/measure.sec/blob/2f22a2d2f0b38e48a94ee5c2b42ccafc89f7a896/tools/mals-reference/README.md) have little
angular contrast. [A certified polymer and additional instruments](https://github.com/JamesHWade/measure.sec/issues/123)
remain necessary. Cite [Matson and colleagues](https://doi.org/10.1039/D3PY01181J)
for the SEC-MALS method.

Credit the depositors as [SASBDB requests](https://www.sasbdb.org/about/).
Keep the [dextran source and changes](https://github.com/JamesHWade/measure.sec/blob/2f22a2d2f0b38e48a94ee5c2b42ccafc89f7a896/tools/triple-detection-reference/README.md)
with the [CC0 dataset](https://doi.org/10.5061/dryad.kd1qt0p).

## Proton NMR

Keep the [measure.nmr calculation](https://github.com/JamesHWade/measure.nmr/pull/4)
for [internal-standard purity](https://www.bipm.org/documents/20126/27085544/bipm%20publication-ID-3284/8d5d5891-be73-d56b-da73-abdc69653341#page=4).
Core already checks FID replay and processed 2D data with
[nmrglue](https://doi.org/10.1007/s10858-013-9718-x)
([BSD terms](https://github.com/jjhelmus/nmrglue/blob/47ff10934569211d7eec57766489a93bf627d6bb/LICENSE.txt)). The [existing scripts](https://github.com/JamesHWade/measure/blob/06934e184e3c31f22eb7a5c55dcfd0e1ac76508d/tools/nmr/README.md)
cover specific examples. A purity calculation needs separate evidence.

**Comparison run.** Use the following synthetic inputs. Each pair gives
the analyte first and the standard second. Masses are in mg, molar masses
in g/mol and standard purity is 0.99 g/g in every row.
In the [simulated control spectrum](https://github.com/JamesHWade/measure.nmr/blob/4dcf3a7cd899f2003dbc55bb757d06f2ebf4f5f2/README.md#how-much-of-the-sample-is-compound-a),
the analyte has three times the area of the standard. Dividing each area
by its proton count brings the ratio to two.

| Case | Areas | Proton counts | Molar masses | Weighings | Expected g/g |
| --- | --- | --- | --- | --- | --- |
| Control | 300, 100 | 3, 2 | 150, 100 | 30, 8 | 0.792 |
| Common scaling | 30, 10 | 3, 2 | 150, 100 | 30, 8 | 0.792 |
| Different ratio | 3, 2 | 1, 3 | 200, 100 | 100, 10 | 0.891 |
| Above 100% | 400, 100 | 3, 2 | 150, 100 | 30, 8 | 1.056 |

Run [`qnmr_purity()` at 48c8d11](https://github.com/JamesHWade/measure.nmr/blob/48c8d11be894e1552f48ccfb82192ffe6d67327f/R/purity.R),
[José Raúl Belmonte’s qNMR Assistant](https://github.com/JoseRaulBS/qNMR-Assistant/blob/63a046cf1326c0ec0b7e5b13e35f84107d855408/src/model.py#L102-L108)
([MIT](https://github.com/JoseRaulBS/qNMR-Assistant/blob/63a046cf1326c0ec0b7e5b13e35f84107d855408/LICENSE)) and [M-Alekseychuk’s qNMR Calculator](https://github.com/M-Alekseychuk/qNMR-calculator/blob/6f4dc0dc4db07c38c6e2af14b164863f5fc58f10/src/lib/qnmrMath.ts)
([AGPL-3.0 license file](https://github.com/M-Alekseychuk/qNMR-calculator/blob/6f4dc0dc4db07c38c6e2af14b164863f5fc58f10/LICENSE)). Only the calculation
functions were exercised. The Python method ran in isolation and the
TypeScript import was marked type-only before stripping types. Pass 0.99
to the Python method and 99 to the TypeScript function. Divide their
percentage outputs by 100. The largest absolute error across all 12
estimates was 1.11e-16 g/g, below the preset 1e-12 g/g limit.

Three differences matter when choosing a backend.

* For the control, standard uncertainties in area, molar mass and weighing
  were (3, 2), (0.15, 0.20) and (0.30, 0.04). The standard assignment had
  uncertainty 0.00099 g/g. The R calculation gave 1.98948 percentage points
  assuming seven independent inputs. The TypeScript function gave 1.81643.
  It ignores the analyte area uncertainty and both molar mass uncertainties.
  The Python method returns a point estimate.
* With uncertainties omitted, the TypeScript defaults yielded 0.97323
  percentage points. R withheld the uncertainty. For a zero standard
  integral the R and Python calculations errored and TypeScript returned
  zero purity and zero error.
* All three retained 1.056. The R result also flagged it and withheld
  reporting. These results cover arithmetic and function behavior only.

For [measured regions](https://github.com/JamesHWade/measure.nmr/issues/3),
compare [AlpsNMR](https://github.com/sipss/AlpsNMR/blob/9ef560403c4fb7e7ee828ee7d73b13208f4e8ecb/R/nmr_integrate_regions.R)
([MIT](https://github.com/sipss/AlpsNMR/blob/9ef560403c4fb7e7ee828ee7d73b13208f4e8ecb/DESCRIPTION), [Madrid-Gambin and colleagues](https://doi.org/10.1093/bioinformatics/btaa022))
and [qNMR Lab 1.0.3](https://github.com/Prospero1988/qNMR_Lab/blob/22423160ec2aef9a8f93663e281721d31da0a47e/docs/SCIENTIFIC_METHODS_EN.md)
([MIT](https://github.com/Prospero1988/qNMR_Lab/blob/22423160ec2aef9a8f93663e281721d31da0a47e/LICENSE)). AlpsNMR sums samples times the ppm
spacing. qNMR Lab interpolates the bounds and integrates signed areas
against zero by trapezoids. Core’s 1D reference subtracts an endpoint
baseline. Fix the grid, bounds and baseline before comparing. Repeat with
a sloping baseline and an overlap. [Qualify the measured reference](https://github.com/JamesHWade/measure.nmr/issues/2)
before making a performance claim.

## What to record before reuse

1. **Method.** Cite the authors and paper or standard beside the calculation.
   Record the equation, units and assumptions that apply. Cite the software
   separately using its requested citation, version and revision. For R
   dependencies, check `citation("package")` for the version used.
2. **Code.** Prefer a documented call or independent implementation. If
   copying or adapting code, check the exact files and dependencies. Preserve
   [MIT notices](https://opensource.org/license/mit), BSD conditions or
   [Apache license, change notices and applicable attributions](https://www.apache.org/licenses/LICENSE-2.0)
   as required. Keep those terms with the distributed files. A reference
   to the upstream repository alone does not grant permission.
3. **Distribution.** The original source in all five packs declares MIT.
   Some dependencies have other terms. For example,
   [clue](https://cran.r-project.org/package=clue) is a required GPL-2
   dependency of measure.ms. Separately installed R packages, copied
   functions, linked compiled code and a bundled binary pose different
   questions. Review the actual combination before shipping it. Avoid
   bringing GPL or AGPL source into MIT files. See
   [Writing R Extensions](https://cran.r-project.org/doc/manuals/r-release/R-exts.html#Licensing)
   and the [R Packages discussion](https://r-pkgs.org/license.html).
4. **Data.** Save the accession, creator, source URL or DOI, license version,
   digest and transformations alongside the installed example. Follow
   [CC BY attribution requirements](https://creativecommons.org/licenses/by/4.0/)
   where applicable. Check standards, databases, figures, schemas and vendor
   exports separately. With [no clear grant](https://choosealicense.com/no-permission/),
   leave the material out and document a reproducible check for an authorized copy.
