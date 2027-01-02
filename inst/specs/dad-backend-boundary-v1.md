# LC-DAD decomposition backend and package boundary (v1)

MOCCA2 0.1.18 is an optional second engine for `measure_dad_deconvolve()`. The
native engine stays the default, and the adapter stays in `measure`. This note
records the evidence for that decision (#88), checked in December 2026.

## Candidates

| Candidate | Version and license | What it offers | Decision |
| --- | --- | --- | --- |
| Native R | measure, MIT | Six peak shapes, MCR-ALS, any increasing time grid, standard errors, a search for second solutions | **Default.** Needs no Python |
| [MOCCA2](https://github.com/Bayer-Group/MOCCA) | 0.1.18, MIT, Python 3.10 or later | Four peak shapes, baselines, peak picking | **Optional engine** |
| [pyMCR](https://github.com/usnistgov/pyMCR) | 0.5.1, public domain | MCR-ALS only | Adds nothing to the native MCR-ALS |
| [hplc-py](https://github.com/cremerlab/hplc-py) | 0.2.8, GPL-3 | One-dimensional peak fitting | No wavelengths; license does not fit |
| chromatographR | GPL 2 or later | Alignment, peak tables, one-dimensional fits | Archived from CRAN on 2022-11-07 |
| alsace | Bioconductor | MCR-ALS for LC-DAD | Removed from Bioconductor |
| ALS | 0.0.7, GPL 2 or later | Alternating least squares | License does not fit; native version exists |
| mdatools | 0.16.0, MIT | MCR-ALS and purity methods | No peak shapes; only its documentation was read |

## MOCCA2 as used here

| MOCCA2 function | Used for |
| --- | --- |
| `deconvolve_fixed()` | One fit with a fixed number of components |
| `fit_peak_model(adjust_spectra = False)` | Refit with common spectra |
| `estimate_baseline()` | AsLS, arPLS and FlatFit baselines |
| `find_peaks()` | Peak windows |

`measure` does not use `deconvolve_adaptive()`. That function returns the first
count that explains a set share of the signal, without the other counts.
`measure` calls `deconvolve_fixed()` for each count instead and keeps them all.

* **Shapes:** `BiGaussian`, `BiGaussianTailing`, `FraserSuzuki` and `Bemg`.
* **Refinement:** one switch, `relaxe_concs`. It drops the shape and solves for
  non-negative profiles, then for spectra. Profiles without a shape and
  non-negative profiles cannot be chosen separately. Spectra are always
  non-negative.
* **Limits:** even time steps and at least five scans. `measure` also limits the
  components to one fewer than the scans, and to the number of wavelengths.
* **Stopping:** L-BFGS-B with `tol = 1e-10` and `maxls = 100`, which cannot be
  changed. A fit that did not converge only gives a Python warning. The bridge
  catches it, and the result gets the status `"not_converged"`.
* **Not returned:** fitted shape parameters, iteration counts.

`measure_dad_engines()` lists the supported combinations, and others are
refused before a fit starts.

### Behavior the adapter works around

* **The fit depends on the unit of the signal.** The tolerance is absolute. On
  one measured run, four components fitted to data with a maximum of 1 left 4.5
  times the squared residual of the same fit to raw counts, and both reported
  convergence. Raw counts up to 900,000 took 17 seconds for that fit. The
  adapter scales every window to a maximum of 1000 and records it in
  `engine$data_scaled_to`. A power-of-two change of unit then gives the same
  result to the last digits.
* **The start is random.** Spectral clustering picks the first spectra without a
  seed. The bridge sets one and restores NumPy's state.
* **A fit can get stuck.** In one benchmark run the second component stayed
  empty while a third would have fitted. The search therefore looks one count
  further while signal is left over.
* **Merging can lose a peak.** `find_peaks()` lost a maximum in 17 of 3000
  simulated traces when it merged overlapping peaks. The bridge compares the
  result with the unmerged peaks. A lost one stays in the table, with a warning.

The lost peak is reported upstream, in
[issue 25](https://github.com/Bayer-Group/MOCCA/issues/25). The others are not yet.

## Mapping to measure records

| Field in the result | Source |
| --- | --- |
| `source` run, sample, detector and file digest | `measure_acquisition()` streams and record |
| `raw` array and digest, or the digest alone | The array as supplied |
| `raw$point_index`, `raw$source_rows` | Position and source row of every reading |
| `operations` | Every change, in order, with a digest after each |
| `components$raw_first_row` and similar | Rows of the raw array behind a component |
| `ms_evidence` | MS scans of the same injection, on the DAD clock |
| `engine`, `settings` | Engine, package versions, Python version, every argument |

## Why the adapter is in core

The bridge is about 100 lines of Python and adds no hard dependency. Both engines
fill the same result, and keeping them together lets one test suite compare them.
A separate `measure.lc` pack becomes the better home if one of these happens:

* vendor file parsers are needed for DAD data
* `measure` has to manage Python environments itself
* a third engine is added, or one that needs compiled code

## S3 classes

The DAD results are S3 classes. Two of them existed before this work, the
package does not depend on S7, and `tidy()`, `autoplot()` and `print()` are S3
generics. Results are made only by package functions, which check their input.
The evidence reader accepts only the classes it knows.

## Evidence

`tools/dad/tolerances.csv` was committed before the benchmark was written and has
not changed. `tools/dad/benchmark.R` runs 23 simulated cases, five times each.
Seeds 1 to 5, 11 to 15 and 21 to 25 exposed defects that were then fixed, so the
stored results use seeds 31 to 35.

| Method | Correct | Withheld or flagged | Outside tolerance | Overconfident | Error |
| --- | ---: | ---: | ---: | ---: | ---: |
| native, `"bemg"` | 42 | 68 | 0 | 5 | 0 |
| native, MCR-ALS | 20 | 90 | 0 | 5 | 0 |
| MOCCA2, `"bemg"` | 38 | 70 | 2 | 5 | 0 |
| MOCCA2, `"bemg"`, no shape | 20 | 90 | 0 | 5 | 0 |
| MOCCA2, `"fraser_suzuki"` | 38 | 62 | 5 | 10 | 0 |
| One-dimensional curve fit | 25 | 0 | 0 | 90 | 0 |
| The same, told every peak | 30 | 0 | 15 | 65 | 5 |

*Overconfident* means a usable status with the wrong count or an area error above
10%. The one-dimensional step has no status, so all its results count as usable.

* Every method calls two compounds with exactly the same elution profile one
  component. The array holds no sign of the second one.
* The Fraser-Suzuki shape is wrong by 18% on a tailing pair and still looks
  acceptable. Compare shapes when peaks tail.
* Both engines withhold most results when the true peak has another shape than
  the fitted one. That is safe but costs answers.
* Where both engines call a `"bemg"` result usable (42 runs), the lowest cosine
  between their profiles is 0.9997, and areas differ by at most 1.1%.

`tools/dad/coffee-standards.R` calibrates 16 measured injections of a
four-compound standard (see `inst/extdata/dad-coffee-standards/README.md`). For
both engines and all four compounds, r² is at least 0.9997 and the median error of
the back-calculated standards from 20 mg/L up is at most 1.0%. Both engines
withhold the two injections at 2 mg/L. The set has no blank and no pure standards,
so it cannot test the spectra or a blank correction.
