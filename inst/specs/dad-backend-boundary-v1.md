# LC-DAD decomposition backend and package boundary (v1)

MOCCA2 0.1.18 is an optional second engine for `measure_dad_deconvolve()`. The
native engine stays the default, and the adapter stays in `measure`. This note
records the evidence for that decision (#88), checked in December 2026.

## Candidates

| Candidate | Version and license | What it offers | Decision |
| --- | --- | --- | --- |
| Native R | measure, MIT | Seven peak shapes, MCR-ALS, any increasing time grid, standard errors, a search for second solutions | **Default.** Needs no Python |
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
  It has no shape for an overloaded column, so the native engine fits `"ghvl"`
  when shapes are compared.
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
not changed. `tools/dad/benchmark.R` runs 29 simulated cases, five times each. Six
of them were added with the shape comparison (#370). Earlier seeds (1 to 5, 11 to
15, 21 to 25, 31 to 35 and 41 to 45) were used while the methods were being
developed, so the stored results use seeds 51 to 55.

| Method | Correct | Withheld or flagged | Outside tolerance | Overconfident | Error |
| --- | ---: | ---: | ---: | ---: | ---: |
| native, `"auto"` (default) | 70 | 69 | 0 | 6 | 0 |
| native, `"bemg"` | 41 | 98 | 0 | 6 | 0 |
| native, MCR-ALS | 20 | 110 | 0 | 15 | 0 |
| MOCCA2, `"auto"` | 50 | 90 | 0 | 5 | 0 |
| MOCCA2, `"bemg"` | 36 | 104 | 0 | 5 | 0 |
| MOCCA2, `"fraser_suzuki"` | 40 | 94 | 6 | 5 | 0 |
| MOCCA2, `"bemg"`, no shape | 20 | 110 | 0 | 15 | 0 |
| One-dimensional curve fit | 30 | 0 | 0 | 115 | 0 |
| The same, told every peak | 32 | 0 | 15 | 93 | 5 |

*Overconfident* means a usable status with the wrong count or an area error above
10%. The one-dimensional step has no status, so all its results count as usable.

* Every method is fooled by two compounds with exactly the same elution profile.
  The array holds no sign of the second one. It accounts for five overconfident
  results of every method except the last, which stops with an error.
* The sixth native one is a pair of equal peaks less than half
  a peak width apart. Its area is 12%
  off with `"bemg"` and with `"auto"`, although the peaks have the fitted shape.
* Methods without a peak shape also accept two peaks with the same spectrum as
  one (ten runs).
* Where both engines call a `"bemg"` result usable (40 runs), the lowest cosine
  between their profiles is 0.9999, and areas differ by at most 0.9%.

### Comparing peak shapes

When a fit leaves more than 1.5 times the noise, other shapes are fitted:
`"bemg"`, `"fraser_suzuki"` and `"ghvl"`. Each covers a different cause of skewed
peaks. The third one describes an overloaded column.

| Case (5 runs each) | native `"bemg"` | native `"auto"` | MOCCA2 `"auto"` |
| --- | --- | --- | --- |
| Log-normal shoulder | withheld | correct | correct |
| Overloaded tailing pair | withheld | correct | 1 correct |
| Heavily overloaded pair | withheld | correct | withheld |
| Log-normal minor peak, 2% | withheld | 4 correct | 3 correct |
| Log-normal close pair | withheld | withheld | withheld |
| Overloaded minor peak, 2% | withheld | withheld | withheld |
| Two peaks of different shapes | withheld | withheld | withheld |

* The log-normal close pair stays withheld on purpose. Two splits whose areas
  differ by about 25% fit it equally well, even with the right shape. The data do
  not say which one is true.
* A flexible shape can also hide a compound: one `"ghvl"` peak can imitate two
  ordinary ones with the same spectrum. So a shape that replaces `"bemg"` must fit
  clearly better than `"bemg"` does with one more component.
* `"fraser_suzuki"` no longer calls the tailing pair resolved with an area 18% off.
  The other shapes contradict it, and it is withheld.

`tools/dad/coffee-standards.R` calibrates 16 measured injections of a
four-compound standard (see `inst/extdata/dad-coffee-standards/README.md`). For
both engines and all four compounds, r² is at least 0.9997 and the median error of
the back-calculated standards from 20 mg/L up is at most 1.0%. `"auto"` and
`"bemg"` give the same results, because `"bemg"` fits these peaks best. Both
engines withhold the two injections at 2 mg/L. MOCCA2 also withholds one at
20 mg/L: its fit with four components stopped early, with twice the squared
residual of the native one, so a fifth seemed necessary. The set has no blank and
no pure standards, so it cannot test the spectra or a blank correction. The next
one can.

### Measured pure standards and blanks

`tools/dad/aldehydes.R` uses 23 injections of three overlapping aldehydes (see
`inst/extdata/dad-aldehydes/README.md`). Its limits are in
`tools/dad/tolerances-aldehydes.csv` and were committed before any component was
fitted. Besides the five reaction mixtures, it adds up runs of single compounds
in 13 combinations, so that the area of each compound is known.

| Question | Limit | Result |
| --- | --- | --- |
| Signal left after subtracting the blank, as a share of the signal before | at most 50% | 7% to 16% |
| r² of the blank-corrected standards | at least 0.995 | at least 0.997 |
| Median error of the back-calculated standards | at most 15% | at most 2.9% |
| Response per mM at the lowest level against the highest, without the blank | none set | 29% to 46% too high |
| The same, with the blank | none set | 1% too low to 11% too high |
| Mixture spectra against pure standards, count given (5 mixtures, 3 methods) | cosine at least 0.99 | all 15 pass, lowest 0.998 |
| Summed runs with every area within 10%, count given | within 10% | native 9 of 13, MOCCA2 10 of 13 |
| Overlapping or single runs called usable | none set | **none of 144** |

* **The spectra are right, but no result is usable.** When told the number of
  compounds, all methods recover the spectra of the mixtures. But no fit of these
  runs is called usable, not even for a compound injected alone.
* **Withholding is sometimes right here.** With the count given, the native engine
  is off by up to 81% in the summed runs, and MOCCA2 once lost a compound.
* **The likely cause is how strong these peaks are.** They reach 2,000 to 13,000
  times the baseline noise, and a peak is only about five scans wide at half
  height. In the runs of single compounds an average misfit of only 0.06% to
  0.2% of the peak height is 3 to 22 times the noise, and looks like further
  components.
  Subtracting a linear baseline as well, estimating the noise from a stretch
  without peaks and widening the window did not change that. See
  [#373](https://github.com/JamesHWade/measure/issues/373).

The question "with the count given" was added after the first run had withheld
every overlapping result. The limits did not change.
