# Changelog

## measure 0.0.1.9005

- LC-DAD/PDA analysis now covers a run from the raw array to a
  concentration, and each result says whether its answer can be used
  ([\#88](https://github.com/JamesHWade/measure/issues/88)). The new
  guide `vignette("howto-lc-dad")` shows a measured mixture and a pair
  that cannot be resolved.

  - [`measure_dad_deconvolve()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_deconvolve.md)
    separates overlapping peaks. Its `status` tells resolved peaks from
    an ambiguous count, components that cannot be told apart, a fit that
    did not converge, saturation and too little signal. Every count that
    was tried stays in `candidates`.

  - `engine = "mocca2"` runs the optional Python package MOCCA2. It was
    checked with version 0.1.18.
    [`measure_dad_engines()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_engines.md)
    lists what each engine supports. Python is not needed for anything
    else.

  - [`measure_dad_prepare()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_prepare.md)
    crops, combines bands, resamples, subtracts a named blank and
    corrects baselines. It keeps the raw array and a record of each
    step.
    [`measure_dad_verify()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_verify.md),
    [`measure_dad_trace()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_trace.md)
    and
    [`measure_dad_peaks()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_peaks.md)
    are also new.

  - [`measure_dad_settings()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_settings.md),
    [`measure_dad_process()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_process.md)
    and
    [`measure_dad_batch()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_process.md)
    apply one set of saved choices to a preview and to a batch. A run
    that fails does not stop the others.

  - [`measure_dad_observations()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_observations.md)
    passes components to
    [`measure_correspondence()`](https://jameshwade.github.io/measure/dev/reference/measure_correspondence.md).
    [`measure_dad_refine()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_refine.md)
    shares one spectrum per compound between runs, and
    [`measure_dad_quantify()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_quantify.md)
    calibrates with an external or internal standard. Results that are
    not usable lose their numbers on the way.

  - [`write_measure_dad_evidence()`](https://jameshwade.github.io/measure/dev/reference/write_measure_dad_evidence.md)
    and
    [`read_measure_dad_evidence()`](https://jameshwade.github.io/measure/dev/reference/write_measure_dad_evidence.md)
    save a result as text files and restore it unchanged.

  - [`measure_dad_deconvolve()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_deconvolve.md)
    no longer rests on one peak shape
    ([\#370](https://github.com/JamesHWade/measure/issues/370)). With
    `shape = "auto"`, the new default, it tries `"fraser_suzuki"` and
    `"ghvl"` when `"bemg"` misses the data. Fewer results are withheld.
    A result is also held back when two shapes fit equally well but give
    different areas. `shape_comparison` lists every fit.

  - Blank subtraction and component spectra are now checked on measured
    runs with pure standards
    ([\#371](https://github.com/JamesHWade/measure/issues/371)). The
    data are in `inst/extdata/dad-aldehydes`. The spectra agree with the
    standards, but every result is withheld because the peaks are
    thousands of times stronger than the noise.

- [`ghvl_peak_model()`](https://jameshwade.github.io/measure/dev/reference/ghvl_peak_model.md)
  is a new peak model for an overloaded column: a Gaussian that leans
  forward or back as more sample is injected
  ([\#370](https://github.com/JamesHWade/measure/issues/370)). It is
  also available as `"ghvl"` in
  [`step_measure_peaks_deconvolve()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_deconvolve.md).

- Breaking changes to the DAD functions that were on `main` but not in
  this file:

  - [`measure_dad_deconvolve()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_deconvolve.md)
    no longer calls two overlapping peaks with the same spectrum
    `"single_component"`. They are `"ambiguous_count"`, or
    `"unidentifiable"` if you ask for two. `"unresolved_collinear"` is
    gone.
  - `blank` must be a run prepared with
    [`measure_dad_prepare()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_prepare.md)
    and a `run_id`. A bare matrix is refused.
  - `time_range` applies after the baseline, so a baseline sees the
    whole run and not only the peak. Use
    `measure_dad_prepare(time_range = )` to crop first.
  - In the result, `conditions` replaces `warnings`, `engine` and
    `settings` hold `method` and `shape`, and `signal` holds the blank
    and the baseline.
    [`measure_dad_purity()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_purity.md)
    lists both in `operations`.
  - Arguments after `data` must be named.

- [`measure_dad_purity()`](https://jameshwade.github.io/measure/dev/reference/measure_dad_purity.md)
  no longer counts the slope of a broad peak as noise, which could hide
  a small impurity
  ([\#363](https://github.com/JamesHWade/measure/issues/363)). It also
  reports a second spectrum when the evidence is weak. `possible_rank`
  is new.

- The DAD and peak-model help pages cite the MOCCA2 paper correctly:
  Oboril et al. (2024), <https://doi.org/10.1039/D4DD00214H>.

- A second
  [`step_measure_input_long()`](https://jameshwade.github.io/measure/dev/reference/step_measure_input_long.md)
  works when its readings are all the same, as they are for a detector
  that is off. It used to stop with an error about mixed column types
  ([\#368](https://github.com/JamesHWade/measure/issues/368)).

- [`step_measure_input_long()`](https://jameshwade.github.io/measure/dev/reference/step_measure_input_long.md)
  keeps a measure column that has the name of its input column when
  another input step follows. Before, `col_name = "x"` for the input `x`
  became a plain list column without a message, and later steps did not
  find it ([\#366](https://github.com/JamesHWade/measure/issues/366)).

- [`measure_correspondence()`](https://jameshwade.github.io/measure/dev/reference/measure_correspondence.md)
  now compares `predicted_location` whenever both observations have it,
  including within one method, so aligned times can correct drift
  between runs. Before, it ignored those values within a method without
  saying so. Tracks can change if you supply `predicted_location`. The
  new `rt_source` column in `edges` shows which time was compared
  ([\#356](https://github.com/JamesHWade/measure/issues/356)).

## measure 0.0.1.9004

- New
  [`measure_file_format()`](https://jameshwade.github.io/measure/dev/reference/measure_file_format.md)
  tells JCAMP-DX text from an Agilent OpenLab run when both use the
  `.dx` extension.
  [`measure_read_folder()`](https://jameshwade.github.io/measure/dev/reference/measure_read_folder.md)
  uses it, and other tools can call it to pick the same reader
  ([\#312](https://github.com/JamesHWade/measure/issues/312)).

- [`measure_read_andi_ms()`](https://jameshwade.github.io/measure/dev/reference/measure_read_andi_ms.md)
  now returns `NA` for the NetCDF default fill value in double-precision
  intensities on Apple Silicon, instead of 9.97e36. It also refuses
  files whose scans share stored points, which happens when a file is
  cut down without updating `point_count`.

- [`measure_method_domain()`](https://jameshwade.github.io/measure/dev/reference/measure_method_domain.md)
  describes the variables an optimizer can change.
  [`measure_method_candidate()`](https://jameshwade.github.io/measure/dev/reference/measure_method_domain.md)
  checks a suggestion and keeps the original values with the resulting
  LC program. You can now budget conditioning separately and specify
  compatible equipment with flow, temperature and pressure limits in
  [`measure_method_space()`](https://jameshwade.github.io/measure/dev/reference/measure_method_space.md)
  ([\#92](https://github.com/JamesHWade/measure/issues/92)).

- [`measure_correspondence()`](https://jameshwade.github.io/measure/dev/reference/measure_correspondence.md)
  handles thousands of features per run. Matching 2,000 ion features in
  each of two runs takes about a second with a retention limit, where
  400 took 9 seconds before. Results are unchanged
  ([\#353](https://github.com/JamesHWade/measure/issues/353)).

- New
  [`measure_read_andi_ms()`](https://jameshwade.github.io/measure/dev/reference/measure_read_andi_ms.md)
  reads ASTM E2077 / AIA ANDI-MS classic NetCDF-3 (`.cdf`) GC-MS and
  LC-MS runs directly in base R without external C or Bioconductor
  dependencies, preserving scan acquisition times in seconds, ragged m/z
  and intensity arrays (both fixed and interleaved unlimited layouts),
  declared intensity units, ionization/instrument stream context, and
  source SHA-256 digests
  ([\#85](https://github.com/JamesHWade/measure/issues/85)).

- [`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
  for a prepped recipe has a new `data` argument. Supply the original
  data to compare the same samples before and after preprocessing. The
  comparison used to fail for every recipe with an input step
  ([\#322](https://github.com/JamesHWade/measure/issues/322)).

- [`measure_read_mzml()`](https://jameshwade.github.io/measure/dev/reference/measure_read_mzml.md)
  now supports `<indexedmzML>` files, `<referenceableParamGroupRef>`
  declarations, mixed polarities, MS1 and MSn scans with extracted
  `<precursorList>` and `<instrumentConfiguration>` metadata (attached
  via
  [`measure_ms_metadata()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_metadata.md)),
  profile and undeclared spectrum representations (retained raw while
  [`measure_ms_trace()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_trace.md)
  refuses centroid summation on them), 32-bit integer binary arrays,
  empty zlib arrays, and non-fatal `<chromatogramList>` omission
  notices. Pass `profile = "centroid_ms1"` to enforce the strict
  unindexed centroid-MS1-only gate
  ([\#85](https://github.com/JamesHWade/measure/issues/85)).

- The acquisition guide now lists what OpenMS keeps, changes and drops
  when it opens a file from
  [`measure_write_mzml()`](https://jameshwade.github.io/measure/dev/reference/measure_write_mzml.md)
  ([\#107](https://github.com/JamesHWade/measure/issues/107)).

- Added optional MS acquisition metadata
  ([`measure_ms_metadata()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_metadata.md),
  [`measure_get_ms_metadata()`](https://jameshwade.github.io/measure/dev/reference/measure_get_ms_metadata.md),
  [`measure_set_ms_metadata()`](https://jameshwade.github.io/measure/dev/reference/measure_get_ms_metadata.md),
  [`validate_measure_ms_metadata()`](https://jameshwade.github.io/measure/dev/reference/validate_measure_ms_metadata.md))
  for stream-level ionization, resolution, paired detector time offsets,
  instrument/method links, and scan-level MS/MS precursor metadata,
  persisted in a backward-compatible `measure-ms-metadata` v1 native
  bundle sidecar validated by
  [`check_measure_bundle()`](https://jameshwade.github.io/measure/dev/reference/check_measure_bundle.md),
  alongside documented open-format backend and `measure.ms` pack
  boundaries ([\#85](https://github.com/JamesHWade/measure/issues/85)).

- New
  [`measure_ms_match_peaks()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_match_peaks.md)
  matches ion peaks to the peaks of a UV or other detector on the same
  injection. It removes the time offset recorded for each detector and
  keeps every match and mismatch
  ([\#99](https://github.com/JamesHWade/measure/issues/99)).

- New
  [`measure_read_omnisec()`](https://jameshwade.github.io/measure/dev/reference/measure_read_omnisec.md)
  reads the text exports of OmniSEC, the software of Viscotek and
  Malvern triple-detection systems. It returns the raw refractive index,
  light scattering and viscometer signals. The two viscometer pressures,
  which OmniSEC writes on different scales, come back in the same unit.
  [`measure_omnisec_settings()`](https://jameshwade.github.io/measure/dev/reference/measure_read_omnisec.md)
  returns the solvent, flow rate, injection volume, concentration and
  dn/dc from the file.

- New
  [`measure_correspondence_quantify()`](https://jameshwade.github.io/measure/dev/reference/measure_correspondence_quantify.md)
  calculates concentrations for a compound tracked across runs, and
  [`measure_correspondence_peaks()`](https://jameshwade.github.io/measure/dev/reference/measure_correspondence_peaks.md)
  prepares its peaks for
  [`measure_separation_objectives()`](https://jameshwade.github.io/measure/dev/reference/measure_separation_objectives.md).
  Neither uses an unresolved match
  ([\#98](https://github.com/JamesHWade/measure/issues/98)).

- New readers take instrument files to a
  [`measure_record()`](https://jameshwade.github.io/measure/dev/reference/measure_record.md)
  and store the SHA-256 digest of each file.
  [`measure_read_chromatogram()`](https://jameshwade.github.io/measure/dev/reference/measure_read_chromatogram.md)
  reads Agilent, Waters, Shimadzu, Chromeleon, Varian, ANDI and
  Allotrope chromatograms with the chromConverter package.
  [`measure_read_delim()`](https://jameshwade.github.io/measure/dev/reference/measure_read_delim.md)
  reads text exports with a preamble, a unit row, UTF-16 text or decimal
  commas.
  [`measure_read_folder()`](https://jameshwade.github.io/measure/dev/reference/measure_read_folder.md)
  reads every run in a folder and lists the files it had to skip in
  [`measure_import_problems()`](https://jameshwade.github.io/measure/dev/reference/measure_import_problems.md).
  [`measure_record_table()`](https://jameshwade.github.io/measure/dev/reference/measure_record_table.md)
  then gives one row per injection with a measure column for each
  channel, ready for a recipe.

- [`required_pkgs()`](https://generics.r-lib.org/reference/required_pkgs.html)
  now reports measure for every recipe step. It also reports multiway
  for PARAFAC and Tucker decomposition and the technique packs that
  provide selected peak detectors and models
  ([\#309](https://github.com/JamesHWade/measure/issues/309)).

- [`step_measure_baseline_airpls()`](https://jameshwade.github.io/measure/dev/reference/step_measure_baseline_airpls.md),
  [`step_measure_baseline_arpls()`](https://jameshwade.github.io/measure/dev/reference/step_measure_baseline_arpls.md)
  and
  [`step_measure_baseline_iarpls()`](https://jameshwade.github.io/measure/dev/reference/step_measure_baseline_iarpls.md)
  now use the published weights and match pybaselines. `iarpls` had its
  weights inverted, so its baseline ran through the peaks and could make
  total area negative. `airpls` and `arpls` left total peak area 12% and
  17% too high in a simulated chromatogram. Results from all three steps
  change. `arpls(ratio)` is deprecated because it only rescaled
  `lambda`, and `iarpls` now defaults to `max_iter = 50` and
  `tol = 1e-3`.

- [`step_measure_baseline_als()`](https://jameshwade.github.io/measure/dev/reference/step_measure_baseline_als.md)
  and the `"prominence"` peak detector now run in compiled code, so
  installing from source needs a C compiler. For 1,000 traces of 4,000
  points, ALS takes about 3 seconds instead of 45 and peak detection 2
  seconds instead of 53. The `airpls`, `arpls`, `aspls`, `iarpls` and
  `fastchrom` baselines share the solver. Their cost now grows in
  proportion to trace length; all but `airpls` used to build dense
  matrices, with a cost that grew with its cube. Results are unchanged
  apart from rounding. The Matrix package is no longer needed.

- Added routine 2D NMR correlation plane conventions and verification
  ([`measure_nmr_2d_spec()`](https://jameshwade.github.io/measure/dev/reference/measure_nmr_2d_spec.md),
  [`measure_read_bruker_2d()`](https://jameshwade.github.io/measure/dev/reference/measure_read_bruker_2d.md),
  [`measure_nmr_2d_slice()`](https://jameshwade.github.io/measure/dev/reference/measure_nmr_2d_slice.md),
  [`measure_nmr_2d_projections()`](https://jameshwade.github.io/measure/dev/reference/measure_nmr_2d_projections.md),
  [`measure_nmr_2d_peaks()`](https://jameshwade.github.io/measure/dev/reference/measure_nmr_2d_peaks.md))
  built on `measure_nd_tbl`, `measure_acquisition`, and `#232` parser
  declarations. Supports `COSY`, multiplicity-edited `HSQC`, `HMBC`, and
  `NOESY` with explicit `F2`/`F1` nuclei, frequencies, descending ppm
  axes, phase/sign conventions, bounded window slicing, 1D region
  linkage, and explicit folding/aliasing, `t1`-noise/ringing, and
  competing-assignment flags. Bundled an MIT-licensed 600 MHz Bruker
  multiplicity-edited HSQC of Ibuprofen
  (`inst/extdata/ibuprofen-bruker-hsqc/`), an independent `nmrglue`
  oracle (`tools/nmr/reference-2d.py`), and the guide “Represent and
  verify routine 2D NMR correlation planes”
  ([\#285](https://github.com/JamesHWade/measure/issues/285)).

- Added raw Bruker 1D NMR FID import
  ([`measure_read_bruker_acqus()`](https://jameshwade.github.io/measure/dev/reference/measure_read_bruker_acqus.md),
  [`measure_read_bruker_fid()`](https://jameshwade.github.io/measure/dev/reference/measure_read_bruker_fid.md))
  with explicit `#232` parser declarations and source SHA-256 digests,
  plus replayable complex FID processing
  ([`measure_process_nmr_fid()`](https://jameshwade.github.io/measure/dev/reference/measure_process_nmr_fid.md))
  supporting Bruker digital-filter group-delay removal, apodization,
  zero-filling, complex FFT, auto/manual phase correction with pivot
  support, baseline correction, chemical-shift referencing, and
  decision-digest provenance. Bundled an MIT-licensed 300 MHz Bruker ¹H
  Aspirin FID fixture (`inst/extdata/aspirin-bruker-1h/`), an
  independent `nmrglue` oracle (`tools/nmr/reference-fid.py`), and the
  guide “Import and replayably process a raw 1D NMR FID”
  ([\#284](https://github.com/JamesHWade/measure/issues/284)).

- [`measure_read_jcamp()`](https://jameshwade.github.io/measure/dev/reference/measure_read_jcamp.md)
  now reads 1D `NMR SPECTRUM` JCAMP-DX files, including 1D `NTUPLES`
  blocks with IUPAC ASDF (`SQZ`/`DIF`/`DUP`) compression and line
  checkpoint verification.
  [`step_measure_exclude()`](https://jameshwade.github.io/measure/dev/reference/step_measure_exclude.md)
  gains `mode = "mask"` to retain excluded coordinates as `NA_real_` so
  integration cannot silently bridge gaps, and peak detection now stops
  cleanly at `NA` boundaries. A new guide (“Reference and integrate 1D
  NMR”) demonstrates a referenced 400 MHz ¹H NMR workflow on the bundled
  public-domain `PCRF.jdx` spectrum
  ([\#286](https://github.com/JamesHWade/measure/issues/286)).

- The new guide “Check what an LC acceptance rule misses” finds a small
  unnamed feature that changes 4 of 15 passing decisions. It also
  compares gradient length with the time from one injection to the next
  ([\#93](https://github.com/JamesHWade/measure/issues/93)).

- [`measure_separation_objectives()`](https://jameshwade.github.io/measure/dev/reference/measure_separation_objectives.md)
  can compare the expected analytes with peaks that have no assignment.
  Supply them as `unassigned` to report the closest pair. Set
  `require_unassigned = TRUE` to make that separation an acceptance
  requirement ([\#93](https://github.com/JamesHWade/measure/issues/93)).

- [`step_measure_peaks_detect()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_detect.md)
  now finds peaks whose highest reading repeats, as in clipped or
  rounded signals. The `"prominence"` and `"local_maxima"` algorithms
  used to skip them. In
  [`measure_quantify_batch()`](https://jameshwade.github.io/measure/dev/reference/measure_quantify_batch.md),
  a contaminated blank with a flat-topped peak could pass and a
  saturated sample was reported as a missing peak
  ([\#282](https://github.com/JamesHWade/measure/issues/282)).

- New
  [`measure_separation_probability()`](https://jameshwade.github.io/measure/dev/reference/measure_separation_probability.md)
  predicts how likely each of many LC gradients is to separate every
  target. It draws retention coefficients, peak widths, run errors and,
  if you supply a fitted clock, timing constants. Peaks outside the
  calibrated range are reported next to the probability and never change
  it ([\#93](https://github.com/JamesHWade/measure/issues/93),
  [\#100](https://github.com/JamesHWade/measure/issues/100)).

- New
  [`measure_retention_clock_fit()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_clock_fit.md)
  estimates the column hold-up time, the inlet delay or both along with
  the retention coefficients of every analyte. It reports a standard
  error that allows for errors shared within a program, and stops when
  the programs cannot determine the clock
  ([\#100](https://github.com/JamesHWade/measure/issues/100)).

- Compare measured chromatograms with predicted peak times and widths in
  [`vignette("lc-separation")`](https://jameshwade.github.io/measure/dev/articles/lc-separation.md).
  The guides also show how to read an integration window, choose an IR
  band and inspect MS1 evidence
  ([\#277](https://github.com/JamesHWade/measure/issues/277)).

- In
  [`vignette("lc-separation")`](https://jameshwade.github.io/measure/dev/articles/lc-separation.md),
  use 30 scouting gradients to predict which pair of peaks will be
  hardest to separate, then check the prediction against the measured
  peaks ([\#100](https://github.com/JamesHWade/measure/issues/100)).

- [`measure_retention_width_fit()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_width_fit.md)
  can estimate a constant contribution to peak variance alongside the
  effective plate count. Use `width_model = "variance-floor"` to fit
  both from scouting widths
  ([\#100](https://github.com/JamesHWade/measure/issues/100)).

- Use `loss = "minutes"` in
  [`measure_retention_fit()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_fit.md)
  to minimize squared detector-time errors directly.
  [`measure_retention_timing()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_timing.md)
  now accepts the same model and loss choices for grouped comparisons
  ([\#100](https://github.com/JamesHWade/measure/issues/100)).

- [`measure_retention_fit()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_fit.md)
  and
  [`measure_retention_time()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_method.md)
  now support a quadratic relationship between log retention factor and
  solvent fraction. Width and separation predictions use the same fitted
  law. Linear solvent strength remains the default
  ([\#100](https://github.com/JamesHWade/measure/issues/100)).

- [`measure_retention_timing()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_timing.md)
  compares hold-up and gradient delays across scouting runs. It refits
  each target with entire groups of programs left out and reports timing
  errors in minutes
  ([\#100](https://github.com/JamesHWade/measure/issues/100)).

- [`measure_predict_separation()`](https://jameshwade.github.io/measure/dev/reference/measure_predict_separation.md)
  estimates resolution between adjacent targets on a new LC gradient. If
  a target does not elute, the result retains each prediction and
  withholds all pair comparisons
  ([\#93](https://github.com/JamesHWade/measure/issues/93),
  [\#100](https://github.com/JamesHWade/measure/issues/100)).

- [`measure_retention_width_fit()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_width_fit.md)
  estimates a peak-width model from scouting observations and predicts
  FWHM in minutes. The fitted plate count is specific to the analyte and
  system ([\#100](https://github.com/JamesHWade/measure/issues/100),
  [\#108](https://github.com/JamesHWade/measure/issues/108)).

- [`measure_retention_track()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_track.md)
  prepares a correspondence track for retention fitting. It keeps
  assignment revisions and withholds ambiguous or conflicting peaks from
  estimation ([\#98](https://github.com/JamesHWade/measure/issues/98),
  [\#100](https://github.com/JamesHWade/measure/issues/100)).

- [`measure_retention_fit()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_fit.md)
  fits a linear solvent strength model to one analyte across scouting
  runs. Inspect residuals, excluded observations and standard errors,
  then use [`predict()`](https://rdrr.io/r/stats/predict.html) on a new
  gradient ([\#100](https://github.com/JamesHWade/measure/issues/100)).

- [`measure_retention_method()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_method.md)
  and
  [`measure_retention_time()`](https://jameshwade.github.io/measure/dev/reference/measure_retention_method.md)
  predict retention under binary LC gradients from known linear solvent
  strength coefficients. Predictions distinguish a peak at the
  acquisition endpoint from one outside the available window
  ([\#100](https://github.com/JamesHWade/measure/issues/100)).

- [`measure_gradient_program()`](https://jameshwade.github.io/measure/dev/reference/measure_gradient_program.md)
  reports solvent use by phase and channel with
  `tidy(program, "solvent")`. It rejects ambiguous solvent names and
  out-of-range fractions
  ([\#92](https://github.com/JamesHWade/measure/issues/92)).

- [`measure_method_extend()`](https://jameshwade.github.io/measure/dev/reference/measure_method_extend.md)
  adds candidates to a saved, seeded scouting design and verifies that
  the earlier programs replay exactly
  ([\#92](https://github.com/JamesHWade/measure/issues/92)).

- [`measure_method_space()`](https://jameshwade.github.io/measure/dev/reference/measure_method_space.md)
  can limit total instrument time and solvent volume across analysis,
  flushing and equilibration
  ([\#92](https://github.com/JamesHWade/measure/issues/92)).

- [`measure_separation_objectives()`](https://jameshwade.github.io/measure/dev/reference/measure_separation_objectives.md)
  and
  [`measure_ms_separation()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_separation.md)
  compare planned and reported resource use and can require a feasible
  method for acceptance. Both check peak times against the reported run
  ([\#93](https://github.com/JamesHWade/measure/issues/93)).

- [`measure_read_mzml()`](https://jameshwade.github.io/measure/dev/reference/measure_read_mzml.md)
  uses the native record parser for scan start times. Equivalent decimal
  representations preserve the same double, and nonzero times that
  underflow to zero now raise an error
  ([\#248](https://github.com/JamesHWade/measure/issues/248)).

- [`measure_write_mzml()`](https://jameshwade.github.io/measure/dev/reference/measure_write_mzml.md)
  exports one centroid MS1 stream to a new mzML file. It preserves
  ragged point arrays in scan order, records sample and source
  identifiers and can check the result against the PSI schema before
  publishing it
  ([\#107](https://github.com/JamesHWade/measure/issues/107)).

- [`measure_read_mzml()`](https://jameshwade.github.io/measure/dev/reference/measure_read_mzml.md)
  can validate file structure and references against a local copy of the
  mzML 1.1.0 schema. The parser declaration records the schema digest
  when validation succeeds
  ([\#87](https://github.com/JamesHWade/measure/issues/87),
  [\#107](https://github.com/JamesHWade/measure/issues/107)).

- [`measure_correspondence()`](https://jameshwade.github.io/measure/dev/reference/measure_correspondence.md)
  resolves tied MS matches consistently when spectra or centroids change
  order. Rescaling intensities before matching keeps very large and very
  small signals subject to the cosine threshold
  ([\#242](https://github.com/JamesHWade/measure/issues/242)).

- [`measure_correspondence()`](https://jameshwade.github.io/measure/dev/reference/measure_correspondence.md)
  now checks declared methods across a track before matching a reference
  through a member whose method is unknown
  ([\#234](https://github.com/JamesHWade/measure/issues/234)).

- [`measure_ms_coherence()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_coherence.md)
  compares ion traces with a selected peak and returns the original apex
  scan, a reduced spectrum and the evidence for including or excluding
  each ion ([\#99](https://github.com/JamesHWade/measure/issues/99)).

- [`measure_ms_separation()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_separation.md)
  checks neighboring MS1 signals against a declared resolution threshold
  using measured peak widths and per-ion retention windows. It keeps the
  contributing scans and distinguishes coincident peaks from missing
  evidence. For peak tables, use
  `measure_separation_objectives(require_complete = TRUE)` to withhold
  pair comparisons when a required peak is unavailable
  ([\#93](https://github.com/JamesHWade/measure/issues/93)).

- `measure_ms_targets(peak_shape = TRUE)` reports the apex scan,
  prominence and interpolated width at half height for a single peak.
  Multiple local maxima remain visible without a width estimate
  ([\#99](https://github.com/JamesHWade/measure/issues/99)).

- [`measure_ms_targets()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_targets.md)
  reports raw MS1 peak heights, areas, competing candidates and source
  points for declared ions and retention windows
  ([\#99](https://github.com/JamesHWade/measure/issues/99)).

- [`measure_read_mzml()`](https://jameshwade.github.io/measure/dev/reference/measure_read_mzml.md)
  reads a single centroid MS1 run with the optional xml2 package. Native
  acquisition bundles retain the source digest, parser declaration,
  spectrum IDs and point order
  ([\#53](https://github.com/JamesHWade/measure/issues/53),
  [\#85](https://github.com/JamesHWade/measure/issues/85)).

- Extended
  [`register_measure_step()`](https://jameshwade.github.io/measure/dev/reference/register_measure_step.md)
  and
  [`register_measure_pack()`](https://jameshwade.github.io/measure/dev/reference/register_measure_pack.md)
  with structured applicability metadata
  ([`measure_step_applicability()`](https://jameshwade.github.io/measure/dev/reference/measure_step_applicability.md),
  [`measure_pack_applicability()`](https://jameshwade.github.io/measure/dev/reference/measure_pack_applicability.md)),
  annotated all 100 core `step_measure_*()` steps, and added
  [`measure_applicable_steps()`](https://jameshwade.github.io/measure/dev/reference/measure_applicable_steps.md),
  [`measure_applicable_packs()`](https://jameshwade.github.io/measure/dev/reference/measure_applicable_packs.md),
  and optional `check_measure_recipe(check_applicability = TRUE)`
  evaluation
  ([\#233](https://github.com/JamesHWade/measure/issues/233)).

- Added external parser declarations
  ([`measure_parser_declaration()`](https://jameshwade.github.io/measure/dev/reference/measure_parser_declaration.md),
  [`measure_parser()`](https://jameshwade.github.io/measure/dev/reference/measure_parser.md),
  [`measure_set_parser()`](https://jameshwade.github.io/measure/dev/reference/measure_parser.md)),
  structural bundle conformance checking from R and the command line
  ([`check_measure_bundle()`](https://jameshwade.github.io/measure/dev/reference/check_measure_bundle.md),
  [`measure_bundle_checker_script()`](https://jameshwade.github.io/measure/dev/reference/measure_bundle_checker_script.md)),
  reference valid/invalid conformance fixtures, a Producer Guide
  article, and `source_record` provenance propagation into
  [`measure_results()`](https://jameshwade.github.io/measure/dev/reference/measure_results.md)
  and
  [`measure_report_sections()`](https://jameshwade.github.io/measure/dev/reference/measure_report_sections.md)
  ([\#232](https://github.com/JamesHWade/measure/issues/232)).

- Added optional, explicitly declared published-vocabulary annotations
  via
  [`measure_vocabularies()`](https://jameshwade.github.io/measure/dev/reference/measure_vocabularies.md),
  [`register_measure_vocabulary()`](https://jameshwade.github.io/measure/dev/reference/register_measure_vocabulary.md),
  [`measure_role_vocabulary_map()`](https://jameshwade.github.io/measure/dev/reference/measure_role_vocabulary_map.md),
  [`measure_term()`](https://jameshwade.github.io/measure/dev/reference/measure_term.md),
  [`measure_annotations()`](https://jameshwade.github.io/measure/dev/reference/measure_annotations.md),
  [`validate_measure_annotations()`](https://jameshwade.github.io/measure/dev/reference/validate_measure_annotations.md),
  and
  [`measure_annotate()`](https://jameshwade.github.io/measure/dev/reference/measure_annotate.md),
  with integrity- checked native bundle sidecar round-trip support
  across scalar records, nD measurements, acquisitions, and processed
  results ([\#231](https://github.com/JamesHWade/measure/issues/231)).

- Core measurement classes (`measure_tbl`, `measure_list`,
  `measure_nd_tbl`, and `measure_nd_list`) now construct via
  [`tibble::new_tibble()`](https://tibble.tidyverse.org/reference/new_tibble.html)
  and implement
  [`pillar::tbl_sum()`](https://pillar.r-lib.org/reference/tbl_sum.html),
  [`vctrs::vec_restore()`](https://vctrs.r-lib.org/reference/vec_proxy.html),
  [`vctrs::vec_ptype2()`](https://vctrs.r-lib.org/reference/vec_ptype2.html),
  [`vctrs::vec_cast()`](https://vctrs.r-lib.org/reference/vec_cast.html),
  [`dplyr::dplyr_reconstruct()`](https://dplyr.tidyverse.org/reference/dplyr_extending.html),
  and `[` methods so `vctrs` and `dplyr` operations preserve class
  invariants or downgrade cleanly to plain tibbles
  ([\#215](https://github.com/JamesHWade/measure/issues/215),
  [\#217](https://github.com/JamesHWade/measure/issues/217)).

- All recipe steps now implement
  [`required_pkgs()`](https://generics.r-lib.org/reference/required_pkgs.html)
  and validate `new_data` columns with
  [`recipes::check_new_data()`](https://recipes.tidymodels.org/reference/check_new_data.html),
  backed by a shared step-contract test suite
  ([\#213](https://github.com/JamesHWade/measure/issues/213),
  [\#217](https://github.com/JamesHWade/measure/issues/217)).

- Argument validation and error reporting now use
  [`rlang::arg_match()`](https://rlang.r-lib.org/reference/arg_match.html),
  [`rlang::check_installed()`](https://rlang.r-lib.org/reference/is_installed.html),
  [`rlang::check_dots_empty()`](https://rlang.r-lib.org/reference/check_dots_empty.html),
  and caller-aware
  [`cli::cli_abort()`](https://cli.r-lib.org/reference/cli_abort.html)
  across the package
  ([\#212](https://github.com/JamesHWade/measure/issues/212),
  [\#214](https://github.com/JamesHWade/measure/issues/214),
  [\#217](https://github.com/JamesHWade/measure/issues/217)).

- Documentation, `DESCRIPTION`, and examples were updated for CRAN
  checks, replacing `\dontrun{}` blocks with runnable examples or
  `@examplesIf` guards and filling in missing `@return` documentation
  ([\#216](https://github.com/JamesHWade/measure/issues/216),
  [\#217](https://github.com/JamesHWade/measure/issues/217)).

- [`measure_record_curves()`](https://jameshwade.github.io/measure/dev/reference/measure_record_curves.md)
  extracts a provenance-linked, recipe-ready curve table from a
  `measure_record`, and
  [`measure_quantify_batch()`](https://jameshwade.github.io/measure/dev/reference/measure_quantify_batch.md)
  runs external calibration, dilution back-calculation, QC verification,
  and report export over a scalar chromatography batch with explicit
  missing, interfered, blank, and out-of-range outcomes
  ([\#203](https://github.com/JamesHWade/measure/issues/203),
  [\#81](https://github.com/JamesHWade/measure/issues/81),
  [\#84](https://github.com/JamesHWade/measure/issues/84)).

- [`measure_calibration_fit()`](https://jameshwade.github.io/measure/dev/reference/measure_calibration_fit.md)
  now accepts optional `revision` and `conc_unit` metadata, records
  `conc_range`, and aligns custom numeric `weights` across
  `sample_type_col` and `NA` filtering.
  [`measure_calibration_predict()`](https://jameshwade.github.io/measure/dev/reference/measure_calibration_predict.md)
  adds optional `flag_range = TRUE` classification and safely handles
  `NA` responses for quadratic models.
  [`measure_calibration_verify()`](https://jameshwade.github.io/measure/dev/reference/measure_calibration_verify.md)
  now fails `overall_pass` when any QC response is missing.

- Fixed [`print()`](https://rdrr.io/r/base/print.html) pluralization
  formatting in
  [`step_measure_dilution_correct()`](https://jameshwade.github.io/measure/dev/reference/step_measure_dilution_correct.md),
  [`step_measure_surrogate_recovery()`](https://jameshwade.github.io/measure/dev/reference/step_measure_surrogate_recovery.md),
  and
  [`step_measure_standard_addition()`](https://jameshwade.github.io/measure/dev/reference/step_measure_standard_addition.md),
  and ensured missing assessment rows fail validation report status
  checks.

- The Python companion package `measure-spectra` supports spectroscopy
  preprocessing in mlfeatures and scikit-learn pipelines
  ([\#208](https://github.com/JamesHWade/measure/issues/208)).

- The infrared band guide uses a measured transmittance spectrum to
  calculate a baseline-corrected absorbance band area and export its
  evidence ([\#202](https://github.com/JamesHWade/measure/issues/202)).

- [`measure_read_jcamp()`](https://jameshwade.github.io/measure/dev/reference/measure_read_jcamp.md)
  imports infrared spectra with their units and source file digest.
  [`measure_jcamp_headers()`](https://jameshwade.github.io/measure/dev/reference/measure_read_jcamp.md)
  exposes the original declarations, and
  [`measure_write_jcamp()`](https://jameshwade.github.io/measure/dev/reference/measure_write_jcamp.md)
  exports a selected curve
  ([\#201](https://github.com/JamesHWade/measure/issues/201)).

- [`measure_results()`](https://jameshwade.github.io/measure/dev/reference/measure_results.md)
  wraps a processed measurement channel for plotting and per-sample
  summaries.
  [`render_measure_report()`](https://jameshwade.github.io/measure/dev/reference/render_measure_report.md)
  writes those results to HTML or Word. Technique packs can add tables
  and plots with a method for
  [`measure_report_sections()`](https://jameshwade.github.io/measure/dev/reference/measure_report_sections.md)
  ([\#185](https://github.com/JamesHWade/measure/issues/185),
  [\#187](https://github.com/JamesHWade/measure/issues/187)).

- Moving-average and median smoothing, despiking, shift alignment,
  finite and gap derivatives, and airPLS and arPLS baseline correction
  now accept
  [`tune::tune()`](https://hardhat.tidymodels.org/reference/tune.html)
  for their advertised controls.
  [`smooth_window()`](https://jameshwade.github.io/measure/dev/reference/smooth_window.md)
  generates odd widths for filters that require a central point
  ([\#193](https://github.com/JamesHWade/measure/issues/193)).

- Preprocessing steps that learn a value at each measurement location
  now check the ordered coordinates at training and prediction. This
  prevents shifted spectra from being processed or labelled on the wrong
  grid. For older fitted steps that did not record their grid, prep the
  recipe again with its training data
  ([\#192](https://github.com/JamesHWade/measure/issues/192)).

- `step_measure_channel_combine(strategy = "stack")` preserves each
  channel’s coordinates, including when channels have different lengths.
  Weighted sums and means require matching locations within each sample
  ([\#192](https://github.com/JamesHWade/measure/issues/192)).

- [`step_measure_parafac()`](https://jameshwade.github.io/measure/dev/reference/step_measure_parafac.md)
  now fits all component scores jointly when baking. Scores can change
  for overlapping component loadings. Linearly dependent loadings use
  the least-squares solution with the smallest Euclidean norm
  ([\#194](https://github.com/JamesHWade/measure/issues/194)).

- [`step_measure_parafac()`](https://jameshwade.github.io/measure/dev/reference/step_measure_parafac.md)
  and
  [`step_measure_tucker()`](https://jameshwade.github.io/measure/dev/reference/step_measure_tucker.md)
  now fit and project measurements with two or three axes. Both steps
  and the two-axis
  [`step_measure_mcr_als()`](https://jameshwade.github.io/measure/dev/reference/step_measure_mcr_als.md)
  use training coordinates to place each prediction value, so point rows
  can be reordered without changing scores
  ([\#192](https://github.com/JamesHWade/measure/issues/192),
  [\#195](https://github.com/JamesHWade/measure/issues/195)).

- [`render_validation_report()`](https://jameshwade.github.io/measure/dev/reference/render_validation_report.md)
  uses the caller’s R libraries when Quarto renders a report. This lets
  both templates find `measure` when it is installed in a temporary or
  project-specific library
  ([\#186](https://github.com/JamesHWade/measure/issues/186)).

- Matrix-based preprocessing steps now reject samples with different
  point counts. Previously, a short signal could be repeated to fill a
  matrix row and produce results for points that were never measured
  ([\#180](https://github.com/JamesHWade/measure/issues/180)).

- [`step_measure_msc()`](https://jameshwade.github.io/measure/dev/reference/step_measure_msc.md)
  now centers a flat spectrum reliably when its fitted slope is zero.
  [`step_measure_savitzky_golay()`](https://jameshwade.github.io/measure/dev/reference/step_measure_savitzky_golay.md)
  honors `skip = TRUE` on new data and checks that its filter settings
  are finite integers
  ([\#180](https://github.com/JamesHWade/measure/issues/180)).

- `step_measure_peaks_detect(algorithm = "cwt")` supports tuning the
  ridge SNR, minimum ridge length, allowed gap, noise window and noise
  quantile. Put `tune::tune("ridge_snr")` inside
  `algorithm_params$min_snr` to vary the wavelet threshold in a recipe
  ([\#181](https://github.com/JamesHWade/measure/issues/181)).

- Prominence detection can end an integration window when the signal
  returns to a known baseline. Supply `boundary_baseline` and
  `boundary_tolerance` in `algorithm_params` to keep a separated,
  filtered-out neighbor from contributing to the area. The default still
  uses valleys between retained peaks
  ([\#131](https://github.com/JamesHWade/measure/issues/131)).

- [`measure_slice_table()`](https://jameshwade.github.io/measure/dev/reference/measure_summary_table.md)
  returns one row per measurement point, and
  [`measure_summary_table()`](https://jameshwade.github.io/measure/dev/reference/measure_summary_table.md)
  summarizes the values for each sample
  ([\#189](https://github.com/JamesHWade/measure/issues/189)).

- `step_measure_input_long(pad = TRUE)` brings multidimensional samples
  onto the coordinate tuples observed in the current batch. An absent
  tuple receives a missing signal. The step checks for repeated tuples
  before padding
  ([\#182](https://github.com/JamesHWade/measure/issues/182)).

- [`step_measure_input_wide()`](https://jameshwade.github.io/measure/dev/reference/step_measure_input_wide.md)
  keeps each input row as a separate sample and pairs its values with
  the axis in the column order learned at prep time
  ([\#183](https://github.com/JamesHWade/measure/issues/183)).

- Use
  [`set_measure_value_metadata()`](https://jameshwade.github.io/measure/dev/reference/set_measure_value_metadata.md)
  to declare what the values in a measurement column represent and
  [`measure_value_metadata()`](https://jameshwade.github.io/measure/dev/reference/measure_value_metadata.md)
  to read the declaration. Compatible declarations survive row slicing
  and binding.

- Moving-average, median, Gaussian and Fourier smoothing, and ALS and
  polynomial baseline correction, retain a declared value unit.
  Sample-wise normalization marks declared values as normalized. If a
  divisor is unusable, the step reports the affected sample before
  returning a mislabeled column.

- Savitzky–Golay smoothing at order zero preserves a declared signal
  unit. Positive-order Savitzky–Golay, finite-difference and gap
  derivatives mark the result as a signal derivative. Their output unit
  is left unspecified.

## measure 0.0.1.9003

- Guides and the homepage now pair preprocessing, records, acquisitions
  and validation examples with labeled plots, captions and descriptive
  alt text. Revised prose distinguishes source absorbance, arbitrary
  coordinates and simulated results from physical qualification
  ([\#169](https://github.com/JamesHWade/measure/issues/169)).

- Native bundle readers recognize symbolic links on Windows as well as
  Unix-like systems. Scalar and nD writers preserve existing
  dangling-link destinations.

- [`measure_acquisition()`](https://jameshwade.github.io/measure/dev/reference/measure_acquisition.md)
  links raw ragged MS scans and two-dimensional arrays to declared
  samples, injections, channels and sources. Scan order, raw numeric
  storage, missing versus acquired-empty scans and per-point saturation
  and source references remain explicit
  ([\#162](https://github.com/JamesHWade/measure/issues/162)).

- The acquisition/MS guide maps raw source records to ragged MS scans
  and an independently sampled array, saves and reloads the acquisition,
  then traces each selected centroid result to its contributing points
  and source ordinals. Missingness, saturation, declared m/z conventions
  and interpretation limits remain visible
  ([\#162](https://github.com/JamesHWade/measure/issues/162)).

- Acquisition interchange has a public installed-R/Python qualification
  profile with fixed binary64 truth, typed raw acquisitions, independent
  trace checks, reverse/reorder controls and corruption rejection. CI
  also runs the tools outside the checkout from paths containing spaces
  ([\#162](https://github.com/JamesHWade/measure/issues/162)).

- [`write_measure_acquisition()`](https://jameshwade.github.io/measure/dev/reference/measure-acquisition-bundle.md)
  and
  [`read_measure_acquisition()`](https://jameshwade.github.io/measure/dev/reference/measure-acquisition-bundle.md)
  preserve linked raw acquisitions in a fixed native CSV/TSV profile.
  Typed values, numerical states, masks, point/source links and metadata
  survive readback; publication is exclusive and selected-file reads use
  one cumulative byte limit
  ([\#162](https://github.com/JamesHWade/measure/issues/162)).

- [`measure_ms_trace()`](https://jameshwade.github.io/measure/dev/reference/measure_ms_trace.md)
  calculates explicitly selected centroid TIC/XIC traces with scan and
  point contributor links. Missing scans, empty spectra/windows, missing
  intensities and known or unknown saturation remain distinguishable;
  profile integration and detector synchronization are not inferred
  ([\#162](https://github.com/JamesHWade/measure/issues/162)).

- [`write_measure_nd()`](https://jameshwade.github.io/measure/dev/reference/measure-nd-bundle.md)
  and
  [`read_measure_nd()`](https://jameshwade.github.io/measure/dev/reference/measure-nd-bundle.md)
  preserve supported nD tables and collections in a native CSV or TSV
  bundle, including column storage types, finite numerical values,
  signed zero, missing/nonfinite states, member and point order,
  dimension metadata, list labels and empty prototypes
  ([\#154](https://github.com/JamesHWade/measure/issues/154)).

- [`measure_fold()`](https://jameshwade.github.io/measure/dev/reference/measure_fold.md)
  retains each measurement’s coordinates and metadata after unfolding a
  collection, including unequal grids and lengths. Valid reordered point
  indices restore their original coordinate/value association;
  incomplete mappings and malformed metadata fail clearly
  ([\#145](https://github.com/JamesHWade/measure/issues/145)).

- [`measure_grid_info()`](https://jameshwade.github.io/measure/dev/reference/measure_grid_info.md)
  reports dimensionality from the validated prototype of an empty nD
  collection, agreeing with
  [`measure_ndim()`](https://jameshwade.github.io/measure/dev/reference/measure_ndim.md)
  after filtering or restoring an empty 3D list
  ([\#153](https://github.com/JamesHWade/measure/issues/153)).

- [`measure_ndim()`](https://jameshwade.github.io/measure/dev/reference/measure_ndim.md)
  and empty nD list subsets retain their validated dimensional prototype
  through list filtering, vctrs slicing and recipe baking. Empty 3D
  collections print as 3D; subsetting keeps strict vctrs index rules
  ([\#151](https://github.com/JamesHWade/measure/issues/151)).

- [`measure_project()`](https://jameshwade.github.io/measure/dev/reference/measure_project.md)
  validates dimensions, flags and scalar summaries before combining
  results. List outputs retain compatible axes; ordinary R all-missing
  mean/sum behavior is explicit
  ([\#145](https://github.com/JamesHWade/measure/issues/145)).

- [`measure_slice()`](https://jameshwade.github.io/measure/dev/reference/measure_slice.md)
  rejects ambiguous selectors and incomplete predicate masks instead of
  recycling them or inserting missing rows. Heterogeneous list
  reductions fail with guidance for retaining axes or mapping separately
  ([\#145](https://github.com/JamesHWade/measure/issues/145)).

- [`new_measure_nd_tbl()`](https://jameshwade.github.io/measure/dev/reference/new_measure_nd_tbl.md)
  rejects malformed numbered dimensions and ambiguous dimension
  metadata. nD list construction and grid inspection validate mutable
  payloads; unknown coordinates stay visible in grid summaries and
  cannot establish a regular grid
  ([\#145](https://github.com/JamesHWade/measure/issues/145)).

- A runnable analytical-records guide demonstrates reinjections,
  detector channels, interleaved curve import, source references, native
  roundtrips, and direct use of independent curves in recipes.

- [`write_measure_record()`](https://jameshwade.github.io/measure/dev/reference/record-bundle.md)
  and
  [`read_measure_record()`](https://jameshwade.github.io/measure/dev/reference/record-bundle.md)
  provide a versioned CSV/TSV bundle with explicit schemas, payload
  hashes, total read limits, and exact numeric roundtrips. Writes
  preserve existing destinations and commit the manifest last;
  incomplete and structurally invalid bundles fail clearly
  ([\#107](https://github.com/JamesHWade/measure/issues/107)).

- [`measure_record_from_long()`](https://jameshwade.github.io/measure/dev/reference/measure_record_from_long.md)
  and
  [`read_measure_record_delim()`](https://jameshwade.github.io/measure/dev/reference/read_measure_record_delim.md)
  import explicitly mapped scalar curves. CSV/TSV imports preserve text
  IDs, hash the exact source bytes, and retain parsed-record row
  references. Numeric parsing rejects malformed, nonfinite, overflowing,
  or underflowing tokens
  ([\#107](https://github.com/JamesHWade/measure/issues/107)).

- [`measure_record()`](https://jameshwade.github.io/measure/dev/reference/measure_record.md)
  connects explicit sample, injection, channel, source, and curve
  identities. Independent one-dimensional grids, declared units, missing
  metadata, and source-row references are validated without aligning
  points or inferring identities
  ([\#81](https://github.com/JamesHWade/measure/issues/81),
  [\#107](https://github.com/JamesHWade/measure/issues/107)).

- ALS and airPLS use a sparse mixed-system solver to bound memory for
  long traces and preserve affine signals at large penalties. Their
  defaults and iteration rules are unchanged. Numerically unresolved
  systems fail with a clear error
  ([\#136](https://github.com/JamesHWade/measure/issues/136)).

- Prominence-based peak detection clips integration bounds between
  adjacent retained peaks. Original prominence contours are stored
  separately, preserving prominence calculations and refined SEC
  integration windows. Filtered-out neighbors and baseline/noise effects
  still require care
  ([\#131](https://github.com/JamesHWade/measure/issues/131)).

- `measure` now requires R 4.5.0 or later
  ([\#132](https://github.com/JamesHWade/measure/issues/132)).

- [`step_measure_baseline_custom()`](https://jameshwade.github.io/measure/dev/reference/step_measure_baseline_custom.md)
  now supports declared custom arguments through tuning discovery,
  custom IDs, parameter extraction, finalization, and prep/bake.
  Unresolved markers and malformed declarations fail clearly. Formula
  arguments use a private invocation environment, preserving caller
  bindings and ordinary function scoping across repeated baking
  ([\#124](https://github.com/JamesHWade/measure/issues/124)).

- The preprocessing, baseline, internal-class, and multidimensional
  guides now run their examples. A new technique-pack guide demonstrates
  public extension APIs. Python examples check the optional backend, and
  loading measure no longer overwrites `RETICULATE_PYTHON`. The baseline
  guide uses fixed custom arguments while nested custom-argument tuning
  is tracked in
  [\#124](https://github.com/JamesHWade/measure/issues/124).

- `step_measure_peaks_detect(algorithm = "cwt")` now detects peaks
  through Mexican-hat wavelets and persistent scale ridges, with local
  noise scoring, explicit sample-width controls, missing-data
  separation, and bounded work. See
  [`?peak_detection_cwt`](https://jameshwade.github.io/measure/dev/reference/peak_detection_cwt.md)
  for parameter units and practical limits.

- Fitted peak areas now integrate the fitted component over explicit
  finite bounds. Detected bases remain available separately, and stored
  row metadata preserves component-aware reintegration after filtering
  or serialization. Built-in models respect finite area ranges,
  including translated narrow EMG and Lorentzian peaks
  ([\#121](https://github.com/JamesHWade/measure/issues/121)).

- [`optimize_deconvolution()`](https://jameshwade.github.io/measure/dev/reference/optimize_deconvolution.md)
  now preserves the initial component order with every optimizer when
  `constrain_positions = TRUE`, including model-specific bounds and
  fixed parameters. Final centers may coincide; component identities and
  model assignments remain attached to their original slots
  ([\#117](https://github.com/JamesHWade/measure/issues/117)).

- EMG deconvolution no longer caps precursor amplitude using the
  observed apex. Reported `location` and `height` now describe the
  fitted component apex within the measured range.

- [`emg_peak_model()`](https://jameshwade.github.io/measure/dev/reference/emg_peak_model.md)
  now evaluates the correctly signed Gaussian-exponential convolution
  and remains numerically stable as `tau` approaches zero
  ([\#119](https://github.com/JamesHWade/measure/issues/119)).

- [`new_peaks_tbl()`](https://jameshwade.github.io/measure/dev/reference/new_peaks_tbl.md)
  and
  [`new_peaks_list()`](https://jameshwade.github.io/measure/dev/reference/new_peaks_list.md)
  are now public constructors for technique packs. Peak tables can
  include additional technique-specific columns
  ([\#110](https://github.com/JamesHWade/measure/issues/110)).

- [`optimize_deconvolution()`](https://jameshwade.github.io/measure/dev/reference/optimize_deconvolution.md)
  now returns Nelder-Mead parameters, predictions, and objective values
  from the same constrained fit
  ([\#119](https://github.com/JamesHWade/measure/issues/119)).

- [`step_measure_peaks_detect()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_detect.md)
  and
  [`step_measure_peaks_deconvolve()`](https://jameshwade.github.io/measure/dev/reference/step_measure_peaks_deconvolve.md)
  now expose detection thresholds, fit quality, and iteration limits to
  `tune` through dials parameters
  ([\#116](https://github.com/JamesHWade/measure/issues/116)).
  Unresolved tuning calls are retained in list columns when inspecting
  untrained steps with
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html).

- [`step_measure_savitzky_golay()`](https://jameshwade.github.io/measure/dev/reference/step_measure_savitzky_golay.md)
  now preserves the centered input locations after trimming edge points
  and rejects measurements with inconsistent axes
  ([\#113](https://github.com/JamesHWade/measure/issues/113)).
