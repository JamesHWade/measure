# measure 0.0.1.9005

* LC-DAD/PDA analysis now covers a run from the raw array to a concentration, and
  each result says whether its answer can be used (#88). The new guide
  `vignette("howto-lc-dad")` shows a measured mixture and a pair that cannot be
  resolved.

  * `measure_dad_deconvolve()` separates overlapping peaks. Its `status` tells
    resolved peaks from an ambiguous count, components that cannot be told apart,
    a fit that did not converge, saturation and too little signal. Every count that
    was tried stays in `candidates`.
  * `engine = "mocca2"` runs the optional Python package MOCCA2. It was checked
    with version 0.1.18. `measure_dad_engines()` lists what each engine supports.
    Python is not needed for anything else.
  * `measure_dad_prepare()` crops, combines bands, resamples, subtracts a named
    blank and corrects baselines. It keeps the raw array and a record of each step.
    `measure_dad_verify()`, `measure_dad_trace()` and `measure_dad_peaks()` are
    also new.
  * `measure_dad_settings()`, `measure_dad_process()` and `measure_dad_batch()`
    apply one set of saved choices to a preview and to a batch. A run that fails
    does not stop the others.
  * `measure_dad_observations()` passes components to `measure_correspondence()`.
    `measure_dad_refine()` shares one spectrum per compound between runs, and
    `measure_dad_quantify()` calibrates with an external or internal standard.
    Results that are not usable lose their numbers on the way.
  * `write_measure_dad_evidence()` and `read_measure_dad_evidence()` save a result
    as text files and restore it unchanged.

  * `measure_dad_deconvolve()` no longer rests on one peak shape (#370). With
    `shape = "auto"`, the new default, it tries `"fraser_suzuki"` and `"ghvl"` when
    `"bemg"` misses the data. Fewer results are withheld. A result is also held
    back when two shapes fit equally well but give different areas.
    `shape_comparison` lists every fit.

  * Blank subtraction and component spectra are now checked on measured runs with
    pure standards (#371). The data are in `inst/extdata/dad-aldehydes`. The
    spectra agree with the standards, but every result is withheld because the
    peaks are thousands of times stronger than the noise.

* `ghvl_peak_model()` is a new peak model for an overloaded column: a Gaussian
  that leans forward or back as more sample is injected (#370). It is also
  available as `"ghvl"` in `step_measure_peaks_deconvolve()`.

* Breaking changes to the DAD functions that were on `main` but not in this file:

  * `measure_dad_deconvolve()` no longer calls two overlapping peaks with the same
    spectrum `"single_component"`. They are `"ambiguous_count"`, or
    `"unidentifiable"` if you ask for two. `"unresolved_collinear"` is gone.
  * `blank` must be a run prepared with `measure_dad_prepare()` and a `run_id`. A
    bare matrix is refused.
  * `time_range` applies after the baseline, so a baseline sees the whole run and
    not only the peak. Use `measure_dad_prepare(time_range = )` to crop first.
  * In the result, `conditions` replaces `warnings`, `engine` and `settings` hold
    `method` and `shape`, and `signal` holds the blank and the baseline.
    `measure_dad_purity()` lists both in `operations`.
  * Arguments after `data` must be named.

* `measure_dad_purity()` no longer counts the slope of a broad peak as noise, which
  could hide a small impurity (#363). It also reports a second spectrum when the
  evidence is weak. `possible_rank` is new.

* The DAD and peak-model help pages cite the MOCCA2 paper correctly: Oboril et al.
  (2024), <https://doi.org/10.1039/D4DD00214H>.

* A second `step_measure_input_long()` works when its readings are all the same, as
  they are for a detector that is off. It used to stop with an error about mixed
  column types (#368).

* `step_measure_input_long()` keeps a measure column that has the name of its
  input column when another input step follows. Before, `col_name = "x"` for the
  input `x` became a plain list column without a message, and later steps did
  not find it (#366).

* `measure_correspondence()` now compares `predicted_location` whenever both
  observations have it, including within one method, so aligned times can correct
  drift between runs. Before, it ignored those values within a method without
  saying so. Tracks can change if you supply `predicted_location`. The new
  `rt_source` column in `edges` shows which time was compared (#356).

# measure 0.0.1.9004

* New `measure_file_format()` tells JCAMP-DX text from an Agilent OpenLab run
  when both use the `.dx` extension. `measure_read_folder()` uses it, and other
  tools can call it to pick the same reader (#312).

* `measure_read_andi_ms()` now returns `NA` for the NetCDF default fill value in
  double-precision intensities on Apple Silicon, instead of 9.97e36. It also
  refuses files whose scans share stored points, which happens when a file is
  cut down without updating `point_count`.

* `measure_method_domain()` describes the variables an optimizer can change.
  `measure_method_candidate()` checks a suggestion and keeps the original
  values with the resulting LC program. You can now budget conditioning
  separately and specify compatible equipment with flow, temperature and
  pressure limits in `measure_method_space()` (#92).

* `measure_correspondence()` handles thousands of features per run. Matching
  2,000 ion features in each of two runs takes about a second with a retention
  limit, where 400 took 9 seconds before. Results are unchanged (#353).

* New `measure_read_andi_ms()` reads ASTM E2077 / AIA ANDI-MS classic NetCDF-3
  (`.cdf`) GC-MS and LC-MS runs directly in base R without external C or
  Bioconductor dependencies, preserving scan acquisition times in seconds,
  ragged m/z and intensity arrays (both fixed and interleaved unlimited
  layouts), declared intensity units, ionization/instrument stream context, and
  source SHA-256 digests (#85).

* `autoplot()` for a prepped recipe has a new `data` argument. Supply the
  original data to compare the same samples before and after preprocessing.
  The comparison used to fail for every recipe with an input step (#322).

* `measure_read_mzml()` now supports `<indexedmzML>` files,
  `<referenceableParamGroupRef>` declarations, mixed polarities, MS1 and MSn
  scans with extracted `<precursorList>` and `<instrumentConfiguration>`
  metadata (attached via `measure_ms_metadata()`), profile and undeclared
  spectrum representations (retained raw while `measure_ms_trace()` refuses
  centroid summation on them), 32-bit integer binary arrays, empty zlib arrays,
  and non-fatal `<chromatogramList>` omission notices. Pass
  `profile = "centroid_ms1"` to enforce the strict unindexed centroid-MS1-only
  gate (#85).

* The acquisition guide now lists what OpenMS keeps, changes and drops when it
  opens a file from `measure_write_mzml()` (#107).

* Added optional MS acquisition metadata (`measure_ms_metadata()`,
  `measure_get_ms_metadata()`, `measure_set_ms_metadata()`,
  `validate_measure_ms_metadata()`) for stream-level ionization, resolution,
  paired detector time offsets, instrument/method links, and scan-level MS/MS
  precursor metadata, persisted in a backward-compatible `measure-ms-metadata`
  v1 native bundle sidecar validated by `check_measure_bundle()`, alongside
  documented open-format backend and `measure.ms` pack boundaries (#85).

* New `measure_ms_match_peaks()` matches ion peaks to the peaks of a UV or other
  detector on the same injection. It removes the time offset recorded for each
  detector and keeps every match and mismatch (#99).

* New `measure_read_omnisec()` reads the text exports of OmniSEC, the software of
  Viscotek and Malvern triple-detection systems. It returns the raw refractive
  index, light scattering and viscometer signals. The two viscometer pressures,
  which OmniSEC writes on different scales, come back in the same unit.
  `measure_omnisec_settings()` returns the solvent, flow rate, injection volume,
  concentration and dn/dc from the file.

* New `measure_correspondence_quantify()` calculates concentrations for a compound
  tracked across runs, and `measure_correspondence_peaks()` prepares its peaks for
  `measure_separation_objectives()`. Neither uses an unresolved match (#98).

* New readers take instrument files to a `measure_record()` and store the
  SHA-256 digest of each file. `measure_read_chromatogram()` reads Agilent,
  Waters, Shimadzu, Chromeleon, Varian, ANDI and Allotrope chromatograms with
  the chromConverter package. `measure_read_delim()` reads text exports with a
  preamble, a unit row, UTF-16 text or decimal commas. `measure_read_folder()`
  reads every run in a folder and lists the files it had to skip in
  `measure_import_problems()`. `measure_record_table()` then gives one row per
  injection with a measure column for each channel, ready for a recipe.

* `required_pkgs()` now reports measure for every recipe step. It also
  reports multiway for PARAFAC and Tucker decomposition and the technique
  packs that provide selected peak detectors and models (#309).

* `step_measure_baseline_airpls()`, `step_measure_baseline_arpls()` and
  `step_measure_baseline_iarpls()` now use the published weights and match
  pybaselines. `iarpls` had its weights inverted, so its baseline ran through
  the peaks and could make total area negative. `airpls` and `arpls` left total
  peak area 12% and 17% too high in a simulated chromatogram. Results from all
  three steps change. `arpls(ratio)` is deprecated because it only rescaled
  `lambda`, and `iarpls` now defaults to `max_iter = 50` and `tol = 1e-3`.

* `step_measure_baseline_als()` and the `"prominence"` peak detector now run in
  compiled code, so installing from source needs a C compiler. For 1,000 traces
  of 4,000 points, ALS takes about 3 seconds instead of 45 and peak detection 2
  seconds instead of 53. The `airpls`, `arpls`, `aspls`, `iarpls` and
  `fastchrom` baselines share the solver. Their cost now grows in proportion to
  trace length; all but `airpls` used to build dense matrices, with a cost that
  grew with its cube. Results are unchanged apart from rounding. The Matrix
  package is no longer needed.

* Added routine 2D NMR correlation plane conventions and verification
  (`measure_nmr_2d_spec()`, `measure_read_bruker_2d()`,
  `measure_nmr_2d_slice()`, `measure_nmr_2d_projections()`,
  `measure_nmr_2d_peaks()`) built on `measure_nd_tbl`, `measure_acquisition`,
  and `#232` parser declarations. Supports `COSY`, multiplicity-edited `HSQC`,
  `HMBC`, and `NOESY` with explicit `F2`/`F1` nuclei, frequencies, descending
  ppm axes, phase/sign conventions, bounded window slicing, 1D region linkage,
  and explicit folding/aliasing, `t1`-noise/ringing, and competing-assignment
  flags. Bundled an MIT-licensed 600 MHz Bruker multiplicity-edited HSQC of
  Ibuprofen (`inst/extdata/ibuprofen-bruker-hsqc/`), an independent `nmrglue`
  oracle (`tools/nmr/reference-2d.py`), and the guide "Represent and verify
  routine 2D NMR correlation planes" (#285).

* Added raw Bruker 1D NMR FID import (`measure_read_bruker_acqus()`,
  `measure_read_bruker_fid()`) with explicit `#232` parser declarations and
  source SHA-256 digests, plus replayable complex FID processing
  (`measure_process_nmr_fid()`) supporting Bruker digital-filter group-delay
  removal, apodization, zero-filling, complex FFT, auto/manual phase correction
  with pivot support, baseline correction, chemical-shift referencing, and
  decision-digest provenance. Bundled an MIT-licensed 300 MHz Bruker ¹H Aspirin
  FID fixture (`inst/extdata/aspirin-bruker-1h/`), an independent `nmrglue`
  oracle (`tools/nmr/reference-fid.py`), and the guide "Import and replayably
  process a raw 1D NMR FID" (#284).

* `measure_read_jcamp()` now reads 1D `NMR SPECTRUM` JCAMP-DX files, including
  1D `NTUPLES` blocks with IUPAC ASDF (`SQZ`/`DIF`/`DUP`) compression and line
  checkpoint verification. `step_measure_exclude()` gains `mode = "mask"` to
  retain excluded coordinates as `NA_real_` so integration cannot silently
  bridge gaps, and peak detection now stops cleanly at `NA` boundaries. A new
  guide ("Reference and integrate 1D NMR") demonstrates a referenced 400 MHz
  ¹H NMR workflow on the bundled public-domain `PCRF.jdx` spectrum (#286).

* The new guide "Check what an LC acceptance rule misses" finds a small
  unnamed feature that changes 4 of 15 passing decisions. It also compares
  gradient length with the time from one injection to the next (#93).

* `measure_separation_objectives()` can compare the expected analytes with
  peaks that have no assignment. Supply them as `unassigned` to report the
  closest pair. Set `require_unassigned = TRUE` to make that separation an
  acceptance requirement (#93).

* `step_measure_peaks_detect()` now finds peaks whose highest reading repeats,
  as in clipped or rounded signals. The `"prominence"` and `"local_maxima"`
  algorithms used to skip them. In `measure_quantify_batch()`, a contaminated
  blank with a flat-topped peak could pass and a saturated sample was reported
  as a missing peak (#282).

* New `measure_separation_probability()` predicts how likely each of many LC
  gradients is to separate every target. It draws retention coefficients, peak
  widths, run errors and, if you supply a fitted clock, timing constants.
  Peaks outside the calibrated range are reported next to the probability and
  never change it (#93, #100).

* New `measure_retention_clock_fit()` estimates the column hold-up time, the
  inlet delay or both along with the retention coefficients of every analyte.
  It reports a standard error that allows for errors shared within a program,
  and stops when the programs cannot determine the clock (#100).

* Compare measured chromatograms with predicted peak times and widths
  in `vignette("lc-separation")`. The guides also show how to read an
  integration window, choose an IR band and inspect MS1 evidence (#277).

* In `vignette("lc-separation")`, use 30 scouting gradients to predict
  which pair of peaks will be hardest to separate, then check the
  prediction against the measured peaks (#100).

* `measure_retention_width_fit()` can estimate a constant contribution to
  peak variance alongside the effective plate count. Use
  `width_model = "variance-floor"` to fit both from scouting widths (#100).

* Use `loss = "minutes"` in `measure_retention_fit()` to minimize squared
  detector-time errors directly. `measure_retention_timing()` now accepts
  the same model and loss choices for grouped comparisons (#100).

* `measure_retention_fit()` and `measure_retention_time()` now support
  a quadratic relationship between log retention factor and solvent
  fraction. Width and separation predictions use the same fitted law.
  Linear solvent strength remains the default (#100).

* `measure_retention_timing()` compares hold-up and gradient delays
  across scouting runs. It refits each target with entire groups of
  programs left out and reports timing errors in minutes (#100).

* `measure_predict_separation()` estimates resolution between adjacent
  targets on a new LC gradient. If a target does not elute, the result
  retains each prediction and withholds all pair comparisons (#93, #100).

* `measure_retention_width_fit()` estimates a peak-width model from
  scouting observations and predicts FWHM in minutes. The fitted plate
  count is specific to the analyte and system (#100, #108).

* `measure_retention_track()` prepares a correspondence track for
  retention fitting. It keeps assignment revisions and withholds
  ambiguous or conflicting peaks from estimation (#98, #100).

* `measure_retention_fit()` fits a linear solvent strength model to one
  analyte across scouting runs. Inspect residuals, excluded observations
  and standard errors, then use `predict()` on a new gradient (#100).

* `measure_retention_method()` and `measure_retention_time()` predict
  retention under binary LC gradients from known linear solvent strength
  coefficients. Predictions distinguish a peak at the acquisition endpoint
  from one outside the available window (#100).

* `measure_gradient_program()` reports solvent use by phase and channel
  with `tidy(program, "solvent")`. It rejects ambiguous solvent names and
  out-of-range fractions (#92).

* `measure_method_extend()` adds candidates to a saved, seeded scouting
  design and verifies that the earlier programs replay exactly (#92).

* `measure_method_space()` can limit total instrument time and solvent
  volume across analysis, flushing and equilibration (#92).

* `measure_separation_objectives()` and `measure_ms_separation()` compare
  planned and reported resource use and can require a feasible method for
  acceptance. Both check peak times against the reported run (#93).

* `measure_read_mzml()` uses the native record parser for scan start times.
  Equivalent decimal representations preserve the same double, and nonzero
  times that underflow to zero now raise an error (#248).

* `measure_write_mzml()` exports one centroid MS1 stream to a new mzML
  file. It preserves ragged point arrays in scan order, records sample
  and source identifiers and can check the result against the PSI schema
  before publishing it (#107).

* `measure_read_mzml()` can validate file structure and references against
  a local copy of the mzML 1.1.0 schema. The parser declaration records the
  schema digest when validation succeeds (#87, #107).

* `measure_correspondence()` resolves tied MS matches consistently when
  spectra or centroids change order. Rescaling intensities before matching
  keeps very large and very small signals subject to the cosine threshold
  (#242).

* `measure_correspondence()` now checks declared methods across a track
  before matching a reference through a member whose method is unknown
  (#234).

* `measure_ms_coherence()` compares ion traces with a selected peak and
  returns the original apex scan, a reduced spectrum and the evidence for
  including or excluding each ion (#99).

* `measure_ms_separation()` checks neighboring MS1 signals against a
  declared resolution threshold using measured peak widths and per-ion
  retention windows. It keeps the contributing scans and distinguishes
  coincident peaks from missing evidence. For peak tables, use
  `measure_separation_objectives(require_complete = TRUE)` to withhold
  pair comparisons when a required peak is unavailable (#93).

* `measure_ms_targets(peak_shape = TRUE)` reports the apex scan, prominence
  and interpolated width at half height for a single peak. Multiple local
  maxima remain visible without a width estimate (#99).

* `measure_ms_targets()` reports raw MS1 peak heights, areas, competing
  candidates and source points for declared ions and retention windows
  (#99).

* `measure_read_mzml()` reads a single centroid MS1 run with the optional
  xml2 package. Native acquisition bundles retain the source digest, parser
  declaration, spectrum IDs and point order (#53, #85).

* Extended `register_measure_step()` and `register_measure_pack()` with
  structured applicability metadata (`measure_step_applicability()`,
  `measure_pack_applicability()`), annotated all 100 core `step_measure_*()`
  steps, and added `measure_applicable_steps()`, `measure_applicable_packs()`,
  and optional `check_measure_recipe(check_applicability = TRUE)` evaluation
  (#233).

* Added external parser declarations (`measure_parser_declaration()`,
  `measure_parser()`, `measure_set_parser()`), structural bundle conformance
  checking from R and the command line (`check_measure_bundle()`,
  `measure_bundle_checker_script()`), reference valid/invalid conformance
  fixtures, a Producer Guide article, and `source_record` provenance
  propagation into `measure_results()` and `measure_report_sections()` (#232).

* Added optional, explicitly declared published-vocabulary annotations via
  `measure_vocabularies()`, `register_measure_vocabulary()`,
  `measure_role_vocabulary_map()`, `measure_term()`, `measure_annotations()`,
  `validate_measure_annotations()`, and `measure_annotate()`, with integrity-
  checked native bundle sidecar round-trip support across scalar records, nD
  measurements, acquisitions, and processed results (#231).

* Core measurement classes (`measure_tbl`, `measure_list`, `measure_nd_tbl`,
  and `measure_nd_list`) now construct via `tibble::new_tibble()` and implement
  `pillar::tbl_sum()`, `vctrs::vec_restore()`, `vctrs::vec_ptype2()`,
  `vctrs::vec_cast()`, `dplyr::dplyr_reconstruct()`, and `[` methods so
  `vctrs` and `dplyr` operations preserve class invariants or downgrade cleanly
  to plain tibbles (#215, #217).

* All recipe steps now implement `required_pkgs()` and validate `new_data`
  columns with `recipes::check_new_data()`, backed by a shared step-contract
  test suite (#213, #217).

* Argument validation and error reporting now use `rlang::arg_match()`,
  `rlang::check_installed()`, `rlang::check_dots_empty()`, and caller-aware
  `cli::cli_abort()` across the package (#212, #214, #217).

* Documentation, `DESCRIPTION`, and examples were updated for CRAN checks,
  replacing `\dontrun{}` blocks with runnable examples or `@examplesIf` guards
  and filling in missing `@return` documentation (#216, #217).

* `measure_record_curves()` extracts a provenance-linked, recipe-ready curve
  table from a `measure_record`, and `measure_quantify_batch()` runs external
  calibration, dilution back-calculation, QC verification, and report export
  over a scalar chromatography batch with explicit missing, interfered, blank,
  and out-of-range outcomes (#203, #81, #84).

* `measure_calibration_fit()` now accepts optional `revision` and `conc_unit`
  metadata, records `conc_range`, and aligns custom numeric `weights` across
  `sample_type_col` and `NA` filtering. `measure_calibration_predict()` adds
  optional `flag_range = TRUE` classification and safely handles `NA` responses
  for quadratic models. `measure_calibration_verify()` now fails `overall_pass`
  when any QC response is missing.

* Fixed `print()` pluralization formatting in `step_measure_dilution_correct()`,
  `step_measure_surrogate_recovery()`, and `step_measure_standard_addition()`,
  and ensured missing assessment rows fail validation report status checks.

* The Python companion package `measure-spectra` supports spectroscopy
  preprocessing in mlfeatures and scikit-learn pipelines (#208).

* The infrared band guide uses a measured transmittance spectrum to calculate
  a baseline-corrected absorbance band area and export its evidence (#202).

* `measure_read_jcamp()` imports infrared spectra with their units and source
  file digest. `measure_jcamp_headers()` exposes the original declarations,
  and `measure_write_jcamp()` exports a selected curve (#201).

* `measure_results()` wraps a processed measurement channel for plotting and
  per-sample summaries. `render_measure_report()` writes those results to HTML
  or Word. Technique packs can add tables and plots with a method for
  `measure_report_sections()` (#185, #187).

* Moving-average and median smoothing, despiking, shift alignment, finite
  and gap derivatives, and airPLS and arPLS baseline correction now accept
  `tune::tune()` for their advertised controls. `smooth_window()` generates
  odd widths for filters that require a central point (#193).

* Preprocessing steps that learn a value at each measurement location now
  check the ordered coordinates at training and prediction. This prevents
  shifted spectra from being processed or labelled on the wrong grid. For
  older fitted steps that did not record their grid, prep the recipe again
  with its training data (#192).

* `step_measure_channel_combine(strategy = "stack")` preserves each channel's
  coordinates, including when channels have different lengths. Weighted
  sums and means require matching locations within each sample (#192).

* `step_measure_parafac()` now fits all component scores jointly when baking.
  Scores can change for overlapping component loadings. Linearly dependent
  loadings use the least-squares solution with the smallest Euclidean norm
  (#194).

* `step_measure_parafac()` and `step_measure_tucker()` now fit and project
  measurements with two or three axes. Both steps and the two-axis
  `step_measure_mcr_als()` use training coordinates to place each prediction
  value, so point rows can be reordered without changing scores (#192, #195).

* `render_validation_report()` uses the caller's R libraries when Quarto
  renders a report. This lets both templates find `measure` when it is
  installed in a temporary or project-specific library (#186).

* Matrix-based preprocessing steps now reject samples with different point
  counts. Previously, a short signal could be repeated to fill a matrix row
  and produce results for points that were never measured (#180).

* `step_measure_msc()` now centers a flat spectrum reliably when its fitted
  slope is zero. `step_measure_savitzky_golay()` honors `skip = TRUE` on
  new data and checks that its filter settings are finite integers (#180).

* `step_measure_peaks_detect(algorithm = "cwt")` supports tuning the ridge
  SNR, minimum ridge length, allowed gap, noise window and noise quantile.
  Put `tune::tune("ridge_snr")` inside `algorithm_params$min_snr` to vary
  the wavelet threshold in a recipe (#181).

* Prominence detection can end an integration window when the signal returns
  to a known baseline. Supply `boundary_baseline` and `boundary_tolerance`
  in `algorithm_params` to keep a separated, filtered-out neighbor from
  contributing to the area. The default still uses valleys between retained
  peaks (#131).

* `measure_slice_table()` returns one row per measurement point, and
  `measure_summary_table()` summarizes the values for each sample (#189).

* `step_measure_input_long(pad = TRUE)` brings multidimensional samples
  onto the coordinate tuples observed in the current batch. An absent tuple
  receives a missing signal. The step checks for repeated tuples before
  padding (#182).

* `step_measure_input_wide()` keeps each input row as a separate sample and
  pairs its values with the axis in the column order learned at prep time
  (#183).

* Use `set_measure_value_metadata()` to declare what the values in a
  measurement column represent and `measure_value_metadata()` to read the
  declaration. Compatible declarations survive row slicing and binding.

* Moving-average, median, Gaussian and Fourier smoothing, and ALS and
  polynomial baseline correction, retain a declared value unit. Sample-wise
  normalization marks declared values as normalized. If a divisor is unusable,
  the step reports the affected sample before returning a mislabeled column.

* Savitzky–Golay smoothing at order zero preserves a declared signal unit.
  Positive-order Savitzky–Golay, finite-difference and gap derivatives mark
  the result as a signal derivative. Their output unit is left unspecified.

# measure 0.0.1.9003

* Guides and the homepage now pair preprocessing, records, acquisitions and
  validation examples with labeled plots, captions and descriptive alt text.
  Revised prose distinguishes source absorbance, arbitrary coordinates and
  simulated results from physical qualification (#169).

* Native bundle readers recognize symbolic links on Windows as well as Unix-like
  systems. Scalar and nD writers preserve existing dangling-link destinations.

* `measure_acquisition()` links raw ragged MS scans and two-dimensional arrays
  to declared samples, injections, channels and sources. Scan order, raw numeric
  storage, missing versus acquired-empty scans and per-point saturation and
  source references remain explicit (#162).

* The acquisition/MS guide maps raw source records to ragged MS scans and an
  independently sampled array, saves and reloads the acquisition, then traces
  each selected centroid result to its contributing points and source ordinals.
  Missingness, saturation, declared m/z conventions and interpretation limits
  remain visible (#162).

* Acquisition interchange has a public installed-R/Python qualification profile
  with fixed binary64 truth, typed raw acquisitions, independent trace checks,
  reverse/reorder controls and corruption rejection. CI also runs the tools
  outside the checkout from paths containing spaces (#162).

* `write_measure_acquisition()` and `read_measure_acquisition()` preserve linked
  raw acquisitions in a fixed native CSV/TSV profile. Typed values, numerical
  states, masks, point/source links and metadata survive readback; publication
  is exclusive and selected-file reads use one cumulative byte limit (#162).

* `measure_ms_trace()` calculates explicitly selected centroid TIC/XIC traces
  with scan and point contributor links. Missing scans, empty spectra/windows,
  missing intensities and known or unknown saturation remain distinguishable;
  profile integration and detector synchronization are not inferred (#162).

* `write_measure_nd()` and `read_measure_nd()` preserve supported nD tables and
  collections in a native CSV or TSV bundle, including column storage types,
  finite numerical values, signed zero, missing/nonfinite states, member and
  point order, dimension metadata, list labels and empty prototypes (#154).

* `measure_fold()` retains each measurement's coordinates and metadata after
  unfolding a collection, including unequal grids and lengths. Valid reordered
  point indices restore their original coordinate/value association; incomplete
  mappings and malformed metadata fail clearly (#145).

* `measure_grid_info()` reports dimensionality from the validated prototype of
  an empty nD collection, agreeing with `measure_ndim()` after filtering or
  restoring an empty 3D list (#153).

* `measure_ndim()` and empty nD list subsets retain their validated dimensional
  prototype through list filtering, vctrs slicing and recipe baking. Empty 3D
  collections print as 3D; subsetting keeps strict vctrs index rules (#151).

* `measure_project()` validates dimensions, flags and scalar summaries before
  combining results. List outputs retain compatible axes; ordinary R all-missing
  mean/sum behavior is explicit (#145).

* `measure_slice()` rejects ambiguous selectors and incomplete predicate masks
  instead of recycling them or inserting missing rows. Heterogeneous list
  reductions fail with guidance for retaining axes or mapping separately (#145).

* `new_measure_nd_tbl()` rejects malformed numbered dimensions and ambiguous
  dimension metadata. nD list construction and grid inspection validate mutable
  payloads; unknown coordinates stay visible in grid summaries and cannot
  establish a regular grid (#145).

* A runnable analytical-records guide demonstrates reinjections, detector
  channels, interleaved curve import, source references, native roundtrips,
  and direct use of independent curves in recipes.

* `write_measure_record()` and `read_measure_record()` provide a versioned
  CSV/TSV bundle with explicit schemas, payload hashes, total read limits, and
  exact numeric roundtrips. Writes preserve existing destinations and commit
  the manifest last; incomplete and structurally invalid bundles fail clearly
  (#107).

* `measure_record_from_long()` and `read_measure_record_delim()` import
  explicitly mapped scalar curves. CSV/TSV imports preserve text IDs, hash the
  exact source bytes, and retain parsed-record row references. Numeric parsing
  rejects malformed, nonfinite, overflowing, or underflowing tokens (#107).

* `measure_record()` connects explicit sample, injection, channel, source, and
  curve identities. Independent one-dimensional grids, declared units, missing
  metadata, and source-row references are validated without aligning points
  or inferring identities (#81, #107).

* ALS and airPLS use a sparse mixed-system solver to bound memory for long
  traces and preserve affine signals at large penalties. Their defaults and
  iteration rules are unchanged. Numerically unresolved systems fail with a
  clear error (#136).

* Prominence-based peak detection clips integration bounds between adjacent
  retained peaks. Original prominence contours are stored separately, preserving
  prominence calculations and refined SEC integration windows. Filtered-out
  neighbors and baseline/noise effects still require care (#131).

* `measure` now requires R 4.5.0 or later (#132).

* `step_measure_baseline_custom()` now supports declared custom arguments
  through tuning discovery, custom IDs, parameter extraction, finalization,
  and prep/bake. Unresolved markers and malformed declarations fail clearly.
  Formula arguments use a private invocation environment, preserving caller
  bindings and ordinary function scoping across repeated baking (#124).

* The preprocessing, baseline, internal-class, and multidimensional guides now
  run their examples. A new technique-pack guide demonstrates public extension
  APIs. Python examples check the optional backend, and loading measure no
  longer overwrites `RETICULATE_PYTHON`. The baseline guide uses fixed custom
  arguments while nested custom-argument tuning is tracked in #124.

* `step_measure_peaks_detect(algorithm = "cwt")` now detects peaks through
  Mexican-hat wavelets and persistent scale ridges, with local noise scoring,
  explicit sample-width controls, missing-data separation, and bounded work.
  See `?peak_detection_cwt` for parameter units and practical limits.

* Fitted peak areas now integrate the fitted component over explicit finite
  bounds. Detected bases remain available separately, and stored row metadata
  preserves component-aware reintegration after filtering or serialization.
  Built-in models respect finite area ranges, including translated narrow EMG
  and Lorentzian peaks (#121).

* `optimize_deconvolution()` now preserves the initial component order with
  every optimizer when `constrain_positions = TRUE`, including model-specific
  bounds and fixed parameters. Final centers may coincide; component identities
  and model assignments remain attached to their original slots (#117).

* EMG deconvolution no longer caps precursor amplitude using the observed apex. Reported `location` and `height` now describe the fitted component apex within the measured range.

* `emg_peak_model()` now evaluates the correctly signed Gaussian-exponential
  convolution and remains numerically stable as `tau` approaches zero (#119).
* `new_peaks_tbl()` and `new_peaks_list()` are now public constructors for
  technique packs. Peak tables can include additional technique-specific columns
  (#110).
* `optimize_deconvolution()` now returns Nelder-Mead parameters, predictions,
  and objective values from the same constrained fit (#119).
* `step_measure_peaks_detect()` and `step_measure_peaks_deconvolve()` now expose
  detection thresholds, fit quality, and iteration limits to `tune` through
  dials parameters (#116). Unresolved tuning calls are retained in list columns
  when inspecting untrained steps with `tidy()`.
* `step_measure_savitzky_golay()` now preserves the centered input locations
  after trimming edge points and rejects measurements with inconsistent axes
  (#113).
