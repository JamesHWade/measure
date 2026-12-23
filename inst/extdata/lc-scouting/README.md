# MoSeS seven-compound LC scouting data

Derived from Mohammad Haddadnia, Malcolm Sim, Han Hao, Kazuhiro Hotta,
Martin Seifrid, Dennis Fedotov, Tony C Wu, Shi Xuan Leong, Felix
Strieth-Kalthoff and Alan Aspuru-Guzik (2026), *MoSeS Enables Autonomous
Chromatography Operation through Programmable Analytical Expertise*, v1,
[Zenodo 22109729](https://doi.org/10.5281/zenodo.22109729).
The source and the derived CSV files are licensed under
[Creative Commons Attribution 4.0 International](https://creativecommons.org/licenses/by/4.0/).

The source in `results.zip` is
`results/known_mixture_optimization/Optimization_Campaign_2026-03-17_13-14/`.
Each `run_id` identifies the experiment directory under that path.
The [extraction script](https://github.com/JamesHWade/measure/blob/main/tools/chromatography/scouting/extract.py)
checks the archive digest and compares each experiment JSON to the
campaign summary. It selects all 50 instrument rows with fidelity 1.
The remaining rows are simulations and are excluded.

* `methods.csv` contains four knots per run in acquisition order. Time is
  in minutes, flow in mL/min, and B is the volume fraction of acetonitrile.
  Both solvents contain 0.1% formic acid. The water fraction `reported_A`
  was rounded by the source. Use `1 - B` in the binary model. Split groups
  label the first 30 distinct time/B/flow schedules, the next 16 distinct
  schedules and four repetitions. IDs come from the archived gradient names.
* `peaks.csv` contains seven rows per run in the
  [study's target order](https://github.com/fsk-lab/lcbo/blob/35098fb88e19cdc0786ed416dec92aa9f833cc2f/scripts/run_known_mixture_bo.py).
  `reported_time` contains the finite source values in minutes.
  `location` carries a time into fitting only if it is unique in that
  injection and lies inside the single matching named annotation's time
  interval. `peak-N` identifies the one-based data row in the experiment's
  `_analysis.csv`, excluding the header. Shared times are unresolved.
  Nonfinite times are missing. Blank fields represent unavailable values.
  The assignments are the study authors' analyses. They have not been
  independently confirmed.
* `widths.csv` has the same keys and row order as `peaks.csv`.
  `reported_fwhm` is the experiment JSON's per-target `fwhms` in minutes.
  `fwhm_min` carries a width into fitting only for an observed assignment
  with a finite, positive value. The dimensionless `source_resolution`
  and `source_critical_resolution` preserve the per-target `peak_resolutions`
  and run-level `critical_resolution`, respectively. Nonfinite values are blank.
* `uv-windows.csv` contains 699 detector samples from nine annotated
  peaks. The [window extractor](https://github.com/JamesHWade/measure/blob/main/tools/chromatography/scouting/extract_uv.py)
  averages the original diode-array signal over 240–280 nm inclusive,
  in the archive's signal units. Times are in minutes. Selection extends
  0.02 minutes beyond the rounded start and end from `_analysis.csv`.
  Join on `run_id` and `feature_id`. The windows cover dimethylcarbazole
  in the first injection and four repeats, plus both peaks of the limiting
  target pair in experiments 124 and 187. These windows support a
  sensitivity analysis only. No refitted widths enter the calibration.
* `features.csv` contains all 414 features in the 50 `_analysis.csv` files.
  `annotation` names one of the seven targets and is blank for the 92
  unnamed features. `reported_time`, `start_min`, `end_min` and
  `reported_area` are the archived values. The
  [feature extractor](https://github.com/JamesHWade/measure/blob/main/tools/chromatography/scouting/extract_features.py)
  measures the three `uv_` columns from the mean 240–280 nm signal, above a
  line joining the ends of the window. `uv_apex_min` and `uv_fwhm_min` are
  in minutes and `uv_height` is in the archive's signal units.
* `early-uv.csv` contains the mean 240–280 nm signal from 0.4 to 1.4
  minutes in experiments 117, 128, 134 and 196.
* `run-times.csv` contains the start time of each run, taken from its file
  names. Times are recorded to the minute, without a time zone.
* `comparators.csv` holds **new model predictions** calculated from the
  first 30 distinct programs. The archive provides the inputs. See the
  [refit instructions](https://github.com/JamesHWade/measure/tree/main/tools/chromatography/scouting#external-comparators).
  The two `neue-kuss-` cases use the common fixed clock. The six
  `moses-` cases use the upstream simulator, with the simulation step
  in minutes in the suffix. Each predicts all seven targets on 20 runs.
  Times and FWHMs are in minutes. `not_eluted` denotes an infinite time,
  `invalid_time` a numerical failure, and `invalid_width` a finite time
  without a usable width. Blank predictions are retained for scoring.

The study software [records fitted UV widths and calls a fitted-peak
resolution routine](https://github.com/fsk-lab/lcbo/blob/35098fb88e19cdc0786ed416dec92aa9f833cc2f/lcbo/routines/experiment.py#L130-L175).
For context, MoSeS 1.0.0 calculates [width on the time axis](https://gitlab.com/aspuru-guzik-group/self-driving-lab/instruments/moses/-/blob/f8aaa937591548dacf8b669657bc4d7dfb4a997a/src/moses/datatypes/peak.py#L143-162)
and uses [asymmetry and relative height](https://gitlab.com/aspuru-guzik-group/self-driving-lab/instruments/moses/-/blob/f8aaa937591548dacf8b669657bc4d7dfb4a997a/src/moses/datatypes/peak.py#L191-225)
when scoring [neighbors in the full peak list](https://gitlab.com/aspuru-guzik-group/self-driving-lab/instruments/moses/-/blob/f8aaa937591548dacf8b669657bc4d7dfb4a997a/src/moses/datatypes/peak.py#L880-1006).
That implementation assigns 0.01 to shared peaks. In this archive all 41
targets sharing a time have that value. Keep it as a source code for
unresolved assignments. The exact software revision used for collection
is unverified. The example calculates Gaussian resolution separately using
only the seven targets.

No full chromatograms, spectra or instrument calibration records are included.
The software example uses declared assumptions for the timing constants
and temperature. The study authors have not endorsed these changes.
