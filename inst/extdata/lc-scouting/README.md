# MoSeS seven-compound LC scouting data

Derived from Mohammad Haddadnia, Malcolm Sim, Han Hao, Kazuhiro Hotta,
Martin Seifrid, Dennis Fedotov, Tony C Wu, Shi Xuan Leong, Felix
Strieth-Kalthoff and Alan Aspuru-Guzik (2026), *MoSeS Enables Autonomous
Chromatography Operation through Programmable Analytical Expertise*, v1,
[Zenodo 22109729](https://doi.org/10.5281/zenodo.22109729).
The source and these two derived CSV files are licensed under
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

No chromatograms, spectra or instrument calibration records are included.
The software example uses declared assumptions for the timing constants
and temperature. The study authors have not endorsed these changes.
