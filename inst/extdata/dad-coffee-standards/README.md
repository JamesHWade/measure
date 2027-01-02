# Coffee diterpene standards measured by LC-DAD

These are 16 measured injections of one four-compound standard mixture at eight
concentrations, two injections each. The compounds are kahweol, cafestol,
kahweol palmitate and cafestol palmitate.

Derived from Guillaume L. Erny, Mona Moeenfard and Arminda Alves (2021),
[Zenodo 5412345](https://doi.org/10.5281/zenodo.5412345). The source and the
files here are licensed under
[Creative Commons Attribution 4.0 International](https://creativecommons.org/licenses/by/4.0/).

## What was changed

The [crop script](https://github.com/JamesHWade/measure/blob/main/tools/dad/crop-coffee-standards.py)
checks the digest of the published file and keeps the scans from 17.5 to 22
minutes and every fourth nanometer from 210 to 330 nm. The values are the
published whole numbers. Nothing was smoothed, scaled or corrected.

## Files

* `counts.csv.gz`: one row per scan. `run` matches the manifest, `scan` is the
  row in the published array, `time` is in minutes, and `nm210` to `nm330` are
  the detector values. The source does not declare their unit.
* `manifest.csv`: nominal concentrations in mg/L, as published.

## What is not in the data

* There is no blank and no injection of a single compound, so the component
  spectra cannot be checked against pure standards.
* The source does not say which peak is which compound. The order used in the
  examples (kahweol, cafestol, kahweol palmitate, cafestol palmitate, from about
  19.2 to 20.7 minutes) is an inference by the authors of measure. It is
  supported by the third peak, whose size follows the concentrations of kahweol
  palmitate, which differ from the others at the four highest levels.
* The source does not say whether any reading was saturated.
