# Aldehydes measured by LC-DAD, with pure standards and blanks

These are 23 measured injections from one fast method: three aldehydes that
overlap, each injected alone at four known concentrations, five reaction mixtures
that contain two or three of them, and six blanks. They show whether a spectrum
recovered from a mixture is right, and what a blank correction does.

The data come from the example data of
[MOCCA2](https://github.com/Bayer-Group/MOCCA) (`knoevenagel.tar.bz2`, commit
`df59bc1`). The experiments are described by Haas and others (2023),
[doi:10.1021/acscentsci.2c01042](https://doi.org/10.1021/acscentsci.2c01042).

## What was changed

The [crop script](https://github.com/JamesHWade/measure/blob/main/tools/dad/crop-aldehydes.py)
checks the digest of the published archive. It keeps the runs with the shortest
gradient (0.50 min), the scans from 0.55 to 0.95 minutes, and every fourth
nanometer from 220 to 400 nm. The readings are the published ones. Nothing was
smoothed, scaled or corrected.

The source has two calibration series. These standards are from the second. In
the first, one benzaldehyde run is about nine times larger than its neighbors
suggest.

## Files

* `readings.csv.gz`: one row per scan. `run_id` matches the manifest, `time` is in
  minutes, and `nm220` to `nm400` are the detector values. The files do not state
  a unit. We take them to be mAU.
* `manifest.csv`: one row per injection. `series` links a run to its blanks.
  `conc_mm` is the concentration in mM, taken from the loading code of MOCCA2.
  `started` and `source_folder` identify the published run.

## What is not in the data

* The concentrations in the mixtures are not known. The names of the source
  folders say which aldehydes went into a reaction.
* The source does not say whether any reading was saturated.

## License

The data were published under the MIT License:

> Copyright (c) 2023 Jan Oboril
>
> Permission is hereby granted, free of charge, to any person obtaining a copy
> of this software and associated documentation files (the "Software"), to deal
> in the Software without restriction, including without limitation the rights
> to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
> copies of the Software, and to permit persons to whom the Software is
> furnished to do so, subject to the following conditions:
>
> The above copyright notice and this permission notice shall be included in all
> copies or substantial portions of the Software.
>
> THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
> IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
> FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
> AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
> LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
> OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
> SOFTWARE.
