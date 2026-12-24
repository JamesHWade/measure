# 1D NMR processed-spectrum reference calculation

Run from the repository root with Python 3:

```sh
python3 tools/nmr/reference-1d.py
```

The script reads `inst/extdata/PCRF.jdx` directly from raw file bytes, verifies
its SHA-256 digest (`ec4bab2b5f8fdd1949918162af4bf46ecf9a4377735f1aafed7fe79e1fe70bea`),
decodes the real 1D `NTUPLES` ASDF (`SQZ`/`DIF`/`DUP`) spectrum page in 60-digit
decimal arithmetic, checks every line anchor and DIF checkpoint, locates the
TMS reference peak near 0 ppm, shifts the ppm axis so TMS sits at 0 ppm, and
evaluates endpoint-baseline trapezoidal region integrals and multiplet spacings
in Hz for:

- Acyl alpha-CH2 triplet (`2.22` to `2.40` ppm)
- Bis-allylic CH2 triplet (`2.68` to `2.86` ppm)
- Glycerol sn-1,3 CH2 doublets of doublets (`4.06` to `4.38` ppm)

It also checks acquisition-order invariance (ascending versus descending ppm)
and verifies that an integration window overlapping the excluded `1.52` to
`1.68` ppm interval fails closed rather than bridging the gap.

## Provenance

`inst/extdata/PCRF.jdx` is the public-domain 400 MHz JEOL `DELTA2_NMR` 1H NMR
spectrum of a reduced-fat potato chip extract in `CHLOROFORM-D` contributed by
Bryan Hanson (DePauw NMR, `2016/11/22`) and archived in CRAN `readJDX` 0.6.4
(`826b309044ab504da1b93538910fd5472c0244f2/inst/extdata/PCRF.jdx`).

# Raw 1D NMR FID reference calculation (Bruker)

Run from the repository root with Python 3 (`nmrglue`, `numpy`, `scipy`):

```sh
python3 tools/nmr/reference-fid.py
```

The script verifies the exact SHA-256 checksums of `inst/extdata/aspirin-bruker-1h/acqus`
(`55190d61d16162df6065386bb16c16dc1e7b12a1afc60012d18ecce0341d9804`) and
`inst/extdata/aspirin-bruker-1h/fid`
(`d9a91d9fc8a140a0725ffbd1ccd65727c4f6202b901c0b211b5541193339ec8c`), then runs
an independent `nmrglue` workflow (Bruker digital-filter removal for
`DECIM = 24`, `DSPFVS = 10`, exponential line broadening `lb = 0.3 Hz`,
zero-fill to `32,768` points, complex FFT with Bruker frequency reversal,
explicit phase replay, and endpoint-baseline trapezoidal region integrals for
Aspirin's acetyl `CH3` singlet and four aromatic spin systems).

## Provenance (Bruker Aspirin 1D 1H FID)

`inst/extdata/aspirin-bruker-1h/` contains the MIT-licensed 300.13 MHz Bruker
Avance (`zg30`, `NS = 32`, `CDCl3`) raw 1D 1H FID (`acqus` + `fid`) of Aspirin
from `cheminfo/bruker-data-test` commit
`89a722d085f87e4bc56f7bee9f74b007181d4bdc` (`data/zipped/aspirin-1h.zip`).

# 2D NMR edited-HSQC reference calculation (Bruker)

Run from the repository root with Python 3 (`nmrglue`, `numpy`, `scipy`):

```sh
python3 tools/nmr/reference-2d.py
```

The script verifies the SHA-256 digests of all five files in
`inst/extdata/ibuprofen-bruker-hsqc/` (`acqus`, `acqu2s`, `procs`, `proc2s`,
`2rr.gz`, plus the uncompressed `2rr` digest
`6363421f4aad87b7f90d9ae0293633d3355cf40c3474d217d99a5a5610e2430c`), decodes the
512 x 512 Bruker multiplicity-edited HSQC plane (`hsqcedetgpsisp2.3`, 600.13
MHz 1H x 150.90 MHz 13C, `CDCl3`), verifies the descending `F2` (`1H`) and
`F1` (`13C`) ppm scales, and detects all seven protonated Ibuprofen C-H
cross-peaks (separating the overlapped `45.08 ppm` benzylic `CH2` at `+1` from
the alpha-methine `CH` at `-1`).

## Provenance (Bruker Ibuprofen 2D Edited HSQC)

`inst/extdata/ibuprofen-bruker-hsqc/` contains the MIT-licensed 600 MHz Bruker
multiplicity-edited HSQC (`hsqcedetgpsisp2.3`, `CDCl3`) of Ibuprofen from
`cheminfo/bruker-data-test` commit `89a722d085f87e4bc56f7bee9f74b007181d4bdc`
(`data/zipped/ibuprofen/processed/hsqc.zip`, with `2rr` losslessly compressed
using `gzip -n -9`).
