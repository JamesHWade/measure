"""Independent nmrglue reference calculation for the Bruker Ibuprofen 2D edited HSQC."""

from __future__ import annotations

import gzip
import hashlib
from pathlib import Path

import nmrglue as ng
import numpy as np
from scipy.ndimage import maximum_filter, minimum_filter

HSQC_DIR = Path(__file__).resolve().parents[2] / "inst/extdata/ibuprofen-bruker-hsqc"
EXPECTED_DIGESTS = {
    "2rr.gz": "e23e0a4b7a595e61b7a5bf60f3bd80948a88448997f278767cf2b71c33ac4176",
    "acqus": "35f399a42049e0eb8b1eaafdf77b3fe274530c0c92057ae2d1ed6fde9fe3eda9",
    "acqu2s": "7112703133e70e2a91ed535b1f0b9cfe128987caadc5cda1bebf1e5d0d56774b",
    "procs": "9ebb64e49d8ce2d056ce3f310488af96ac3f85688a0016d70d5f95bc1a256bb1",
    "proc2s": "4de88f970c977ce3c90590fdfe53c11618c5379160eeb33bd21986ad165c9422",
}
EXPECTED_UNCOMPRESSED_2RR = (
    "6363421f4aad87b7f90d9ae0293633d3355cf40c3474d217d99a5a5610e2430c"
)


def run_reference() -> dict[str, object]:
    for fname, expected in EXPECTED_DIGESTS.items():
        actual = hashlib.sha256((HSQC_DIR / fname).read_bytes()).hexdigest()
        assert actual == expected, (
            f"SHA-256 mismatch for {fname}: {actual} != {expected}"
        )

    raw_2rr = gzip.decompress((HSQC_DIR / "2rr.gz").read_bytes())
    assert hashlib.sha256(raw_2rr).hexdigest() == EXPECTED_UNCOMPRESSED_2RR

    # Parse Bruker parameter files with nmrglue
    procs = ng.bruker.read_jcamp(str(HSQC_DIR / "procs"))
    proc2s = ng.bruker.read_jcamp(str(HSQC_DIR / "proc2s"))
    si_f2 = int(procs["SI"])
    si_f1 = int(proc2s["SI"])
    nc_proc = int(procs["NC_proc"])
    assert (si_f1, si_f2) == (512, 512)

    dtype = "<i4" if int(procs["BYTORDP"]) == 0 else ">i4"
    arr = np.frombuffer(raw_2rr, dtype=dtype).astype(np.float64) * (2.0**nc_proc)
    mat = ng.bruker.reorder_submatrix(
        arr, (si_f1, si_f2), (int(proc2s["XDIM"]), int(procs["XDIM"]))
    )

    f2_sw = float(procs["SW_p"]) / float(procs["SF"])
    f1_sw = float(proc2s["SW_p"]) / float(proc2s["SF"])
    # Standard Bruker processed axis: SI bins starting at OFFSET with bin width SW / SI
    f2_ppm = float(procs["OFFSET"]) - np.arange(si_f2, dtype=float) * (f2_sw / si_f2)
    f1_ppm = float(proc2s["OFFSET"]) - np.arange(si_f1, dtype=float) * (f1_sw / si_f1)

    max_abs = float(np.max(np.abs(mat)))
    thresh = 0.05 * max_abs
    pos_mask = (mat == maximum_filter(mat, size=(7, 7))) & (mat >= thresh)
    neg_mask = (mat == minimum_filter(mat, size=(7, 7))) & (mat <= -thresh)

    peaks = []
    for r, c in np.argwhere(pos_mask):
        peaks.append((float(f2_ppm[c]), float(f1_ppm[r]), float(mat[r, c]), +1, "CH2"))
    for r, c in np.argwhere(neg_mask):
        peaks.append(
            (float(f2_ppm[c]), float(f1_ppm[r]), float(mat[r, c]), -1, "CH/CH3")
        )
    peaks.sort(key=lambda row: -abs(row[2]))

    return {
        "shape": mat.shape,
        "f2_range": (float(f2_ppm[0]), float(f2_ppm[-1])),
        "f1_range": (float(f1_ppm[0]), float(f1_ppm[-1])),
        "min_val": float(np.min(mat)),
        "max_val": float(np.max(mat)),
        "peaks": peaks,
    }


def main() -> None:
    out = run_reference()
    print(f"Grid shape : {out['shape']}")
    print(f"F2 (1H)    : {out['f2_range'][0]:.4f} to {out['f2_range'][1]:.4f} ppm")
    print(f"F1 (13C)   : {out['f1_range'][0]:.4f} to {out['f1_range'][1]:.4f} ppm")
    print(f"Intensity  : {out['min_val']:.2f} to {out['max_val']:.2f}")
    print("Picked edited-HSQC cross-peaks (threshold 5% of max|I|):")
    for f2, f1, val, sgn, mult in out["peaks"]:
        print(
            f"  F2={f2:6.3f} ppm, F1={f1:6.2f} ppm, I={val:12.1f}, sign={sgn:+d} ({mult})"
        )


if __name__ == "__main__":
    main()
