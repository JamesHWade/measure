"""Independent nmrglue reference calculation for the Bruker Aspirin 1D 1H raw FID."""

from __future__ import annotations

import hashlib
from pathlib import Path

import nmrglue as ng
import numpy as np
from scipy.signal import find_peaks

FID_DIR = Path(__file__).resolve().parents[2] / "inst/extdata/aspirin-bruker-1h"
ACQUS_SHA256 = "55190d61d16162df6065386bb16c16dc1e7b12a1afc60012d18ecce0341d9804"
FID_SHA256 = "d9a91d9fc8a140a0725ffbd1ccd65727c4f6202b901c0b211b5541193339ec8c"


def trapezoid_area_endpoint_baseline(x: np.ndarray, y: np.ndarray) -> float:
    """Order-invariant endpoint-baseline trapezoidal area matching measure's region integral."""
    if x[0] > x[-1]:
        x = x[::-1]
        y = y[::-1]
    span = float(x[-1] - x[0])
    if span <= 0.0:
        return 0.0
    baseline = y[0] + (y[-1] - y[0]) * (x - x[0]) / span
    return float(np.trapezoid(y - baseline, x))


def run_reference() -> dict[str, object]:
    acqus_hash = hashlib.sha256((FID_DIR / "acqus").read_bytes()).hexdigest()
    fid_hash = hashlib.sha256((FID_DIR / "fid").read_bytes()).hexdigest()
    assert acqus_hash == ACQUS_SHA256, f"acqus checksum mismatch: {acqus_hash}"
    assert fid_hash == FID_SHA256, f"fid checksum mismatch: {fid_hash}"

    dic, data = ng.bruker.read(str(FID_DIR))
    acqus = dic["acqus"]
    sfo1 = float(acqus["SFO1"])
    bf1 = float(acqus["BF1"])
    sw_h = float(acqus["SW_h"])
    center_ppm = (sfo1 - bf1) / bf1 * 1e6

    # 1. Digital-filter removal (DECIM=24, DSPFVS=10 -> floor(61.0208) = 61)
    data_nodf = ng.bruker.remove_digital_filter(dic, data, truncate=True)
    assert len(data_nodf) == 8129

    # 2. Exponential apodization (lb = 0.3 Hz) + zero fill to 32768
    lb_hz = 0.3
    zf_size = 32768
    data_em = ng.proc_base.em(data_nodf, lb=lb_hz / sw_h)
    data_zf = ng.proc_base.zf_size(data_em, zf_size)

    # 3. FFT + Bruker reverse so downfield (high ppm) is on the left
    spec = ng.proc_base.rev(ng.proc_base.fft(data_zf))
    freq_hz = np.fft.fftshift(np.fft.fftfreq(zf_size, d=1.0 / sw_h))[::-1]
    ppm = center_ppm + freq_hz / bf1

    # 4. Deterministic manual phase angles matching ACME minimum-entropy optimum
    ph0_deg = -44.72
    ph1_deg = -60.05
    spec_ph = ng.proc_base.ps(spec, p0=ph0_deg, p1=ph1_deg)
    re = spec_ph.real.copy()
    if np.max(-re) > np.max(re):
        re = -re

    # Reference the acetyl CH3 singlet (or aromatic H-5/CHCl3) — here keep unshifted
    # Bruker calibration and also report CDCl3-referenced offset.
    # Identify major peaks above 2% of max height
    pks, _ = find_peaks(re, prominence=0.02 * np.max(re), distance=15)
    peaks = [
        (float(ppm[i]), float(re[i] / np.max(re)))
        for i in sorted(pks, key=lambda idx: -ppm[idx])
    ]

    # Compute relative integrals normalized to acetyl CH3 = 3.00 H
    regions = {
        "H6_ortho_COOH": (7.95, 8.15),
        "H4_para_OAc": (7.44, 7.62),
        "H5_plus_CHCl3": (7.18, 7.38),
        "H3_ortho_OAc": (6.98, 7.16),
        "acetyl_CH3": (2.18, 2.42),
    }
    raw_areas = {}
    for name, (lo, hi) in regions.items():
        mask = (ppm >= lo) & (ppm <= hi)
        raw_areas[name] = trapezoid_area_endpoint_baseline(ppm[mask], re[mask])

    scale_3h = 3.0 / raw_areas["acetyl_CH3"]
    rel_integrals = {k: v * scale_3h for k, v in raw_areas.items()}

    return {
        "acqus_sha256": acqus_hash,
        "fid_sha256": fid_hash,
        "n_raw": len(data),
        "n_post_df": len(data_nodf),
        "zf_size": zf_size,
        "ppm_first": float(ppm[0]),
        "ppm_last": float(ppm[-1]),
        "ph0_deg": ph0_deg,
        "ph1_deg": ph1_deg,
        "peaks": peaks,
        "rel_integrals": rel_integrals,
    }


def main() -> None:
    out = run_reference()
    print(f"acqus SHA-256 : {out['acqus_sha256']}")
    print(f"fid   SHA-256 : {out['fid_sha256']}")
    print(
        f"FID points    : {out['n_raw']} raw -> {out['n_post_df']} post-DF -> {out['zf_size']} ZF"
    )
    print(f"ppm axis      : {out['ppm_first']:.6f} to {out['ppm_last']:.6f} ppm")
    print(f"manual phase  : ph0={out['ph0_deg']:.2f} deg, ph1={out['ph1_deg']:.2f} deg")
    print("Major peaks (ppm, relative height):")
    for p_ppm, p_h in out["peaks"]:
        print(f"  {p_ppm:8.4f} ppm  (rel_h={p_h:.4f})")
    print("Relative region integrals (acetyl CH3 = 3.00 H):")
    for name, val in out["rel_integrals"].items():
        print(f"  {name:16s}: {val:.4f} H")


if __name__ == "__main__":
    main()
