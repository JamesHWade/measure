#!/usr/bin/env python3
"""Compare a measure MS1/MS2/indexed/mixed mzML capture with Pyteomics."""

from __future__ import annotations

import argparse
import hashlib
import json
from importlib.metadata import version
from pathlib import Path
from typing import Any

import numpy as np
from pyteomics import mzml


def parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--input", required=True, type=Path)
    parser.add_argument("--capture", required=True, type=Path)
    parser.add_argument("--report", required=True, type=Path)
    parser.add_argument(
        "--negative-control",
        action="store_true",
        help="Perturb one captured precursor m/z or scan m/z; expected to fail.",
    )
    return parser.parse_args()


def require(cond: bool, msg: str) -> None:
    if not cond:
        raise ValueError(msg)


def opt_float(val: Any) -> float | None:
    return None if val is None else float(val)


def py_polarity(scan: dict[str, Any]) -> str | None:
    if "positive scan" in scan:
        return "positive"
    if "negative scan" in scan:
        return "negative"
    return None


def py_spectrum_type(scan: dict[str, Any]) -> str | None:
    if "centroid spectrum" in scan:
        return "centroid"
    if "profile spectrum" in scan:
        return "profile"
    return None


def py_time_unit(scan: dict[str, Any]) -> str:
    t = scan["scanList"]["scan"][0]["scan start time"]
    u = str(getattr(t, "unit_info", "") or "").lower()
    if u in {"min", "minute", "minutes"}:
        return "min"
    if u in {"s", "second", "seconds"}:
        return "s"
    raise ValueError(f"Unexpected scan start time unit: {u!r}")


def py_precursors(scan: dict[str, Any]) -> list[dict[str, Any]]:
    plist = scan.get("precursorList")
    if not plist:
        return []
    out: list[dict[str, Any]] = []
    idx = 0
    for prec in plist.get("precursor", []):
        p_ref = prec.get("spectrumRef") or None
        iso = prec.get("isolationWindow") or {}
        iso_target = iso.get("isolation window target m/z")
        iso_target = float(iso_target) if iso_target is not None and float(iso_target) > 0 else None
        iso_lower = iso.get("isolation window lower offset")
        iso_lower = float(iso_lower) if iso_lower is not None else None
        iso_upper = iso.get("isolation window upper offset")
        iso_upper = float(iso_upper) if iso_upper is not None else None

        act = prec.get("activation") or {}
        ce = act.get("collision energy")
        if ce is None:
            ce = act.get("activation energy")
        ce_val = float(ce) if ce is not None else None
        ce_unit = None
        if ce is not None:
            u = str(getattr(ce, "unit_info", "") or "").lower()
            if u == "electronvolt":
                ce_unit = "eV"
            elif u == "percent":
                ce_unit = "%"
            elif u:
                ce_unit = u
            else:
                ce_unit = "unspecified"
        else:
            nce = act.get("normalized collision energy")
            if nce is not None:
                ce_val = float(nce)
                u = str(getattr(nce, "unit_info", "") or "").strip()
                if u.lower() == "percent":
                    ce_unit = "normalized (%)"
                elif u:
                    ce_unit = f"normalized ({u})"
                else:
                    ce_unit = "normalized"

        slist = (prec.get("selectedIonList") or {}).get("selectedIon", [])
        if not slist:
            idx += 1
            out.append(
                {
                    "scan_id": str(scan["id"]),
                    "precursor_index": idx,
                    "precursor_scan_id": p_ref,
                    "selected_ion_mz": None,
                    "selected_ion_intensity": None,
                    "selected_ion_charge": None,
                    "isolation_target_mz": iso_target,
                    "isolation_lower_offset": iso_lower,
                    "isolation_upper_offset": iso_upper,
                    "collision_energy": ce_val,
                    "collision_energy_unit": ce_unit,
                }
            )
        else:
            for si in slist:
                idx += 1
                si_mz = si.get("selected ion m/z")
                si_mz_val = None if si_mz is None or float(si_mz) == 0.0 else float(si_mz)
                si_int = si.get("peak intensity")
                si_int_val = float(si_int) if si_int is not None else None
                si_chg = si.get("charge state")
                si_chg_val = int(si_chg) if si_chg is not None else None
                out.append(
                    {
                        "scan_id": str(scan["id"]),
                        "precursor_index": idx,
                        "precursor_scan_id": p_ref,
                        "selected_ion_mz": si_mz_val,
                        "selected_ion_intensity": si_int_val,
                        "selected_ion_charge": si_chg_val,
                        "isolation_target_mz": iso_target,
                        "isolation_lower_offset": iso_lower,
                        "isolation_upper_offset": iso_upper,
                        "collision_energy": ce_val,
                        "collision_energy_unit": ce_unit,
                    }
                )
    return out


def float_eq(a: float | None, b: float | None) -> bool:
    if a is None and b is None:
        return True
    if a is None or b is None:
        return False
    return bool(np.isclose(a, b, rtol=1e-12, atol=1e-12))


def main() -> None:
    args = parse_args()
    capture = json.loads(args.capture.read_text(encoding="utf-8"))
    if args.negative_control:
        if capture["precursors"]:
            p0 = capture["precursors"][0]
            if p0["selected_ion_mz"] is not None:
                p0["selected_ion_mz"] = str(float(p0["selected_ion_mz"]) + 1.0)
            elif p0["collision_energy"] is not None:
                p0["collision_energy"] = str(float(p0["collision_energy"]) + 5.0)
            else:
                capture["scans"][0]["mz"][0] = str(float(capture["scans"][0]["mz"][0]) + 1.0)
        else:
            capture["scans"][0]["mz"][0] = str(float(capture["scans"][0]["mz"][0]) + 1.0)

    raw_bytes = args.input.read_bytes()
    actual_sha = hashlib.sha256(raw_bytes).hexdigest()
    require(capture["input"]["source_sha256"] == actual_sha, "Source SHA-256 differs")

    with mzml.MzML(str(args.input), use_index=False, read_schema=False) as reader:
        py_scans = list(reader)

    r_scans = capture["scans"]
    require(len(r_scans) == len(py_scans) > 0, f"Scan count mismatch: {len(r_scans)} vs {len(py_scans)}")

    expected_precursors: list[dict[str, Any]] = []
    offset = 0
    total_points = 0
    for i, (r_scan, py_scan) in enumerate(zip(r_scans, py_scans, strict=True)):
        scan_id = str(py_scan["id"])
        require(r_scan["scan_id"] == scan_id, f"Scan {i} id mismatch")
        require(r_scan["scan_index"] == i + 1, f"{scan_id} index mismatch")
        require(r_scan["ms_level"] == int(py_scan["ms level"]), f"{scan_id} ms_level mismatch")
        require(r_scan["polarity"] == py_polarity(py_scan), f"{scan_id} polarity mismatch")
        require(r_scan["spectrum_type"] == py_spectrum_type(py_scan), f"{scan_id} spectrum_type mismatch")
        require(py_time_unit(py_scan) == capture["stream"]["time_unit"], f"{scan_id} time unit mismatch")
        rt_py = float(py_scan["scanList"]["scan"][0]["scan start time"])
        rt_r = float(r_scan["retention_time"])
        require(rt_r == rt_py, f"{scan_id} retention_time mismatch: {rt_r} vs {rt_py}")

        mz_py = np.asarray(py_scan["m/z array"], dtype=np.float64)
        int_py = np.asarray(py_scan["intensity array"], dtype=np.float64)
        mz_r = np.asarray([float(v) for v in r_scan["mz"]], dtype=np.float64)
        int_r = np.asarray([float(v) for v in r_scan["intensity"]], dtype=np.float64)
        require(np.array_equal(mz_r, mz_py), f"{scan_id} m/z array mismatch")
        require(np.array_equal(int_r, int_py), f"{scan_id} intensity array mismatch")

        n_pts = len(mz_py)
        expected_rows = list(range(offset + 1, offset + n_pts + 1))
        require(r_scan["source_rows"] == expected_rows, f"{scan_id} source_rows mismatch")
        offset += n_pts
        total_points += n_pts
        expected_precursors.extend(py_precursors(py_scan))

    r_precs = capture["precursors"]
    require(
        len(r_precs) == len(expected_precursors),
        f"Precursor count mismatch: {len(r_precs)} vs {len(expected_precursors)}",
    )
    for r_p, py_p in zip(r_precs, expected_precursors, strict=True):
        sid = py_p["scan_id"]
        require(r_p["scan_id"] == sid, f"Precursor scan_id mismatch: {r_p['scan_id']} vs {sid}")
        require(r_p["precursor_index"] == py_p["precursor_index"], f"{sid} precursor_index mismatch")
        require(r_p["precursor_scan_id"] == py_p["precursor_scan_id"], f"{sid} precursor_scan_id mismatch")
        require(
            float_eq(opt_float(r_p["selected_ion_mz"]), py_p["selected_ion_mz"]),
            f"{sid} selected_ion_mz mismatch: {r_p['selected_ion_mz']} vs {py_p['selected_ion_mz']}",
        )
        require(
            float_eq(opt_float(r_p["selected_ion_intensity"]), py_p["selected_ion_intensity"]),
            f"{sid} selected_ion_intensity mismatch",
        )
        require(
            r_p["selected_ion_charge"] == py_p["selected_ion_charge"],
            f"{sid} selected_ion_charge mismatch",
        )
        require(
            float_eq(opt_float(r_p["isolation_target_mz"]), py_p["isolation_target_mz"]),
            f"{sid} isolation_target_mz mismatch",
        )
        require(
            float_eq(opt_float(r_p["isolation_lower_offset"]), py_p["isolation_lower_offset"]),
            f"{sid} isolation_lower_offset mismatch",
        )
        require(
            float_eq(opt_float(r_p["isolation_upper_offset"]), py_p["isolation_upper_offset"]),
            f"{sid} isolation_upper_offset mismatch",
        )
        require(
            float_eq(opt_float(r_p["collision_energy"]), py_p["collision_energy"]),
            f"{sid} collision_energy mismatch",
        )
        require(
            r_p["collision_energy_unit"] == py_p["collision_energy_unit"],
            f"{sid} collision_energy_unit mismatch: {r_p['collision_energy_unit']} vs {py_p['collision_energy_unit']}",
        )

    report = {
        "input": str(args.input.name),
        "source_sha256": actual_sha,
        "pyteomics": version("pyteomics"),
        "numpy": version("numpy"),
        "spectra": len(py_scans),
        "ms_levels": sorted({int(s["ms level"]) for s in py_scans}),
        "polarities": sorted({p for p in (py_polarity(s) for s in py_scans) if p is not None}),
        "spectrum_types": sorted({t for t in (py_spectrum_type(s) for s in py_scans) if t is not None}),
        "points": total_points,
        "arrays_matched_exactly": 2 * len(py_scans),
        "precursors_matched": len(expected_precursors),
    }
    args.report.parent.mkdir(parents=True, exist_ok=True)
    text = json.dumps(report, indent=2, sort_keys=True)
    args.report.write_text(text + "\n", encoding="utf-8")
    print(text)


if __name__ == "__main__":
    main()
