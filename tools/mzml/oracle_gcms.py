#!/usr/bin/env python3
"""Compare a measure ANDI-MS NetCDF-3 GC-MS capture with SciPy netcdf_file."""

from __future__ import annotations

import argparse
import hashlib
import json
import math
from importlib.metadata import version
from pathlib import Path
from typing import Any

import numpy as np
from scipy.io import netcdf_file


def parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--input", required=True, type=Path)
    parser.add_argument("--capture", required=True, type=Path)
    parser.add_argument("--report", required=True, type=Path)
    parser.add_argument(
        "--negative-control",
        action="store_true",
        help="Perturb one captured scan array digest; expected to fail.",
    )
    return parser.parse_args()


def require(cond: bool, msg: str) -> None:
    if not cond:
        raise ValueError(msg)


CANONICAL_NAN = np.frombuffer(
    b"\x00\x00\x00\x00\x00\x00\xf8\x7f", dtype="<f8"
)[0]


def f64_sha256(arr: np.ndarray) -> str:
    out = np.asarray(arr, dtype="<f8").copy()
    nan_mask = np.isnan(out)
    if np.any(nan_mask):
        out[nan_mask] = CANONICAL_NAN
    return hashlib.sha256(out.tobytes(order="C")).hexdigest()


def decode_attr(val: Any) -> str | None:
    if val is None:
        return None
    if isinstance(val, bytes):
        val = val.decode("latin1")
    text = str(val).strip().rstrip("\x00").strip()
    return text or None


DEFAULT_FILL_VALUES: dict[str, int | float] = {
    "i2": -32767,
    "i4": -2147483647,
    "f4": 9.9692099683868690e+36,
    "f8": 9.9692099683868690e+36,
}


def missing_mask(data: np.ndarray, attrs: dict[str, Any]) -> np.ndarray:
    sentinels: list[np.ndarray] = []
    if "_FillValue" in attrs:
        fv = np.atleast_1d(np.asarray(attrs["_FillValue"]))
        if fv.size != 1 or not np.issubdtype(fv.dtype, np.number):
            raise ValueError("Invalid _FillValue attribute")
        sentinels.append(fv)
    else:
        default_fv = DEFAULT_FILL_VALUES.get(data.dtype.str[1:])
        if default_fv is not None:
            sentinels.append(np.asarray([default_fv], dtype=data.dtype))
    if "missing_value" in attrs:
        mv = np.atleast_1d(np.asarray(attrs["missing_value"]))
        if mv.size < 1 or not np.issubdtype(mv.dtype, np.number):
            raise ValueError("Invalid missing_value attribute")
        sentinels.append(mv)

    mask = np.zeros(data.shape, dtype=bool)
    is_float_data = np.issubdtype(data.dtype, np.floating)
    for arr in sentinels:
        arr_f64 = arr.astype(np.float64, copy=False)
        nan_sent = np.isnan(arr_f64)
        if is_float_data and np.any(nan_sent):
            mask |= np.isnan(data)
        finite_or_inf = arr_f64[~nan_sent]
        if finite_or_inf.size > 0:
            if data.dtype.str[1:] == "f4":
                in_f32 = np.isfinite(finite_or_inf) & (
                    np.abs(finite_or_inf) <= np.finfo(np.float32).max
                )
                if np.any(in_f32):
                    rounded = finite_or_inf[in_f32].astype(np.float32).astype(
                        np.float64
                    )
                    finite_or_inf = np.unique(
                        np.concatenate([finite_or_inf, rounded])
                    )
            mask |= np.isin(data.astype(np.float64, copy=False), finite_or_inf)
    return mask


def parse_scaling_attr(attrs: dict[str, Any], name: str, default: float) -> float:
    if name not in attrs:
        return default
    arr = np.atleast_1d(np.asarray(attrs[name]))
    if arr.size != 1 or not np.issubdtype(arr.dtype, np.number):
        raise ValueError(f"Invalid {name} attribute")
    val = float(arr.reshape(-1)[0])
    if not math.isfinite(val):
        raise ValueError(f"Non-finite {name} attribute")
    return val


def decode_var(var: Any) -> tuple[np.ndarray, np.ndarray]:
    data = np.asarray(var.data)
    attrs = getattr(var, "_attributes", {})
    mask = missing_mask(data, attrs)
    scale = parse_scaling_attr(attrs, "scale_factor", 1.0)
    offset = parse_scaling_attr(attrs, "add_offset", 0.0)
    out = data.astype(np.float64, copy=True)
    if scale != 1.0:
        out *= scale
    if offset != 0.0:
        out += offset
    if np.any(mask):
        out[mask] = CANONICAL_NAN
    return out, mask


def apply_scaling(var: Any) -> np.ndarray:
    out, _ = decode_var(var)
    return out


def scaled_whole_ints(
    var: Any, name: str, allow_negative: bool = False
) -> np.ndarray:
    vals, mask = decode_var(var)
    require(not bool(np.any(mask)), f"{name} contains fill/missing values")
    require(bool(np.all(np.isfinite(vals))), f"{name} contains non-finite values")
    require(bool(np.all(vals == np.floor(vals))), f"{name} contains fractional values")
    require(
        bool(np.all(np.abs(vals) <= 2147483647)),
        f"{name} exceeds 32-bit integer bounds",
    )
    if not allow_negative:
        require(bool(np.all(vals >= 0)), f"{name} contains negative values")
    return vals.astype(np.int64)


def main() -> None:
    args = parse_args()
    capture = json.loads(args.capture.read_text(encoding="utf-8"))
    if args.negative_control:
        # Perturb first non-empty scan's m/z digest
        for scan in capture["scans"]:
            if scan["point_count"] > 0:
                scan["mz_f64_sha256"] = "0" * 64
                break

    raw_bytes = args.input.read_bytes()
    actual_sha = hashlib.sha256(raw_bytes).hexdigest()
    require(capture["input"]["source_sha256"] == actual_sha, "Source SHA-256 differs")

    with netcdf_file(str(args.input), "r", mmap=False) as nc:
        rt, rt_miss = decode_var(nc.variables["scan_acquisition_time"])
        require(
            not bool(np.any(rt_miss)) and bool(np.all(np.isfinite(rt) & (rt >= 0))),
            "scan_acquisition_time must be finite and nonnegative",
        )
        si = scaled_whole_ints(nc.variables["scan_index"], "scan_index")
        pc = scaled_whole_ints(nc.variables["point_count"], "point_count")
        mz_all, mz_miss = decode_var(nc.variables["mass_values"])
        iv_all, iv_miss = decode_var(nc.variables["intensity_values"])
        asn = (
            scaled_whole_ints(
                nc.variables["actual_scan_number"],
                "actual_scan_number",
                allow_negative=True,
            )
            if "actual_scan_number" in nc.variables
            else None
        )
        exp_type = (decode_attr(getattr(nc, "experiment_type", None)) or "").lower()
        pol_raw = (decode_attr(getattr(nc, "test_ionization_polarity", None)) or "").lower()
        ion_raw = (decode_attr(getattr(nc, "test_ionization_mode", None)) or "").lower()
        iv_unit = decode_attr(nc.variables["intensity_values"]._attributes.get("units"))

    expected_spec_type = (
        "centroid"
        if exp_type == "centroided mass spectrum"
        else ("profile" if exp_type == "continuum mass spectrum" else None)
    )
    expected_pol = (
        "positive"
        if pol_raw == "positive polarity"
        else ("negative" if pol_raw == "negative polarity" else None)
    )
    require(capture["stream"]["time_unit"] == "s", "Expected time_unit == 's'")
    require(capture["stream"]["value_unit"] == iv_unit, "Intensity unit mismatch")
    if ion_raw in {"electron impact", "electron ionization"}:
        require(
            capture["stream_context"]["ionization_mode"] == "ei",
            "Expected ionization_mode == 'ei'",
        )

    r_scans = capture["scans"]
    require(len(r_scans) == len(rt) > 0, f"Scan count mismatch: {len(r_scans)} vs {len(rt)}")

    max_tic_err = 0.0
    max_xic_err = 0.0
    total_points = 0
    total_tic = 0.0
    total_xic = 0.0
    xic_contributors = 0

    for i, r_scan in enumerate(r_scans):
        cnt = int(pc[i])
        start = int(si[i])
        mz_i = mz_all[start : start + cnt]
        mz_miss_i = mz_miss[start : start + cnt]
        iv_i = iv_all[start : start + cnt]
        iv_miss_i = iv_miss[start : start + cnt]
        total_points += cnt

        require(
            not bool(np.any(mz_miss_i)) and bool(np.all(np.isfinite(mz_i) & (mz_i > 0))),
            f"Scan {i} contains missing, non-finite, or non-positive m/z values",
        )
        non_miss_iv = iv_i[~iv_miss_i]
        require(
            bool(np.all(np.isfinite(non_miss_iv) & (non_miss_iv >= 0))),
            f"Scan {i} contains non-finite or negative intensities",
        )

        require(r_scan["scan_index"] == i + 1, f"Scan {i} scan_index mismatch")
        if asn is not None:
            require(
                r_scan["source_scan_id"] == f"scan={int(asn[i])}",
                f"Scan {i} source_scan_id mismatch",
            )
        require(r_scan["polarity"] == expected_pol, f"Scan {i} polarity mismatch")
        require(r_scan["spectrum_type"] == expected_spec_type, f"Scan {i} spectrum_type mismatch")
        require(float(r_scan["retention_time"]) == float(rt[i]), f"Scan {i} retention_time mismatch")
        require(r_scan["point_count"] == cnt, f"Scan {i} point_count mismatch")
        if cnt == 0:
            require(r_scan["source_row_first"] is None and r_scan["source_row_last"] is None, f"Scan {i} empty source_rows mismatch")
        else:
            require(r_scan["source_row_first"] == start + 1, f"Scan {i} first source_row mismatch")
            require(r_scan["source_row_last"] == start + cnt, f"Scan {i} last source_row mismatch")

        require(r_scan["mz_f64_sha256"] == f64_sha256(mz_i), f"Scan {i} m/z array SHA-256 mismatch")
        require(r_scan["intensity_f64_sha256"] == f64_sha256(iv_i), f"Scan {i} intensity array SHA-256 mismatch")

        if cnt == 0:
            expected_tic_status = "empty_scan"
            expected_tic: float | None = 0.0
        elif bool(np.any(iv_miss_i)):
            expected_tic_status = "missing_intensity"
            expected_tic = None
        else:
            expected_tic_status = "calculated"
            expected_tic = math.fsum(iv_i.tolist())

        require(
            r_scan["tic_status"] == expected_tic_status,
            f"Scan {i} TIC status mismatch: {r_scan['tic_status']} vs {expected_tic_status}",
        )
        if expected_tic is None:
            require(
                r_scan["tic_value"] is None,
                f"Scan {i} expected null TIC value for missing_intensity",
            )
        else:
            require(r_scan["tic_value"] is not None, f"Scan {i} unexpected null TIC value")
            tic_r = float(r_scan["tic_value"])
            tic_err = abs(tic_r - expected_tic)
            max_tic_err = max(max_tic_err, tic_err)
            require(
                tic_err <= max(1e-9, 1e-12 * abs(expected_tic)),
                f"Scan {i} TIC mismatch: {tic_r} vs {expected_tic}",
            )
            total_tic += expected_tic

        mask = (mz_i >= 72.5) & (mz_i <= 73.5)
        sel_count = int(np.sum(mask))
        require(r_scan["xic73_points"] == sel_count, f"Scan {i} XIC point count mismatch")
        if cnt == 0:
            expected_xic_status = "empty_scan"
            expected_xic: float | None = 0.0
        elif sel_count == 0:
            expected_xic_status = "empty_window"
            expected_xic = 0.0
        elif bool(np.any(iv_miss_i[mask])):
            expected_xic_status = "missing_intensity"
            expected_xic = None
        else:
            expected_xic_status = "calculated"
            expected_xic = math.fsum(iv_i[mask].tolist())

        require(
            r_scan.get("xic73_status") == expected_xic_status,
            f"Scan {i} XIC status mismatch: {r_scan.get('xic73_status')} vs {expected_xic_status}",
        )
        if expected_xic is None:
            require(
                r_scan["xic73_value"] is None,
                f"Scan {i} expected null XIC value for missing_intensity",
            )
        else:
            require(r_scan["xic73_value"] is not None, f"Scan {i} unexpected null XIC value")
            xic_r = float(r_scan["xic73_value"])
            xic_err = abs(xic_r - expected_xic)
            max_xic_err = max(max_xic_err, xic_err)
            require(
                xic_err <= max(1e-9, 1e-12 * abs(expected_xic)),
                f"Scan {i} XIC mismatch: {xic_r} vs {expected_xic}",
            )
            total_xic += expected_xic
        xic_contributors += sel_count

    report = {
        "input": str(args.input.name),
        "source_sha256": actual_sha,
        "scipy": version("scipy"),
        "numpy": version("numpy"),
        "spectra": len(r_scans),
        "points": total_points,
        "arrays_matched_exactly": 2 * len(r_scans),
        "tic_sum": total_tic,
        "xic73_sum": total_xic,
        "xic73_contributors": xic_contributors,
        "max_tic_abs_error": max_tic_err,
        "max_xic_abs_error": max_xic_err,
    }
    args.report.parent.mkdir(parents=True, exist_ok=True)
    text = json.dumps(report, indent=2, sort_keys=True)
    args.report.write_text(text + "\n", encoding="utf-8")
    print(text)


if __name__ == "__main__":
    main()
