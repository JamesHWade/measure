#!/usr/bin/env python3
"""Compare a measure mzML capture with an independent Pyteomics decode."""

from __future__ import annotations

import argparse
import csv
import hashlib
import json
import math
from itertools import groupby
from pathlib import Path
from typing import Any

import numpy as np
from pyteomics import mzml

LOWER_MZ = 216.087
UPPER_MZ = 216.097
EXPECTED_SOURCE_SHA256 = (
    "6bbe5aed4aa800f9d8b46d125760f832d7f5f38ef455251dff265fc208e16ad0"
)

COHERENCE_CASES = (
    {
        "time_range": (0.94, 1.02),
        "targets": (
            ("anchor", 216.092),
            ("spike", 191.018),
            ("split", 148.066),
            ("absent", 2000.0),
        ),
    },
    {
        "time_range": (1.034, 1.069),
        "targets": (
            ("anchor", 198.187),
            ("companion", 126.039),
            ("background", 144.050),
        ),
    },
)


def parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--input", required=True, type=Path)
    parser.add_argument("--capture", required=True, type=Path)
    parser.add_argument("--csv", required=True, type=Path)
    parser.add_argument("--report", required=True, type=Path)
    parser.add_argument(
        "--negative-control",
        action="store_true",
        help="Deliberately alter one captured coordinate; expected to fail.",
    )
    parser.add_argument(
        "--negative-coherence-control",
        action="store_true",
        dest="negative_coherence",
        help="Deliberately alter captured coherence FWHM; expected to fail.",
    )
    return parser.parse_args()


def unit_name(value: Any) -> str:
    text = str(value or "").lower()
    if text in {"min", "minute", "minutes"}:
        return "min"
    if text in {"s", "second", "seconds"}:
        return "s"
    return text


def value_hash(values: np.ndarray) -> str:
    return hashlib.sha256(
        np.asarray(values, dtype="<f8").tobytes(order="C")
    ).hexdigest()


def exact_values(left: list[float], right: np.ndarray) -> bool:
    left_array = np.asarray(left, dtype=np.float64)
    right_array = np.asarray(right, dtype=np.float64)
    return left_array.shape == right_array.shape and np.array_equal(
        left_array, right_array, equal_nan=True
    )


def trace_map(capture: dict[str, Any], name: str) -> dict[str, dict[str, Any]]:
    return {row["scan_id"]: row for row in capture["traces"][name]}


def abs_relative_error(actual: float, expected: float) -> tuple[float, float]:
    absolute = abs(actual - expected)
    relative = absolute / abs(expected) if expected != 0 else absolute
    return absolute, relative


def _coherence_trace(scans, target_mz):
    links = []
    for scan in scans:
        mz = np.asarray(scan["m/z array"], dtype=float)
        mask = (mz >= target_mz - 0.005) & (mz <= target_mz + 0.005)
        links.append(
            {
                "scan_id": str(scan["id"]),
                "point_indices": (np.flatnonzero(mask) + 1).tolist(),
                "value": math.fsum(scan["intensity array"][mask]),
            }
        )
    return links


def _coherence_expected(py_scans, case):
    """Independently calculate shape and decisions for the two frozen panels."""
    lo, hi = case["time_range"]
    scans = [
        scan
        for scan in py_scans
        if "positive scan" in scan
        and int(scan["ms level"]) == 1
        and lo <= float(scan["scanList"]["scan"][0]["scan start time"]) <= hi
    ]
    times = np.array(
        [float(s["scanList"]["scan"][0]["scan start time"]) for s in scans]
    )
    rows, spectrum = [], []
    for ion_id, target_mz in case["targets"]:
        links = _coherence_trace(scans, target_mz)
        values = np.array([link["value"] for link in links])
        row = {
            "ion_id": ion_id,
            "mz": target_mz,
            "links": links,
            "saturation_unknown": any(link["point_indices"] for link in links),
            "status": "no_evidence",
            "decision": "no_evidence",
            "included": False,
            "shape_status": "unavailable",
            "apex_scan_id": None,
            "apex_delta": None,
            "baseline": None,
            "prominence": None,
            "n_local_maxima": None,
            "half_height_left": None,
            "half_height_right": None,
            "fwhm": None,
            "cosine": None,
        }
        rows.append(row)
        if not values.any():
            continue

        apex = int(values.argmax())
        if (
            apex in (0, len(values) - 1)
            or np.count_nonzero(values == values[apex]) != 1
        ):
            raise ValueError(f"Unexpected MM8 apex at {target_mz}")
        baseline = float(max(values[0], values[-1]))
        prominence = float(values[apex] - baseline)
        runs = [v for v, _ in groupby(values)]
        maxima = sum(int(a < b > c) for a, b, c in zip(runs, runs[1:], runs[2:]))
        profile = np.maximum(values - baseline, 0)
        if ion_id == "anchor":
            anchor_index, reference = apex, profile
        row.update(
            status="detected",
            apex_scan_id=str(scans[apex]["id"]),
            baseline=baseline,
            prominence=prominence,
            n_local_maxima=maxima,
            apex_delta=float(abs(times[apex] - times[anchor_index])),
        )
        if maxima > 1:
            row.update(shape_status="multiple_peaks", decision="multiple_peaks")
            continue

        # Interpolate each rising flank from outside the peak toward its apex.
        half = baseline + prominence / 2
        left = int(np.flatnonzero(values[:apex] <= half)[-1])
        right = int(np.flatnonzero(values[apex:] <= half)[0]) + apex
        rises = [left, left + 1]
        falls = [right, right - 1]
        t1 = float(np.interp(half, values[rises], times[rises]))
        t2 = float(np.interp(half, values[falls], times[falls]))
        cosine = np.dot(profile, reference) / (
            np.linalg.norm(profile) * np.linalg.norm(reference)
        )
        row.update(
            shape_status="single_peak",
            half_height_left=t1,
            half_height_right=t2,
            fwhm=t2 - t1,
            cosine=float(cosine),
        )
        if prominence < 100:
            row["decision"] = "low_prominence"
        elif row["apex_delta"] > 0.006:
            row["decision"] = "apex_mismatch"
        elif cosine < 0.9:
            row["decision"] = "shape_mismatch"
        else:
            row.update(
                decision="anchor" if ion_id == "anchor" else "included", included=True
            )
            spectrum.append(
                {
                    "ion_id": ion_id,
                    "mz": target_mz,
                    "intensity": float(values[anchor_index]),
                }
            )
    return {
        "apex_scan_id": rows[0]["apex_scan_id"],
        "summary": rows,
        "spectrum": spectrum,
    }


def _compare_fields(actual, expected, path, failures):
    """Check all fields, including explicit nulls and ordered one-based links."""
    if isinstance(expected, dict) and isinstance(actual, dict):
        if actual.keys() != expected.keys():
            failures.append(
                f"{path}: unexpected or missing fields {actual.keys() ^ expected.keys()}"
            )
        for key in expected:
            if key in actual:
                _compare_fields(actual[key], expected[key], f"{path}.{key}", failures)
    elif isinstance(expected, list) and isinstance(actual, list):
        if len(actual) != len(expected):
            failures.append(
                f"{path}: expected {len(expected)} elements, got {len(actual)}"
            )
        for index, (got, want) in enumerate(zip(actual, expected)):
            _compare_fields(got, want, f"{path}[{index}]", failures)
    elif isinstance(expected, float):
        # Doubles from R use round-trippable decimal strings.
        try:
            number = float(actual) if isinstance(actual, str) else math.nan
        except ValueError:
            number = math.nan
        if not math.isclose(number, expected, rel_tol=2e-12, abs_tol=2e-12):
            failures.append(f"{path}: expected {expected!r}, got {actual!r}")
    elif type(actual) is not type(expected) or actual != expected:
        failures.append(f"{path}: expected {expected!r}, got {actual!r}")


def compare_coherence(capture, py_scans, negative_control=False):
    if negative_control:
        row = capture["coherence"][0]["summary"][0]
        row["fwhm"] = str(float(row["fwhm"]) + 1)
    expected = [_coherence_expected(py_scans, case) for case in COHERENCE_CASES]
    failures = []
    _compare_fields(capture.get("coherence"), expected, "coherence", failures)
    report = [
        {
            "apex_scan_id": case["apex_scan_id"],
            "decisions": {row["ion_id"]: row["decision"] for row in case["summary"]},
            "scan_links": sum(len(row["links"]) for row in case["summary"]),
        }
        for case in expected
    ]
    return failures, {"all_checks_passed": not failures, "cases": report}


def main() -> int:
    args = parse_args()
    capture = json.loads(args.capture.read_text(encoding="utf-8"))
    if args.negative_control:
        capture["scans"][0]["mz"][0] = f"{float(capture['scans'][0]['mz'][0]) + 1:.17g}"
    source_sha256 = hashlib.sha256(args.input.read_bytes()).hexdigest()
    failures: list[str] = []

    if source_sha256 != EXPECTED_SOURCE_SHA256:
        failures.append("input SHA-256 is not the frozen MM8 source")
    if capture["input"]["source_sha256"] != EXPECTED_SOURCE_SHA256:
        failures.append("measure source SHA-256 is not the frozen MM8 source")
    if capture["input"]["source_sha256"] != source_sha256:
        failures.append("source SHA-256 differs from the input bytes")
    if capture["stream"]["time_unit"] not in {"min", "s"}:
        failures.append("measure returned an unsupported retention-time unit")

    tic_rows = trace_map(capture, "tic")
    xic_rows = trace_map(capture, "xic")
    csv_rows: list[dict[str, Any]] = []
    expected_points = 0
    array_count = 0
    all_arrays_exact = True
    all_point_links_exact = True
    all_metadata_exact = True
    total_tic = 0.0
    total_xic = 0.0
    total_xic_contributors = 0
    max_tic_error = 0.0
    max_xic_error = 0.0

    with mzml.read(str(args.input), use_index=False) as reader:
        py_scans = list(reader)

    coherence_report = {"all_checks_passed": False, "cases": []}
    if source_sha256 == EXPECTED_SOURCE_SHA256:
        coherence_failures, coherence_report = compare_coherence(
            capture, py_scans, negative_control=args.negative_coherence
        )
        failures.extend(coherence_failures)

    r_scans = capture["scans"]
    if len(r_scans) != len(py_scans):
        failures.append(
            f"scan count differs: measure={len(r_scans)} pyteomics={len(py_scans)}"
        )
    if len(tic_rows) != len(py_scans) or len(xic_rows) != len(py_scans):
        failures.append("trace row counts do not match the decoded scan count")
    expected_scan_ids = [str(scan["id"]) for scan in py_scans]
    for trace_name in ("tic", "xic"):
        actual_scan_ids = [row["scan_id"] for row in capture["traces"][trace_name]]
        if actual_scan_ids != expected_scan_ids:
            failures.append(f"{trace_name} trace row order differs")

    for position, (r_scan, py_scan) in enumerate(zip(r_scans, py_scans), start=1):
        scan_id = str(py_scan["id"])
        mz_array = np.asarray(py_scan["m/z array"], dtype=np.float64)
        intensity_array = np.asarray(py_scan["intensity array"], dtype=np.float64)
        n_points = len(mz_array)
        py_rt = float(py_scan["scanList"]["scan"][0]["scan start time"])
        py_unit = unit_name(
            getattr(py_scan["scanList"]["scan"][0]["scan start time"], "unit_info", "")
        )
        py_polarity = "positive" if "positive scan" in py_scan else "negative"
        expected_rows = list(range(expected_points + 1, expected_points + n_points + 1))
        expected_points += n_points
        array_count += 2

        metadata_checks = {
            "scan_id": r_scan["scan_id"] == scan_id,
            "source_scan_id": r_scan["source_scan_id"] == scan_id,
            "scan_index": r_scan["scan_index"] == position,
            "scan_status": r_scan["scan_status"] == "acquired",
            "polarity": r_scan["polarity"] == py_polarity,
            "ms_level": r_scan["ms_level"] == int(py_scan["ms level"]),
            "spectrum_type": r_scan["spectrum_type"] == "centroid",
            "retention_time": float(r_scan["retention_time"]) == py_rt,
            "time_unit": capture["stream"]["time_unit"] == py_unit,
            "length": len(r_scan["mz"]) == n_points,
            "source_rows": r_scan["source_rows"] == expected_rows,
        }
        failed_metadata = [
            name for name, passed in metadata_checks.items() if not passed
        ]
        if failed_metadata:
            all_metadata_exact = False
            failures.append(
                f"{scan_id}: metadata mismatch: {', '.join(failed_metadata)}"
            )

        mz_exact = exact_values(r_scan["mz"], mz_array)
        intensity_exact = exact_values(r_scan["intensity"], intensity_array)
        all_arrays_exact &= mz_exact and intensity_exact
        if not mz_exact:
            failures.append(f"{scan_id}: m/z array differs")
        if not intensity_exact:
            failures.append(f"{scan_id}: intensity array differs")

        tic_row = tic_rows.get(scan_id)
        xic_row = xic_rows.get(scan_id)
        if tic_row is None or xic_row is None:
            failures.append(f"{scan_id}: trace row is missing")
            continue

        trace_metadata_checks = {
            "tic_scan_index": tic_row["scan_index"] == position,
            "xic_scan_index": xic_row["scan_index"] == position,
            "tic_source_scan_id": tic_row["source_scan_id"] == scan_id,
            "xic_source_scan_id": xic_row["source_scan_id"] == scan_id,
            "tic_retention_time": float(tic_row["retention_time"]) == py_rt,
            "xic_retention_time": float(xic_row["retention_time"]) == py_rt,
        }
        failed_trace_metadata = [
            name for name, passed in trace_metadata_checks.items() if not passed
        ]
        if failed_trace_metadata:
            all_metadata_exact = False
            failures.append(
                f"{scan_id}: trace metadata mismatch: "
                + ", ".join(failed_trace_metadata)
            )

        mask = (mz_array >= LOWER_MZ) & (mz_array <= UPPER_MZ)
        tic = math.fsum(float(value) for value in intensity_array)
        xic = math.fsum(float(value) for value in intensity_array[mask])
        xic_contributors = int(mask.sum())
        tic_error, tic_relative_error = abs_relative_error(float(tic_row["value"]), tic)
        xic_error, xic_relative_error = abs_relative_error(float(xic_row["value"]), xic)
        max_tic_error = max(max_tic_error, tic_error)
        max_xic_error = max(max_xic_error, xic_error)
        if tic_error != 0.0:
            failures.append(f"{scan_id}: TIC error is {tic_error:.17g}")
        if xic_error != 0.0:
            failures.append(f"{scan_id}: XIC error is {xic_error:.17g}")
        total_tic += tic
        total_xic += xic
        total_xic_contributors += xic_contributors

        expected_tic_indices = list(range(1, n_points + 1))
        expected_xic_indices = [index + 1 for index in np.flatnonzero(mask)]
        point_checks = (
            tic_row["point_indices"] == expected_tic_indices
            and xic_row["point_indices"] == expected_xic_indices
            and tic_row["status"] == "calculated"
            and xic_row["status"]
            == ("calculated" if xic_contributors else "empty_window")
            and tic_row["selected_points"] == n_points
            and xic_row["selected_points"] == xic_contributors
        )
        all_point_links_exact &= point_checks
        if not point_checks:
            failures.append(f"{scan_id}: trace contributor links differ")

        csv_rows.append(
            {
                "scan_index": position,
                "source_scan_id": scan_id,
                "retention_time": f"{py_rt:.17g}",
                "n_points": n_points,
                "tic_contributors": n_points,
                "tic": f"{tic:.17g}",
                "xic": f"{xic:.17g}",
                "xic_contributors": xic_contributors,
                "tic_abs_error": f"{tic_error:.17g}",
                "tic_relative_error": f"{tic_relative_error:.17g}",
                "xic_abs_error": f"{xic_error:.17g}",
                "xic_relative_error": f"{xic_relative_error:.17g}",
            }
        )

    target_rows = []
    for py_scan in py_scans:
        rt = float(py_scan["scanList"]["scan"][0]["scan start time"])
        if not (0.94 <= rt <= 1.02):
            continue
        mz_array = np.asarray(py_scan["m/z array"], dtype=np.float64)
        intensity_array = np.asarray(py_scan["intensity array"], dtype=np.float64)
        mask = (mz_array >= LOWER_MZ) & (mz_array <= UPPER_MZ)
        target_rows.append((rt, math.fsum(float(v) for v in intensity_array[mask])))

    target_area = None
    target_apex_time = None
    target_height = None
    target_n_points = len(target_rows)
    if target_rows:
        target_times = [row[0] for row in target_rows]
        target_values = [row[1] for row in target_rows]
        target_area = 0.0
        for left, right, left_value, right_value in zip(
            target_times,
            target_times[1:],
            target_values,
            target_values[1:],
        ):
            target_area += (right - left) * (left_value + right_value) / 2
        target_height = max(target_values)
        target_apex_time = target_times[target_values.index(target_height)]
        target_evidence = capture.get("target_evidence", {})
        target_checks = {
            "n_points": target_evidence.get("n_points") == target_n_points,
            "area": float(target_evidence.get("area")) == target_area,
            "apex_time": float(target_evidence.get("apex_time")) == target_apex_time,
            "height": float(target_evidence.get("height")) == target_height,
        }
        if not all(target_checks.values()):
            failures.append(
                "target evidence differs: "
                + ", ".join(
                    name for name, passed in target_checks.items() if not passed
                )
            )
    else:
        failures.append("target evidence has no scans in the requested time range")

    args.csv.parent.mkdir(parents=True, exist_ok=True)
    with args.csv.open("w", encoding="utf-8", newline="") as handle:
        fieldnames = list(csv_rows[0]) if csv_rows else []
        writer = csv.DictWriter(handle, fieldnames=fieldnames, lineterminator="\n")
        if fieldnames:
            writer.writeheader()
            writer.writerows(csv_rows)

    report = {
        "input": str(args.input),
        "source_sha256": source_sha256,
        "scan_count": len(py_scans),
        "centroid_count": expected_points,
        "array_count": array_count,
        "all_metadata_exact": all_metadata_exact,
        "all_arrays_exact": all_arrays_exact,
        "all_point_links_exact": all_point_links_exact,
        "source_rows_one_based_flattened": expected_points > 0,
        "tic_sum": total_tic,
        "xic_sum": total_xic,
        "xic_contributors": total_xic_contributors,
        "max_tic_abs_error": max_tic_error,
        "max_xic_abs_error": max_xic_error,
        "target_evidence": {
            "n_points": target_n_points,
            "area": target_area,
            "apex_time": target_apex_time,
            "height": target_height,
        },
        "coherence": coherence_report,
        "mz_array_sha256_first": value_hash(
            np.asarray(py_scans[0]["m/z array"], dtype=np.float64)
        )
        if py_scans
        else None,
        "intensity_array_sha256_first": value_hash(
            np.asarray(py_scans[0]["intensity array"], dtype=np.float64)
        )
        if py_scans
        else None,
        "failures": failures,
    }
    report["all_checks_passed"] = not failures
    args.report.parent.mkdir(parents=True, exist_ok=True)
    args.report.write_text(json.dumps(report, indent=2) + "\n", encoding="utf-8")
    print(json.dumps(report, indent=2))
    return 0 if not failures else 1


if __name__ == "__main__":
    raise SystemExit(main())
