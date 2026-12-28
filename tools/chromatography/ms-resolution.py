#!/usr/bin/env python3
"""Compare R's MM8 separation CSV with an independent Pyteomics calculation.

The CSV columns are ``case,candidate_id,scan_id,apex_time,fwhm,``
``critical_resolution,acceptance_pass``. Empty fields are the only missing
value representation. ``--negative-control`` perturbs one reference FWHM, so a
correct CSV should then fail.
"""

from __future__ import annotations

import argparse
import csv
import hashlib
import itertools
import math
import sys
from pathlib import Path

SOURCE_SHA256 = "6bbe5aed4aa800f9d8b46d125760f832d7f5f38ef455251dff265fc208e16ad0"
FIELDS = (
    "case",
    "candidate_id",
    "scan_id",
    "apex_time",
    "fwhm",
    "critical_resolution",
    "acceptance_pass",
)
CANDIDATES = {
    "early": (216.092, 0.94, 1.02),
    "late": (198.187, 1.034, 1.069),
    "companion": (126.039, 1.034, 1.069),
    "blank": (2000.0, 0.94, 1.02),
}
CASES = (
    ("separated", ("early", "late")),
    ("coeluting", ("late", "companion")),
    ("absent", ("early", "blank", "late")),
)
EXPECTED_ROWS = tuple(
    (case, candidate) for case, candidates in CASES for candidate in candidates
)
HALF_WIDTH, MIN_PROMINENCE, MIN_RESOLUTION, TOLERANCE = 0.005, 100.0, 1.25, 2e-12


def parse_args():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--input", required=True, type=Path, help="MM8.mzML")
    parser.add_argument("--observed", required=True, type=Path, help="R CSV")
    parser.add_argument(
        "--negative-control",
        action="store_true",
        help="Perturb early FWHM; expect failure",
    )
    return parser.parse_args()


def number(value, label):
    try:
        value = float(value)
    except (TypeError, ValueError) as error:
        raise ValueError(f"{label} is not numeric: {value!r}") from error
    if not math.isfinite(value):
        raise ValueError(f"{label} is not finite: {value!r}")
    return value


def read_scans(path):
    digest = hashlib.sha256(path.read_bytes()).hexdigest()
    if digest != SOURCE_SHA256:
        raise ValueError(f"unexpected MM8 source SHA-256: {digest}")
    try:
        from pyteomics import mzml
    except ImportError as error:
        raise ValueError("Pyteomics is required") from error
    scans = []
    with mzml.MzML(str(path)) as reader:
        for spectrum in reader:
            if int(spectrum.get("ms level", 0)) != 1 or "positive scan" not in spectrum:
                continue
            time = spectrum["scanList"]["scan"][0]["scan start time"]
            if time.unit_info != "minute":
                raise ValueError("MM8 times must be in minutes")
            if not any(lo <= time <= hi for _, lo, hi in CANDIDATES.values()):
                continue
            # Promote binary32 coordinates before comparing with the decimal bounds.
            points = list(
                zip(
                    map(float, spectrum["m/z array"]),
                    spectrum["intensity array"],
                    strict=True,
                )
            )
            scans.append(
                {
                    "id": str(spectrum["id"]),
                    "time": number(time, "scan time"),
                    "points": points,
                }
            )
    if not scans:
        raise ValueError("MM8 has no positive MS1 scans")
    return scans


def measure(candidate_id, scans):
    target_mz, start, stop = CANDIDATES[candidate_id]
    trace = []
    for scan in scans:
        if start <= scan["time"] <= stop:
            value = math.fsum(
                intensity
                for mz, intensity in scan["points"]
                if target_mz - HALF_WIDTH <= mz <= target_mz + HALF_WIDTH
            )
            trace.append((scan["id"], scan["time"], value))
    missing = {
        "status": "unavailable",
        "scan_id": None,
        "apex_time": None,
        "fwhm": None,
    }
    values = [row[2] for row in trace]
    height = max(values, default=0)
    if len(values) < 3 or height <= 0:
        return missing
    apexes = [i for i, value in enumerate(values) if value == height]
    if len(apexes) != 1 or apexes[0] in (0, len(values) - 1):
        return missing
    apex = apexes[0]
    baseline = max(values[0], values[-1])
    if values[apex] - baseline < MIN_PROMINENCE:
        return missing
    level = baseline + (values[apex] - baseline) / 2
    below = [i for i, value in enumerate(values) if value <= level]
    left, right = max(i for i in below if i < apex), min(i for i in below if i > apex)

    def crossing(outer, inner):
        t0, y0 = trace[outer][1:]
        t1, y1 = trace[inner][1:]
        if y1 == y0:
            raise ValueError(f"{candidate_id} half-height segment is flat")
        return t0 + (level - y0) / (y1 - y0) * (t1 - t0)

    fwhm = crossing(right, right - 1) - crossing(left, left + 1)
    if not math.isfinite(fwhm) or fwhm <= 0:
        return missing
    return {
        "status": "detected",
        "scan_id": trace[apex][0],
        "apex_time": trace[apex][1],
        "fwhm": fwhm,
    }


def reference(scans):
    candidates = {candidate: measure(candidate, scans) for candidate in CANDIDATES}
    cases, factor = {}, math.sqrt(2 * math.log(2))
    for case_name, candidate_ids in CASES:
        peaks = [candidates[candidate] for candidate in candidate_ids]
        critical = None
        if all(peak["status"] == "detected" for peak in peaks):
            peaks = sorted(peaks, key=lambda peak: peak["apex_time"])
            resolutions = [
                factor
                * abs(right["apex_time"] - left["apex_time"])
                / (left["fwhm"] + right["fwhm"])
                for left, right in itertools.pairwise(peaks)
            ]
            critical = min(resolutions)
        cases[case_name] = {
            "critical": critical,
            "pass": critical is not None and critical >= MIN_RESOLUTION,
        }
    return candidates, cases


def optional_number(text, label):
    return None if not text else number(text, label)


def read_observed(path):
    try:
        handle = path.open("r", encoding="utf-8-sig", newline="")
    except OSError as error:
        raise ValueError(f"cannot read observed CSV: {error}") from error
    with handle:
        try:
            reader = csv.DictReader(handle, strict=True)
            if reader.fieldnames != list(FIELDS):
                raise ValueError("observed columns must be exactly " + ",".join(FIELDS))
            rows = list(reader)
        except csv.Error as error:
            raise ValueError(f"malformed observed CSV: {error}") from error
    if len(rows) != len(EXPECTED_ROWS):
        raise ValueError(f"expected {len(EXPECTED_ROWS)} rows, got {len(rows)}")
    ids = [(row["case"], row["candidate_id"]) for row in rows]
    if ids != list(EXPECTED_ROWS):
        raise ValueError(f"unexpected case/candidate rows: {ids!r}")
    parsed = []
    for row_number, row in enumerate(rows, 2):
        if None in row or any(value is None for value in row.values()):
            raise ValueError(f"row {row_number} has the wrong number of CSV fields")
        passed = row["acceptance_pass"]
        if passed not in ("TRUE", "FALSE"):
            raise ValueError(f"row {row_number} acceptance_pass must be TRUE/FALSE")
        parsed.append(
            {
                "scan_id": row["scan_id"],
                "apex_time": optional_number(
                    row["apex_time"], f"row {row_number} apex_time"
                ),
                "fwhm": optional_number(row["fwhm"], f"row {row_number} fwhm"),
                "critical": optional_number(
                    row["critical_resolution"], f"row {row_number} critical_resolution"
                ),
                "pass": passed == "TRUE",
            }
        )
    return parsed


def close(observed, expected):
    return (
        observed is expected
        if observed is None or expected is None
        else math.isclose(observed, expected, rel_tol=TOLERANCE, abs_tol=TOLERANCE)
    )


def compare(rows, candidates, cases):
    failures = []
    for row, (case_name, candidate_id) in zip(rows, EXPECTED_ROWS):
        peak, panel = candidates[candidate_id], cases[case_name]
        prefix, detected = f"{case_name}/{candidate_id}", peak["status"] == "detected"
        expected_scan = peak["scan_id"] if detected else ""
        if row["scan_id"] != expected_scan:
            failures.append(
                f"{prefix} scan_id: expected {expected_scan!r}, got {row['scan_id']!r}"
            )
        for field in ("apex_time", "fwhm"):
            expected = peak[field] if detected else None
            if not close(row[field], expected):
                failures.append(
                    f"{prefix} {field}: expected {expected!r}, got {row[field]!r}"
                )
        if not close(row["critical"], panel["critical"]):
            failures.append(
                f"{prefix} critical_resolution: expected {panel['critical']!r}, got {row['critical']!r}"
            )
        if row["pass"] is not panel["pass"]:
            failures.append(
                f"{prefix} acceptance_pass: expected {panel['pass']!r}, got {row['pass']!r}"
            )
    return failures


def main():
    args = parse_args()
    try:
        candidates, cases = reference(read_scans(args.input))
        if args.negative_control:
            candidates["early"]["fwhm"] += 1
        failures = compare(read_observed(args.observed), candidates, cases)
    except (OSError, ValueError, KeyError, TypeError) as error:
        print(f"FAIL: {error}", file=sys.stderr)
        return 1
    if failures:
        print(
            "FAIL: observed CSV differs from independent MM8 reference", file=sys.stderr
        )
        print("\n".join(f"- {failure}" for failure in failures), file=sys.stderr)
        return 1
    print(
        f"PASS: MM8 reference comparison ({len(EXPECTED_ROWS)} rows; SHA-256 {SOURCE_SHA256})"
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
