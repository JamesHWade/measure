"""Independent SciPy check of the R scouting LSS fits.

Usage: ``python verify.py DATA_DIR REPORT.csv``.  The data directory contains
``methods.csv`` (one piecewise-linear B profile per run) and ``peaks.csv``.
Training rows are used to fit each analyte independently, and every report
row is checked.
"""

import csv
import math
import sys
from itertools import groupby
from pathlib import Path
from typing import NamedTuple

import numpy as np
from scipy.integrate import quad
from scipy.optimize import brentq, least_squares

T0 = 0.65
ABS_TOL = 1e-5
REL_TOL = 2e-6


def number(value: str | None) -> float:
    if value is None or value.strip() in ("", "NA", "NaN"):
        return math.nan
    return float(value)


def boolean(value: str | None) -> bool | None:
    if value is None or value.strip() in ("", "NA", "NaN"):
        return None
    value = value.strip().upper()
    if value in ("TRUE", "T"):
        return True
    if value in ("FALSE", "F"):
        return False
    raise ValueError(f"invalid logical value {value!r}")


def read_rows(path: Path) -> list[dict[str, str]]:
    with path.open(newline="", encoding="utf-8") as stream:
        rows = list(csv.DictReader(stream))
    if not rows:
        raise ValueError(f"{path} is empty")
    return rows


class Method(NamedTuple):
    method_id: str
    split: str
    time: np.ndarray
    fraction: np.ndarray


def methods(rows):
    # Assign splits again from the profiles in experiment order, without
    # using the archived method UUID or looking at any measured responses.
    out = {}
    seen = set()
    for run, group in groupby(rows, key=lambda x: x["run_id"]):
        knots = list(group)
        times = np.array([float(x["time"]) for x in knots])
        fractions = np.array([float(x["B"]) for x in knots])
        if (
            run in out
            or len(times) != 4
            or times[0] != 0
            or not np.all(np.isfinite(times) & np.isfinite(fractions))
            or not np.all(np.diff(times) > 0)
            or np.any((fractions < 0) | (fractions > 1))
            or any(float(x["flow_rate"]) != 0.4 for x in knots)
        ):
            raise ValueError(f"invalid method for {run}")
        signature = tuple(zip(times, fractions))
        split = "train" if len(seen) < 30 else "holdout"
        if signature in seen:
            split = "repeat"
        seen.add(signature)
        method_id = knots[0]["method_id"]
        if any(x["method_id"] != method_id or x["split"] != split for x in knots):
            raise ValueError(f"inconsistent method or split for {run}")
        out[run] = Method(method_id, split, times, fractions)
    if len(seen) != 46 or len(out) != 50:
        raise ValueError("expected 46 distinct gradients in 50 runs")
    return out


def integral(
    times: np.ndarray,
    fractions: np.ndarray,
    end: float,
    slope: float,
    weighted: bool = False,
) -> float:
    if end <= 0:
        return 0.0
    points = np.r_[0.0, times[(times > 0) & (times < end)], end]
    total = 0.0
    for left, right in zip(points[:-1], points[1:]):

        def value(t: float) -> float:
            phi = np.interp(t, times, fractions)
            factor = math.exp(slope * phi)
            return factor * phi if weighted else factor

        total += quad(value, left, right, epsabs=1e-11, epsrel=1e-11, limit=100)[0]
    return total


def fit(rows, by_run, hold_up_time=T0):
    observed = [
        row for row in rows if row["split"] == "train" and row["status"] == "observed"
    ]
    if len(observed) < 3:
        raise ValueError(f"{rows[0]['analyte_id']} has fewer than three training peaks")

    def residual(theta: np.ndarray) -> np.ndarray:
        ln_k0, slope = theta
        values = []
        for row in observed:
            _, _, times, fractions = by_run[row["run_id"]]
            z = number(row["location"]) - hold_up_time
            values.append(
                math.log(integral(times, fractions, z, slope) / hold_up_time) - ln_k0
            )
        return np.asarray(values)

    start = residual(np.array([0.0, 5.0])).mean()
    result = least_squares(
        residual,
        x0=np.array([np.clip(start, -99.0, 99.0), 5.0]),
        bounds=([-100.0, 0.0], [100.0, 100.0]),
        jac="3-point",
        max_nfev=500,
        xtol=1e-12,
        ftol=1e-12,
        gtol=1e-12,
    )
    if not result.success or not np.all(np.isfinite(result.x)):
        raise ValueError(f"fit failed for {rows[0]['analyte_id']}: {result.message}")
    df = len(observed) - 2
    covariance = (
        np.linalg.inv(result.jac.T @ result.jac) * (result.fun @ result.fun) / df
    )
    lnk, slope = result.x
    support = []
    for row in observed:
        _, _, times, fractions = by_run[row["run_id"]]
        z = number(row["location"]) - hold_up_time
        denominator = integral(times, fractions, z, slope)
        support.append(integral(times, fractions, z, slope, True) / denominator)
    return {
        "ln_k0": lnk,
        "hold_up_time": hold_up_time,
        "slope": slope,
        "training_median": np.median([number(r["location"]) for r in observed]),
        "covariance": covariance,
        "support": (min(support), max(support)),
    }


def predict(method: Method, model):
    _, _, times, fractions = method
    lnk, slope = float(model["ln_k0"]), float(model["slope"])
    limit = times[-1] - model["hold_up_time"]
    target = model["hold_up_time"] * math.exp(lnk)
    if limit <= 0 or integral(times, fractions, limit, slope) < target:
        return {
            "prediction_status": "not_eluted",
            "predicted": math.nan,
            "std_error": math.nan,
            "extrapolated": None,
        }

    root = brentq(
        lambda z: integral(times, fractions, z, slope) - target,
        0.0,
        limit,
        xtol=1e-12,
        rtol=1e-14,
    )
    denominator = integral(times, fractions, root, slope)
    effective = integral(times, fractions, root, slope, True) / denominator
    terminal = math.exp(slope * np.interp(root, times, fractions))
    scale = denominator / terminal
    gradient = scale * np.array([1.0, -effective])
    std_error = math.sqrt(max(0.0, gradient @ model["covariance"] @ gradient))
    lo, hi = model["support"]
    return {
        "prediction_status": "eluted",
        "predicted": root + model["hold_up_time"],
        "std_error": std_error,
        "extrapolated": bool(effective < lo - 1e-12 or effective > hi + 1e-12),
    }


def check_value(label: str, observed: str | None, expected: float) -> float:
    got = number(observed)
    if math.isnan(expected):
        if not math.isnan(got):
            raise AssertionError(f"{label}: expected NA, got {got}")
        return 0.0
    if not math.isfinite(got) or not math.isclose(
        got, expected, rel_tol=REL_TOL, abs_tol=ABS_TOL
    ):
        raise AssertionError(f"{label}: expected {expected:.12g}, got {got}")
    return abs(got - expected)


def main() -> None:
    if len(sys.argv) != 3:
        raise SystemExit("usage: verify.py DATA_DIR REPORT.csv")
    data_dir, report_path = Path(sys.argv[1]), Path(sys.argv[2])
    method_map = methods(read_rows(data_dir / "methods.csv"))
    peaks = []
    for row in read_rows(data_dir / "peaks.csv"):
        split = method_map[row["run_id"]].split
        peaks.append({**row, "split": split})
    by_analyte: dict[str, list[dict[str, str]]] = {}
    for row in peaks:
        by_analyte.setdefault(row["analyte_id"], []).append(row)
    peak_keys = [(row["run_id"], row["analyte_id"]) for row in peaks]
    if len(set(peak_keys)) != len(peak_keys):
        raise AssertionError("peaks.csv contains duplicate run_id/analyte_id keys")
    if len(by_analyte) != 7 or len(peak_keys) != 350:
        raise AssertionError("expected seven targets in every injection")
    models = {analyte: fit(rows, method_map) for analyte, rows in by_analyte.items()}
    expected: dict[tuple[str, str], dict[str, object]] = {}
    for analyte, rows in by_analyte.items():
        for row in rows:
            prediction = predict(method_map[row["run_id"]], models[analyte])
            location = number(row.get("location"))
            residual = (
                location - prediction["predicted"]
                if row["status"] == "observed"
                and math.isfinite(prediction["predicted"])
                else math.nan
            )
            expected[(row["run_id"], analyte)] = {
                **row,
                "method_id": method_map[row["run_id"]].method_id,
                "model": "lss/1",
                "method_revision": "zenodo-v1",
                "assignment_revision": "named-window-v1",
                "fit_revision": "first-30",
                "source_id": "zenodo:22109729/Sample7C/" + row["run_id"],
                "time_unit": "min",
                **models[analyte],
                **prediction,
                "location": location,
                "residual": residual,
            }

    report = read_rows(report_path)
    actual = {(row["run_id"], row["analyte_id"]): row for row in report}
    if len(actual) != len(report):
        raise AssertionError("report contains duplicate run_id/analyte_id keys")
    if set(actual) != set(expected):
        raise AssertionError(
            f"report keys differ: expected {len(expected)}, got {len(actual)}"
        )
    max_time = max_coeff = max_std_error = 0.0
    for key, want in expected.items():
        got = actual[key]
        for field in (
            "method_id",
            "model",
            "method_revision",
            "assignment_revision",
            "fit_revision",
            "source_id",
            "time_unit",
            "split",
            "status",
            "feature_id",
            "reason",
            "prediction_status",
        ):
            if got[field] != want[field]:
                raise AssertionError(
                    f"{key} {field}: expected {want[field]!r}, got {got[field]!r}"
                )
        for field in ("location", "reported_time"):
            check_value(f"{key} {field}", got[field], float(want[field] or "nan"))
        for field in (
            "ln_k0",
            "slope",
            "predicted",
            "std_error",
            "residual",
            "training_median",
        ):
            error = check_value(f"{key} {field}", got[field], float(want[field]))
            if field in ("ln_k0", "slope"):
                max_coeff = max(max_coeff, error)
            elif field == "std_error":
                max_std_error = max(max_std_error, error)
            else:
                max_time = max(max_time, error)
        observed_flag = boolean(got["extrapolated"])
        if observed_flag != want["extrapolated"]:
            raise AssertionError(
                f"{key} extrapolated: expected {want['extrapolated']!r}, got {observed_flag!r}"
            )
    print(
        f"Verified {len(expected)} rows across {len(models)} analytes "
        f"(train + holdout/repeat); max time error {max_time:.3g} min, "
        f"coefficient error {max_coeff:.3g}, standard error difference {max_std_error:.3g} min."
    )


if __name__ == "__main__":
    main()
