"""Independent log-width fits and UV half-prominence checks for Sample7C."""

import math
import sys
from collections import defaultdict
from pathlib import Path

import numpy as np
from scipy.optimize import least_squares
from scipy.signal import peak_widths
from verify import methods, number, read_rows
from verify_models import DWELL, HOLD, fit, inverse_k, predict, width
from verify_timing import inlet
from verify_widths import ABS_TOL, adjacent, compare, critical, observations


def fit_floor(a, y):
    # Joint fit in squared FWHM units. Normalize by the constant-plate fit
    # and the median width so both coordinates are of comparable magnitude.
    x = a * np.exp(np.mean(np.log(y / a)))
    typical = np.median(y)
    design = np.column_stack([x**2, np.full(len(a), typical**2)])
    opt = least_squares(
        lambda p: 0.5 * np.log(design @ p) - np.log(y),
        [1, 0.1],
        bounds=(0, np.inf),
        jac="3-point",
        ftol=1e-13,
        xtol=1e-13,
        gtol=1e-13,
    )
    if not opt.success or opt.x[0] <= 1e-10:
        raise AssertionError("unidentified plate contribution")
    if opt.x[1] < 1e-10:
        sem = np.std(np.log(y / a), ddof=1) / math.sqrt(len(y))
        return 0.0, lambda z: (z, z * sem)
    covariance = 2 * opt.cost / (len(y) - 2) * np.linalg.inv(opt.jac.T @ opt.jac)

    def estimate(z):
        row = np.array([z**2, typical**2])
        value = math.sqrt(row @ opt.x)
        return value, math.sqrt(row @ covariance @ row) / (2 * value)

    return typical * math.sqrt(opt.x[1]), estimate


def predictions(data):
    profiles = {
        k: inlet(v, DWELL) for k, v in methods(read_rows(data / "methods.csv")).items()
    }
    targets = observations(data, profiles)
    train = [k for k, v in profiles.items() if v.split == "train"]
    blocks = {k: f"block-{i // 6 + 1}" for i, k in enumerate(train)}
    result = {}
    for omit in [*sorted(set(blocks.values())), "transfer"]:
        calibration = []
        pending = {}
        for name, rows in targets.items():
            runs = [
                k
                for k in train
                if blocks[k] != omit and rows[k]["status"] == "observed"
            ]
            theta = fit(
                [(profiles[k], number(rows[k]["location"])) for k in runs], True, True
            ).x

            def features(key, theta=theta):
                m = profiles[key]
                time = predict(m, theta)
                if not math.isfinite(time):
                    return time, math.nan, math.nan
                phi = np.interp(time - HOLD, m.time, m.fraction)
                return (
                    time,
                    width(m, time, theta),
                    HOLD * (1 + 1 / inverse_k(phi, theta)),
                )

            _, nominal, iso = np.array([features(k) for k in runs]).T
            y = np.array([rows[k]["fwhm_min"] for k in runs])
            calibration.extend(zip(iso, y, strict=True))
            offset = np.mean(np.log(y / nominal))
            floor, estimate = fit_floor(nominal, y)
            power = np.polyfit(np.log(nominal), np.log(y), 1)
            for run, row in rows.items():
                if blocks.get(run, "transfer") != omit:
                    continue
                time, scale, t_iso = features(run)
                plate = scale * math.exp(offset)
                value, se = estimate(plate)
                pending[run, name] = {
                    "assessment": omit,
                    "split": row["split"],
                    "status": row["status"],
                    "location": number(row["location"]),
                    "fwhm_min": row["fwhm_min"],
                    "predicted_time": time,
                    "prediction_status": "eluted"
                    if math.isfinite(time)
                    else "not_eluted",
                    "iso": t_iso,
                    "median_width": np.median(y),
                    "plates": plate,
                    "floor_width": value,
                    "floor_fwhm": floor,
                    "floor_se": se,
                    "power_width": math.exp(np.polyval(power, math.log(scale))),
                    "width_extrapolated": None
                    if math.isnan(scale)
                    else not min(nominal) * (1 - 1e-10)
                    <= scale
                    <= max(nominal) * (1 + 1e-10),
                }
        global_fit = np.polyfit(*np.array(calibration).T, 2)
        for key, row in pending.items():
            row["global_width"] = np.polyval(global_fit, row["iso"])
            result[key] = row
    return result


def signals(data):
    samples = defaultdict(list)
    for row in read_rows(data / "uv-windows.csv"):
        samples[row["run_id"], row["feature_id"]].append(row)
    widths = {
        (row["run_id"], row["feature_id"]): row
        for row in read_rows(data / "widths.csv")
        if row["feature_id"]
    }
    result = {}
    for key, points in samples.items():
        t, y = np.array([(float(p["time_min"]), float(p["uv"])) for p in points]).T
        if not np.allclose(np.diff(t) * 60, 0.2):
            raise AssertionError(f"{key} unexpected UV grid")
        row = widths[key]
        values = {
            "analyte_id": row["analyte_id"],
            "fitted_s": 60 * number(row["fwhm_min"]),
        }
        for name, pad in [("window_s", 0), ("expanded_s", 0.02)]:
            keep = (t >= float(points[0]["start_min"]) - pad) & (
                t <= float(points[0]["end_min"]) + pad
            )
            x = t[keep] * 60
            z = y[keep] - np.interp(x, x[[0, -1]], y[keep][[0, -1]])
            _, _, left, right = peak_widths(z, [np.argmax(z)], rel_height=0.5)
            values[name] = np.diff(
                np.interp([left[0], right[0]], np.arange(len(x)), x)
            )[0]
        result[key] = values
    return result


def substitutions(data, expected):
    source = {
        row["run_id"]: number(row["source_critical_resolution"])
        for row in read_rows(data / "widths.csv")
    }
    panels = defaultdict(list)
    for (run, name), row in expected.items():
        if row["split"] == "holdout" and row["status"] == "observed":
            panels[run].append(dict(row, analyte_id=name))
    swaps = {}
    for run, rows in panels.items():
        if len(rows) != 7:
            continue
        swaps[(run,)] = {
            "observed": critical(adjacent(rows, "location", "fwhm_min")),
            "plates_pred": critical(adjacent(rows, "predicted_time", "plates")),
            "floor_pred": critical(adjacent(rows, "predicted_time", "floor_width")),
            "exact_width": critical(adjacent(rows, "predicted_time", "fwhm_min")),
            "exact_time_plates": critical(adjacent(rows, "location", "plates")),
            "exact_time_floor": critical(adjacent(rows, "location", "floor_width")),
            "source_critical_resolution": source[run],
        }
    return swaps


if __name__ == "__main__":
    folder, out = map(Path, sys.argv[1:])
    expected = predictions(folder)
    ABS_TOL.update(
        {
            "iso": 1e-5,
            "floor_se": 1e-7,
            "floor_fwhm": 1e-6,
            "floor_width": 1e-6,
            "power_width": 1e-6,
            "global_width": 1e-6,
            "plates": 1e-6,
        }
    )
    compare(out / "width-checks.csv", expected, "run_id", "analyte_id")
    swaps = substitutions(folder, expected)
    ABS_TOL.update(dict.fromkeys(next(iter(swaps.values())), 5e-5))
    compare(out / "width-swaps.csv", swaps, "run_id")
    compare(out / "uv-checks.csv", signals(folder), "run_id", "feature_id")
