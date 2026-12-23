"""Rescore unassigned neighbors, early UV widths and cycle times.

Usage: python verify_neighbors.py DATA_DIR OUTPUT_DIR
"""

import math
import sys
from collections import defaultdict
from datetime import datetime
from pathlib import Path

import numpy as np
from scipy.signal import peak_widths

from verify import methods, number, read_rows
from verify_widths import adjacent, compare, critical, indexed, objective, observations

SCALES = (0.8, 1, 1.25)


def neighbor(targets, others):
    """Find the nearest feature on each side of every target in turn."""
    closest = (math.nan, "")
    if any(row["status"] != "observed" for row in targets):
        return closest
    everything = [
        (row["location"], row["fwhm_min"], row["feature_id"], True)
        for row in targets
    ] + [(*row, False) for row in others]
    for time, width, name, named in everything:
        if not named:
            continue
        for side in (-1, 1):
            beside = [x for x in everything if side * (x[0] - time) > 0]
            if not beside:
                continue
            other = min(beside, key=lambda x: abs(x[0] - time))
            if other[3]:
                continue
            # Gaussian resolution with both FWHMs converted to baseline width.
            baseline = 4 * (width + other[1]) / math.sqrt(8 * math.log(2))
            value = 2 * abs(other[0] - time) / baseline
            if not value >= closest[0]:
                pair = (other[2], name) if side < 0 else (name, other[2])
                closest = (value, "|".join(pair))
    return closest


def decide(status, resolution):
    # Detection and target separation come first, then neighbors, then runtime.
    if status in ("pass", "fail_runtime_exceeded") and resolution < 1.5:
        return "fail_unassigned_neighbor"
    return status


def review(data, gradients, unnamed):
    targets = observations(data, gradients)
    rows, scaled = {}, {}
    for run, method in gradients.items():
        panel = [target[run] for target in targets.values()]
        runtime = method.time[-1]
        for row in panel:
            row["location"] = number(row["location"])
        observed = adjacent(panel, "location", "fwhm_min")
        status = objective(panel, observed, runtime)["status"]
        for scale in SCALES:
            others = [(t, w * scale, name) for t, w, name in unnamed[run]]
            value, pair = neighbor(panel, others)
            scaled[run, f"{scale:g}"] = {
                "unassigned_resolution": value,
                "neighbor_status": decide(status, value),
            }
            if scale == 1:
                rows[(run,)] = {
                    "method_id": method.method_id,
                    "split": method.split,
                    "gradient_min": runtime,
                    "source_critical_resolution": panel[0][
                        "source_critical_resolution"
                    ],
                    "n_unassigned": len(others),
                    "critical_resolution": critical(observed),
                    "unassigned_resolution": value,
                    "unassigned_pair": pair,
                    "named_status": status,
                    "neighbor_status": decide(status, value),
                }
    return rows, scaled


def check_signals(data, features):
    """Remeasure each feature that lies inside the packaged early signals."""
    signals = defaultdict(list)
    for row in read_rows(data / "early-uv.csv"):
        signals[row["run_id"]].append((float(row["time_min"]), float(row["uv"])))
    checked = 0
    for (run, name), row in features.items():
        if run not in signals:
            continue
        time, uv = np.array(signals[run]).T
        start, end = float(row["start_min"]), float(row["end_min"])
        if start < time[0] or end > time[-1]:
            continue
        keep = (time > start - 1e-6) & (time < end + 1e-6)
        x, y = time[keep], uv[keep]
        net = y - np.polyval(np.polyfit(x[[0, -1]], y[[0, -1]], 1), x)
        apex = int(np.argmax(net))
        # Fix the bases at the window ends so prominence equals net height.
        base = (np.array([net[apex]]), np.array([0]), np.array([len(x) - 1]))
        _, _, left, right = peak_widths(net, [apex], 0.5, prominence_data=base)
        edges = np.interp([left[0], right[0]], np.arange(len(x)), x)
        for field, value in (
            ("uv_apex_min", x[apex]),
            ("uv_height", net[apex]),
            ("uv_fwhm_min", edges[1] - edges[0]),
        ):
            if not math.isclose(float(row[field]), value, rel_tol=1e-6):
                raise AssertionError(f"{run} {name} {field}: {row[field]} != {value}")
        checked += 1
    print(f"Remeasured {checked} features in {len(signals)} early signals.")


def cycles(data, gradients):
    rows = read_rows(data / "run-times.csv")
    if [row["run_id"] for row in rows] != list(gradients):
        raise AssertionError("run times do not match the injections")
    started = {
        int(row["run_id"].split("_")[1]): datetime.fromisoformat(row["started"])
        for row in rows
    }
    result = {}
    for i, start in started.items():
        if i + 1 in started:
            run = f"Experiment_{i}"
            gradient = gradients[run].time[-1]
            cycle = (started[i + 1] - start).total_seconds() / 60
            result[(run,)] = {
                "gradient_min": gradient,
                "cycle_min": cycle,
                "extra_min": cycle - gradient,
            }
    return result


def main(data, output):
    gradients = methods(read_rows(data / "methods.csv"))
    features = indexed(data / "features.csv", "run_id", "feature_id")
    # Every usable assignment must point at a feature with the same name and time.
    for row in read_rows(data / "peaks.csv"):
        if row["status"] == "observed":
            feature = features[row["run_id"], row["feature_id"]]
            start, end = float(feature["start_min"]), float(feature["end_min"])
            if (
                feature["annotation"] != row["analyte_id"]
                or not start < float(row["location"]) < end
            ):
                raise AssertionError(f"{row['run_id']}: assignment does not match")
    unnamed = defaultdict(list)
    for (run, name), row in features.items():
        if not row["annotation"]:
            unnamed[run].append(
                (float(row["uv_apex_min"]), float(row["uv_fwhm_min"]), name)
            )
    check_signals(data, features)
    rows, scaled = review(data, gradients, unnamed)
    compare(output / "neighbor-review.csv", rows, "run_id")
    compare(output / "neighbor-widths.csv", scaled, "run_id", "width_scale")
    compare(output / "cycle-times.csv", cycles(data, gradients), "run_id")
    # The guide must apply the same target-only rule as the first comparison.
    decisions = indexed(output / "decisions.csv", "run_id")
    if any(decisions[key]["status"] != x["named_status"] for key, x in rows.items()):
        raise AssertionError("target-only decisions disagree between guides")


if __name__ == "__main__":
    if len(sys.argv) != 3:
        raise SystemExit("usage: verify_neighbors.py DATA_DIR OUTPUT_DIR")
    main(Path(sys.argv[1]), Path(sys.argv[2]))
