"""Refit the fixed-clock comparator and rescore all external LC predictions."""

import math
import sys
from collections import defaultdict
from pathlib import Path
from statistics import mean

from benchmark_nk import benchmark
from verify import methods, number, read_rows
from verify_transfer import panel
from verify_widths import ABS_TOL, compare, indexed, observations


def external(data, profiles):
    # Only the six original PyTorch refits are frozen in CI. Repeat the
    # fixed-clock calculation without using the saved coefficients or scores.
    expected = {
        (case, run, name): {
            "predicted_time": number(str(t)),
            "predicted_fwhm": number(str(w)),
            "prediction_status": status,
        }
        for case, run, name, t, w, status in benchmark(data)
    }
    steps = {
        f"moses-{model}-{step:g}": step
        for model in ("linear", "quadratic", "neue-kuss")
        for step in (0.01, 0.002)
    }
    path = data / "comparators.csv"
    rows = indexed(path, "candidate_id", "run_id", "analyte_id")
    for key, row in rows.items():
        case, run, _ = key
        if case not in steps:
            continue
        status = row["prediction_status"]
        time, width = number(row["predicted_time"]), number(row["predicted_fwhm"])
        valid_time = 0 < time <= profiles[run].time[-1]
        low = 3 * steps[case] * math.sqrt(8 * math.log(2))
        if status == "eluted":
            valid = valid_time and low * (1 - 1e-6) <= width < math.inf
        elif status == "invalid_width":
            valid = valid_time and math.isnan(width)
        else:
            valid = (
                status in ("not_eluted", "invalid_time")
                and math.isnan(time)
                and math.isnan(width)
            )
        if not valid:
            raise AssertionError(f"inconsistent simulator prediction: {key}")
        expected[key] = {
            "predicted_time": time,
            "predicted_fwhm": width,
            "prediction_status": status,
        }
    compare(path, expected, "candidate_id", "run_id", "analyte_id")
    return expected, [*steps, "neue-kuss-plates", "neue-kuss-floor"]


def scores(rows):
    common = [r for r in rows if r["common"]]
    return {
        "observed": len(rows),
        "predicted": sum(r["prediction_status"] == "eluted" for r in rows),
        "time_s": mean(r["time_error"] for r in rows),
        "width_s": mean(r["width_error"] for r in rows),
        "matched": len(common),
        "matched_time_s": mean(r["time_error"] for r in common),
        "matched_width_s": mean(r["width_error"] for r in common),
    }


def main(data, out):
    profiles = methods(read_rows(data / "methods.csv"))
    targets = observations(data, profiles)
    models, cases = external(data, profiles)
    # The R predictions have already been independently refitted and
    # checked by verify_floor.py.
    for (run, name), r in indexed(
        out / "width-checks.csv", "run_id", "analyte_id"
    ).items():
        if profiles[run].split == "train":
            continue
        for case, field in [
            ("measure-plates", "plates"),
            ("measure-floor", "floor_width"),
        ]:
            models[case, run, name] = {
                "predicted_time": number(r["predicted_time"]),
                "predicted_fwhm": number(r[field]),
                "prediction_status": r["prediction_status"],
            }
    cases.extend(["measure-plates", "measure-floor"])
    panels, peaks, groups = {}, {}, defaultdict(list)
    for run, m in profiles.items():
        if m.split == "train":
            continue
        for name, observations_by_run in targets.items():
            obs = observations_by_run[run]
            visible = obs["status"] == "observed"
            common = visible and all(
                models[c, run, name]["prediction_status"] == "eluted" for c in cases
            )
            for case in cases:
                key = case, run, name
                pred = models[key]
                t, w = number(obs["location"]), obs["fwhm_min"]
                peaks[key] = dict(
                    **pred,
                    analyte_id=name,
                    location=t,
                    fwhm_min=w,
                    split=m.split,
                    status=obs["status"],
                    common=common,
                    time_error=60 * abs(t - pred["predicted_time"]),
                    width_error=60 * abs(w - pred["predicted_fwhm"]),
                )
                if visible:
                    groups[case, m.split].append(peaks[key])
        for case in cases:
            values = panel([peaks[case, run, name] for name in targets])
            for side in ("observed", "predicted"):
                del values[side + "_meets_threshold"]
            panels[case, run] = values
    if peaks.keys() != models.keys():
        raise AssertionError("unexpected comparator rows")
    ABS_TOL.update(
        time_error=6e-4,
        width_error=6e-5,
        time_s=6e-4,
        width_s=6e-5,
        matched_time_s=6e-4,
        matched_width_s=6e-5,
    )
    compare(out / "benchmark-peaks.csv", peaks, "candidate_id", "run_id", "analyte_id")
    compare(out / "benchmark-panels.csv", panels, "candidate_id", "run_id")
    compare(
        out / "benchmark-scores.csv",
        {k: scores(v) for k, v in groups.items()},
        "candidate_id",
        "split",
    )


if __name__ == "__main__":
    main(*map(Path, sys.argv[1:]))
