"""Recompute the grouped LC timing comparison from the packaged gradients."""

import math
import sys
from pathlib import Path

import numpy as np
from scipy.optimize import brentq, least_squares

from verify import methods, number, read_rows
from verify_widths import compare, indexed

NODES, WEIGHTS = np.polynomial.legendre.leggauss(32)


def inlet(method, dwell):
    """Shift the program, preserving the original acquisition endpoint."""
    limit = method.time[-1]
    shifted = method.time + dwell
    knots = np.unique(np.r_[0.0, shifted[shifted < limit], limit])
    return method._replace(
        time=knots, fraction=np.interp(knots - dwell, method.time, method.fraction)
    )


def quadrature(method, end):
    # Map Gauss-Legendre nodes into each interval before the crossing.
    time = method.time
    edges = np.append(time[time < end], end)
    half = np.diff(edges)[:, None] / 2
    nodes = edges[:-1, None] + half * (NODES + 1)
    fractions = np.interp(nodes.ravel(), time, method.fraction)
    return fractions, (half * WEIGHTS).ravel()


def fit(exposures, hold):
    # Fit the two parameters together, independently of the R slope scan.
    sizes = [len(weights) for _, weights in exposures]
    offsets = np.cumsum([0] + sizes[:-1])
    phi, weight = map(np.concatenate, zip(*exposures))

    def residual(theta):
        count = np.add.reduceat(weight * np.exp(theta[1] * phi), offsets)
        return np.log(count / hold) - theta[0]

    def solve(slope):
        start = np.mean(residual([0.0, slope]))
        return least_squares(
            residual,
            [start, slope],
            bounds=([-100, 0], [100, 100]),
            jac="3-point",
            xtol=1e-12,
            ftol=1e-12,
            gtol=1e-12,
        )

    result = min(map(solve, [5, 25]), key=lambda x: x.cost)
    if not result.success or not 0.01 < result.x[1] < 99.99:
        raise AssertionError(
            "expected a successful interior fit on these training folds"
        )
    return result.x


def predict(method, model, hold):
    intercept, slope = model
    limit = method.time[-1] - hold

    def distance(z):
        phi, weight = quadrature(method, z)
        return weight @ np.exp(slope * phi - intercept) - hold

    if distance(limit) < 0:
        return math.nan
    return hold + brentq(distance, 0, limit, xtol=1e-12)


def candidates():
    for h in range(40, 66, 5):
        for d in range(0, 151, 25):
            yield f"h{h:02d}-d{d:03d}", h / 100, d / 100, "initial"
    # The initial optimum on this fixture has 1.50 minutes of total delay.
    for h in (40, 45, 55, 60, 65, 70):
        yield f"h{h:02d}-d{150 - h:03d}", h / 100, (150 - h) / 100, "sensitivity"


def main(data, output):
    gradients = methods(read_rows(data / "methods.csv"))
    runs = [run for run, method in gradients.items() if method.split == "train"]
    fold = {run: f"block-{i // 6 + 1}" for i, run in enumerate(runs)}
    peaks = indexed(data / "peaks.csv", "run_id", "analyte_id")
    targets = sorted({target for _, target in peaks})
    if len(runs) != 30 or len(targets) != 7:
        raise AssertionError("expected 30 distinct training programs and seven targets")

    grid, folds = {}, {}
    for case, hold, dwell, stage in candidates():
        profiles = {run: inlet(gradients[run], dwell) for run in runs}
        errors = []
        for target in targets:
            train = {
                run: quadrature(
                    profiles[run], number(peaks[run, target]["location"]) - hold
                )
                for run in runs
                if peaks[run, target]["status"] == "observed"
            }
            for block in sorted(set(fold.values())):
                model = fit([x for run, x in train.items() if fold[run] != block], hold)
                for run in runs:
                    if fold[run] != block:
                        continue
                    peak = peaks[run, target]
                    location = number(peak["location"])
                    time = predict(profiles[run], model, hold)
                    if run in train:
                        errors.append(abs(location - time))
                    folds[case, run, target] = {
                        "fold_id": block,
                        "method_id": gradients[run].method_id,
                        "method_revision": "zenodo-v1",
                        "source_id": f"zenodo:22109729/Sample7C/{run}",
                        "assignment_revision": "named-window-v1",
                        "time_unit": "min",
                        "feature_id": peak["feature_id"],
                        "status": peak["status"],
                        "location": location,
                        "predicted": time,
                        "prediction_status": "eluted"
                        if math.isfinite(time)
                        else "not_eluted",
                        "residual": location - time,
                        "problem": "",
                    }
        grid[case,] = {
            "stage": stage,
            "hold_up_time": hold,
            "dwell_time": dwell,
            "detector_delay": 0,
            "observed": len(errors),
            "compared": int(np.isfinite(errors).sum()),
            "mae": float(np.mean(errors)),
            "status": "complete" if np.isfinite(errors).all() else "incomplete",
        }
    ranking = sorted(
        (row["mae"], case)
        for (case,), row in grid.items()
        if row["stage"] == "initial" and row["status"] == "complete"
    )
    if ranking[0][1] != "h50-d100" or ranking[0][0] >= ranking[1][0]:
        raise AssertionError("unexpected initial selection")
    compare(output / "timing-grid.csv", grid, "candidate_id")
    compare(output / "timing-folds.csv", folds, "candidate_id", "run_id", "analyte_id")


if __name__ == "__main__":
    if len(sys.argv) != 3:
        raise SystemExit("usage: verify_timing.py DATA_DIR OUTPUT_DIR")
    main(Path(sys.argv[1]), Path(sys.argv[2]))
