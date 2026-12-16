"""Fit the Neue–Kuss control on the same clock and loss as the R comparison."""

import csv
import math
import sys
from pathlib import Path

import numpy as np

from verify import methods, number, read_rows
from verify_floor import fit_floor
from verify_models import DWELL, fit_law, predict, width
from verify_timing import inlet
from verify_widths import observations


def neue_kuss(phi, theta):
    """Reciprocal retention factor. Use the parameter order of MoSeS 1.0.0."""
    a, b, c = theta
    d = 1 + c * phi
    return np.exp(-a + b * phi / d) / d**2


def benchmark(folder):
    profiles = {
        k: inlet(v, DWELL)
        for k, v in methods(read_rows(folder / "methods.csv")).items()
    }
    for name, rows in observations(folder, profiles).items():
        visible = [
            k
            for k, row in rows.items()
            if row["split"] == "train" and row["status"] == "observed"
        ]
        train = [(profiles[k], number(rows[k]["location"])) for k in visible]
        # The bounds come from the published MoSeS retention model.
        bounds = ([2, 5, 0.5], [20, 250, 10])
        fits = [
            fit_law(train, neue_kuss, [5, 15, c], bounds, minutes=True)
            for c in (0.5, 2, 5)
        ]
        fit = min(fits, key=lambda r: r.cost)
        if np.linalg.cond(fit.jac) > 1e8:
            raise AssertionError(f"{name}: ill-conditioned Neue–Kuss fit")
        print(name, fit.x, "training RMSE (s)", 60 * np.sqrt(np.mean(fit.fun**2)))

        def features(m, theta=fit.x):
            time = predict(m, theta, neue_kuss)
            if not math.isfinite(time):
                return time, math.nan
            return time, width(m, time, theta, neue_kuss)

        nominal = np.array([features(m)[1] for m, _ in train])
        measured = np.array([rows[k]["fwhm_min"] for k in visible])
        multiplier = np.exp(np.mean(np.log(measured / nominal)))
        _, estimate = fit_floor(nominal, measured)
        for run, method in profiles.items():
            if method.split == "train":
                continue
            t, scale = features(method)
            plate = scale * multiplier
            for model, w in [("plates", plate), ("floor", estimate(plate)[0])]:
                if not math.isfinite(t):
                    result = ("", "", "not_eluted")
                elif 0 < w < math.inf:
                    result = (t, w, "eluted")
                else:
                    raise ValueError(f"{name}: invalid width for {run}")
                yield [f"neue-kuss-{model}", run, name, *result]


if __name__ == "__main__":
    data, output = map(Path, sys.argv[1:])
    predictions = list(benchmark(data))
    with output.open("w", newline="") as stream:
        writer = csv.writer(stream, lineterminator="\n")
        writer.writerow(
            [
                "candidate_id",
                "run_id",
                "analyte_id",
                "predicted_time",
                "predicted_fwhm",
                "prediction_status",
            ]
        )
        writer.writerows(predictions)
