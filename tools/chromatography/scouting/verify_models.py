"""Refit the four fixed-clock comparisons using SciPy on the original split."""

import math
import sys
from pathlib import Path

import numpy as np
from scipy.integrate import quad
from scipy.optimize import brentq, least_squares
from scipy.spatial import ConvexHull
from verify import methods, number, read_rows
from verify_timing import inlet, quadrature
from verify_transfer import panel
from verify_widths import compare, observations

HOLD = 0.5
DWELL = 1.0


def inverse_k(phi, theta):
    a, slope, *curvature = theta
    return np.exp(-a + slope * phi - (curvature[0] if curvature else 0) * phi**2)


def predict(method, theta, law=inverse_k):
    def distance(z):
        phi, weights = quadrature(method, z)
        return weights @ law(phi, theta) - HOLD

    end = method.time[-1] - HOLD
    if distance(end) < 0:
        return math.nan
    return HOLD + brentq(distance, 0, end, xtol=1e-13)


def fit(train, quadratic, minutes):
    p = 3 if quadratic else 2
    bounds = ([-100, 0, -50][:p], [100, 100, 50][:p])
    return fit_law(train, inverse_k, [4, 8, 0][:p], bounds, minutes)


def fit_law(train, law, initial, bounds, minutes):
    # Estimate all parameters jointly. Numerical differentiation provides an
    # independent check on the R sensitivities and the residual scale.
    locations = np.array([y for _, y in train])
    exposures = [quadrature(m, y - HOLD) for m, y in train]

    def log_residual(theta):
        return np.array([math.log(w @ law(phi, theta) / HOLD) for phi, w in exposures])

    def time_residual(theta):
        times = np.array([predict(m, theta, law) for m, _ in train])
        if not np.isfinite(times).all():
            return np.full(len(times), 1e6)
        return locations - times

    options = {
        "bounds": bounds,
        "jac": "3-point",
        # Steep gradients amplify truncation error in time derivatives.
        # Use a smaller relative difference than the SciPy default.
        "diff_step": 1e-6,
        "ftol": 1e-12,
        "xtol": 1e-12,
        "gtol": 1e-12,
    }
    result = least_squares(log_residual, initial, **options)
    if not result.success:
        raise AssertionError(result.message)
    if minutes:
        if not all(math.isfinite(predict(m, result.x, law)) for m, _ in train):
            raise AssertionError("observed peak outside the pilot window")
        result = least_squares(time_residual, result.x, **options)
    if not result.success or result.cost >= 1e6 or result.active_mask.any():
        raise AssertionError("expected an interior fit with all observed crossings")
    return result


def moments(method, time, theta):
    phi, weight = quadrature(method, time - HOLD)
    return np.average([phi, phi**2], axis=1, weights=weight * inverse_k(phi, theta))


def width(method, time, theta, law=inverse_k):
    end = time - HOLD

    def k(z):
        return 1 / law(np.interp(z, method.time, method.fraction), theta)

    area, _ = quad(
        lambda z: (1 + k(z)) ** 2 / k(z) ** 3,
        0,
        end,
        points=method.time[method.time < end],
        epsabs=1e-11,
        epsrel=1e-11,
    )
    return math.sqrt(8 * math.log(2) * HOLD * area) * float(k(end))


def transfer(case, target, rows, profiles, result, fits, peaks):
    theta = result.x
    quadratic = len(theta) == 3
    n = len(result.fun)
    df = n - len(theta)
    sigma = np.linalg.norm(result.fun) / math.sqrt(df)
    cov = sigma**2 * np.linalg.inv(result.jac.T @ result.jac)
    support, scales, ratios = [], [], []
    for run, row in rows.items():
        if row["split"] != "train" or row["status"] != "observed":
            continue
        method = profiles[run]
        support.append(moments(method, number(row["location"]), theta))
        nominal = width(method, predict(method, theta), theta)
        scales.append(nominal)
        ratios.append(math.log(row["fwhm_min"] / nominal))

    offset = math.exp(np.mean(ratios))
    fits[case, target] = {
        "model": case.split("-")[0] + "/1",
        "loss": case.split("-")[1],
        "ln_k0": theta[0],
        "slope": theta[1],
        "curvature": theta[2] if quadratic else "",
        "observed": n,
        "df": df,
        "sigma": sigma,
        "condition_number": np.linalg.cond(result.jac),
        "curvature_se": math.sqrt(cov[2, 2]) if quadratic else "",
        "effective_plates": offset**-2,
    }
    low, high = np.min(support, axis=0)[0], np.max(support, axis=0)[0]
    if quadratic:
        edges = ConvexHull(support).equations
    for run, row in rows.items():
        if row["split"] == "train":
            continue
        method = profiles[run]
        time = predict(method, theta)
        if not math.isfinite(time):
            raise AssertionError(
                f"unexpected missing transfer crossing for {case}, {run}, {target}"
            )
        point = moments(method, time, theta)
        scale = width(method, time, theta)
        hull = rising = None
        if quadratic:
            hull = bool(np.any(edges[:, :2] @ point + edges[:, 2] > 1e-10))
            peak_phi = np.interp(time - HOLD, method.time, method.fraction)
            maximum = max(peak_phi, max(method.fraction[method.time < time - HOLD]))
            rising = bool(2 * theta[2] * maximum > theta[1])
        measured = number(row["location"])
        peaks[case, run, target] = {
            "method_id": method.method_id,
            "split": row["split"],
            "feature_id": row["feature_id"],
            "status": row["status"],
            "location": measured,
            "fwhm_min": row["fwhm_min"],
            "prediction_status": "eluted",
            "predicted_time": time,
            "predicted_fwhm": scale * offset,
            "extrapolated": not low - 1e-12 <= point[0] <= high + 1e-12,
            "width_extrapolated": not min(scales) * (1 - 1e-10)
            <= scale
            <= max(scales) * (1 + 1e-10),
            "outside_hull": hull,
            "increasing_k": rising,
            "residual": measured - time,
        }


def main(data, output):
    profiles = {
        run: inlet(m, DWELL)
        for run, m in methods(read_rows(data / "methods.csv")).items()
    }
    targets = observations(data, profiles)
    train = [run for run, m in profiles.items() if m.split == "train"]
    blocks = {run: f"block-{i // 6 + 1}" for i, run in enumerate(train)}
    folds, fits, peaks, panels = {}, {}, {}, {}
    for law in ("lss", "quadratic"):
        for loss in ("log", "minutes"):
            case = f"{law}-{loss}"
            for target, rows in targets.items():
                for omit in [*sorted(set(blocks.values())), None]:
                    inputs = [
                        (profiles[r], number(rows[r]["location"]))
                        for r in train
                        if blocks[r] != omit and rows[r]["status"] == "observed"
                    ]
                    result = fit(inputs, law == "quadratic", loss == "minutes")
                    if omit is None:
                        transfer(case, target, rows, profiles, result, fits, peaks)
                        continue
                    for run in train:
                        if blocks[run] != omit:
                            continue
                        row = rows[run]
                        time = predict(profiles[run], result.x)
                        y = number(row["location"])
                        folds[case, run, target] = {
                            "fold_id": omit,
                            "model": law + "/1",
                            "loss": loss,
                            "source_id": f"zenodo:22109729/Sample7C/{run}",
                            "method_id": row["method_id"],
                            "method_revision": row["method_revision"],
                            "assignment_revision": row["assignment_revision"],
                            "time_unit": "min",
                            "status": row["status"],
                            "feature_id": row["feature_id"],
                            "location": y,
                            "predicted": time,
                            "residual": y - time,
                            "problem": "",
                            "prediction_status": "eluted"
                            if math.isfinite(time)
                            else "not_eluted",
                        }
            for run, method in profiles.items():
                if method.split != "train":
                    predictions = [
                        dict(analyte_id=t, **peaks[case, run, t]) for t in targets
                    ]
                    panels[case, run] = dict(
                        method_id=method.method_id,
                        split=method.split,
                        **panel(predictions),
                    )
    compare(output / "model-fits.csv", fits, "candidate_id", "analyte_id")
    compare(output / "model-folds.csv", folds, "candidate_id", "run_id", "analyte_id")
    compare(
        output / "model-transfer.csv", peaks, "candidate_id", "run_id", "analyte_id"
    )
    compare(output / "model-panels.csv", panels, "candidate_id", "run_id")


if __name__ == "__main__":
    if len(sys.argv) != 3:
        raise SystemExit("usage: verify_models.py DATA_DIR OUTPUT_DIR")
    main(Path(sys.argv[1]), Path(sys.argv[2]))
