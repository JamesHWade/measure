"""Verify the measured LC width, panel and adjacent-pair reports with SciPy.

Usage: python verify_widths.py DATA_DIR OUTPUT_DIR
"""

import itertools
import math
import sys
from collections import defaultdict
from pathlib import Path

import numpy as np
from scipy.integrate import quad
from verify import T0, boolean, fit, methods, number, predict, read_rows

# Fit differences matter most for small gaps divided by narrow widths.
ABS_TOL = {
    "predicted_time": 1e-5,
    "predicted": 1e-5,
    "ln_k0": 1e-5,
    "slope": 1e-5,
    "residual": 1e-5,
    "mae": 1e-5,
    "rt_1": 1e-5,
    "rt_2": 1e-5,
    "predicted_fwhm": 1e-6,
    "fwhm_std_error": 1e-7,
    "width_1": 1e-6,
    "width_2": 1e-6,
    "resolution": 5e-5,
    "predicted_critical_resolution": 5e-5,
    "predicted_time_observed_width": 5e-5,
    "predicted_time_median_width": 5e-5,
    "observed_time_predicted_width": 5e-5,
}


def indexed(path, *fields):
    rows = read_rows(path)
    result = {tuple(row[name] for name in fields): row for row in rows}
    if len(rows) != len(result):
        raise AssertionError(f"{path.name}: duplicate {fields}")
    return result


def observations(folder, gradients):
    keys = ("run_id", "analyte_id", "feature_id")
    peaks = indexed(folder / "peaks.csv", *keys)
    widths = indexed(folder / "widths.csv", *keys)
    if peaks.keys() != widths.keys() or len(peaks) != 350:
        raise AssertionError("expected 350 matching peak and width records")
    targets = defaultdict(dict)
    for (run, target, feature), peak in peaks.items():
        if run in targets[target]:
            raise AssertionError(f"{run} has duplicate observations for {target}")
        raw = widths[run, target, feature]
        reported, width = number(raw["reported_fwhm"]), number(raw["fwhm_min"])
        if peak["status"] == "observed":
            if not (0 < width < math.inf and width == reported):
                raise AssertionError(f"{run} {target}: invalid observed FWHM")
        elif not math.isnan(width):
            raise AssertionError(f"{run} {target}: used an unassigned width")
        targets[target][run] = {
            "run_id": run,
            "analyte_id": target,
            "feature_id": feature,
            "status": peak["status"],
            "split": gradients[run].split,
            "method_id": gradients[run].method_id,
            "method_revision": "zenodo-v1",
            "assignment_revision": "named-window-v1",
            "fit_revision": "first-30",
            "width_revision": "first-30-fwhm",
            "width_model": "constant-plates/1",
            "location": peak["location"],
            "reported_fwhm": reported,
            "fwhm_min": width,
            "source_resolution": number(raw["source_resolution"]),
            "source_critical_resolution": number(raw["source_critical_resolution"]),
        }
    if len(targets) != 7 or any(
        rows.keys() != gradients.keys() for rows in targets.values()
    ):
        raise AssertionError("expected the same seven targets in each injection")
    return targets


def nominal_width(method, model, time):
    # Integrate directly, splitting the quadrature at internal gradient knots.
    end = time - model["hold_up_time"]

    def k(t):
        phi = np.interp(t, method.time, method.fraction)
        return math.exp(model["ln_k0"] - model["slope"] * phi)

    def integrand(t):
        factor = k(t)
        return (1 + factor) ** 2 / factor**3

    knots = [t for t in method.time if 0 < t < end]
    area = quad(integrand, 0, end, points=knots, epsabs=1e-11, epsrel=1e-11)[0]
    return math.sqrt(8 * math.log(2) * model["hold_up_time"] * area) * k(end)


def fit_widths(rows, gradients, hold_up_time=T0):
    model = fit(list(rows.values()), gradients, hold_up_time)
    scales, widths = [], []
    for run, row in rows.items():
        row["location"] = number(row["location"])
        pred = predict(gradients[run], model)
        time = pred["predicted"]
        if not math.isfinite(time):
            raise AssertionError(
                f"{run}: expected an in-window prediction on this fixture"
            )
        scale = nominal_width(gradients[run], model, time)
        row.update(
            predicted_time=time,
            prediction_status=pred["prediction_status"],
            extrapolated=pred["extrapolated"],
            scale=scale,
        )
        if row["split"] == "train" and row["status"] == "observed":
            widths.append(row["fwhm_min"])
            scales.append(scale)
    ratios = np.log(np.array(widths) / np.array(scales))
    multiplier = math.exp(np.mean(ratios))
    relative_error = np.std(ratios, ddof=1) / math.sqrt(len(ratios))
    low, high = min(scales), max(scales)
    median = float(np.median(widths))
    for row in rows.values():
        scale = row.pop("scale")
        width = multiplier * scale
        row.update(
            predicted_fwhm=width,
            fwhm_std_error=width * relative_error,
            effective_plates=1 / multiplier**2,
            width_extrapolated=not (low * (1 - 1e-10) <= scale <= high * (1 + 1e-10)),
            median_fwhm=median,
        )
    return model


def adjacent(rows, time, width):
    if any(not math.isfinite(x[time]) or not math.isfinite(x[width]) for x in rows):
        return {}
    ordered = sorted(rows, key=lambda x: (x[time], x["analyte_id"]))
    pairs = {}
    for a, b in itertools.pairwise(ordered):
        pairs[a["analyte_id"], b["analyte_id"]] = {
            "rt_1": a[time],
            "rt_2": b[time],
            "width_1": a[width],
            "width_2": b[width],
            "resolution": math.sqrt(2 * math.log(2))
            * (b[time] - a[time])
            / (a[width] + b[width]),
        }
    return pairs


def critical(pairs):
    return min((x["resolution"] for x in pairs.values()), default=math.nan)


def objective(rows, observed, runtime):
    detected = sum(row["status"] == "observed" for row in rows)
    unresolved = sum(row["status"] == "unresolved" for row in rows)
    resolution = critical(observed)
    # A shared peak penalizes detection, and an incomplete panel earns
    # neither separation nor runtime credit. Only this UV fixture is scored.
    detection = detected / 7 * (0.9 if unresolved else 1)
    separation = min(1, resolution / 1.5) if observed else 0
    speed = max(0, 1 - runtime / 15) if resolution >= 1.5 else 0
    if unresolved:
        status = "fail_unresolved_peaks"
    elif detected < 7:
        status = "fail_incomplete_detection"
    elif resolution < 1.5:
        status = "fail_insufficient_resolution"
    elif runtime > 12:
        status = "fail_runtime_exceeded"
    else:
        status = "pass"
    return {
        "n_detected": detected,
        "n_unresolved": unresolved,
        "n_resolved_pairs": sum(x["resolution"] >= 1.5 for x in observed.values()),
        "tier_1_detection": detection,
        "tier_2_separation": separation,
        "tier_3_runtime": speed,
        "tier_score": detection + separation + speed,
        "acceptance_pass": status == "pass",
        "status": status,
    }


def panels(gradients, targets):
    results, pairs, decisions = {}, {}, {}
    for run, method in gradients.items():
        rows = [target[run] for target in targets.values()]
        observed = adjacent(rows, "location", "fwhm_min")
        predicted = adjacent(rows, "predicted_time", "predicted_fwhm")
        for evidence, values in (("observed", observed), ("predicted", predicted)):
            for (left, right), pair in values.items():
                pairs[run, evidence, left, right] = pair
        source = {x["source_critical_resolution"] for x in rows}
        if len(source) != 1:
            raise AssertionError(f"{run}: conflicting source resolutions")
        results[(run,)] = {
            "split": method.split,
            "method_id": method.method_id,
            "source_critical_resolution": source.pop(),
            "observed_critical_resolution": critical(observed),
            "predicted_critical_resolution": critical(predicted),
            "observed_meets_threshold": critical(observed) >= 1.5 if observed else None,
            "predicted_meets_threshold": critical(predicted) >= 1.5,
            "runtime_min": method.time[-1],
            "solvent_ml": 0.4 * method.time[-1],
            "observed_time_predicted_width": critical(
                adjacent(rows, "location", "predicted_fwhm")
            ),
            "predicted_time_observed_width": critical(
                adjacent(rows, "predicted_time", "fwhm_min")
            ),
            "predicted_time_median_width": critical(
                adjacent(rows, "predicted_time", "median_fwhm")
            )
            if observed
            else math.nan,
        }
        decisions[(run,)] = {
            **objective(rows, observed, method.time[-1]),
            "source_id": f"zenodo:22109729/Sample7C/{run}",
            "method_id": method.method_id,
            "split": method.split,
            "method_revision": "zenodo-v1",
            "assignment_revision": "named-window-v1",
            "objective_revision": "seven-target-uv-v1",
            "width_convention": "fwhm",
            "min_resolution": 1.5,
            "max_runtime_min": 12,
            "runtime_reference_min": 15,
            "gradient_runtime": method.time[-1],
            "total_solvent_volume": 0.4 * method.time[-1],
            "method_feasible": None,
            "warnings": "" if observed else "resolution_withheld_require_complete",
            "n_pairs": len(observed),
            "critical_resolution": critical(observed),
        }
    return results, pairs, decisions


def compare(path, expected, *keys):
    actual = indexed(path, *keys)
    if actual.keys() != expected.keys():
        raise AssertionError(f"{path.name}: missing or unexpected records")
    errors = defaultdict(float)
    for key, row in expected.items():
        for field, want in row.items():
            got = actual[key][field]
            if isinstance(want, str):
                ok = got == want
            elif want is None or isinstance(want, bool):
                ok = boolean(got) is want
            elif math.isnan(want):
                ok = math.isnan(number(got))
            else:
                tolerance = ABS_TOL.get(field, 1e-10)
                ok = math.isclose(number(got), want, rel_tol=2e-6, abs_tol=tolerance)
                errors[field] = max(errors[field], abs(number(got) - want))
            if not ok:
                raise AssertionError(f"{key} {field}: expected {want}, got {got!r}")
    differences = ", ".join(
        f"{key} {value:.3g}" for key, value in errors.items() if value > 1e-10
    )
    print(f"Verified {len(actual)} rows in {path.name}.")
    if differences:
        print(f"Max absolute differences above 1e-10: {differences}")


def main(data, output):
    gradients = methods(read_rows(data / "methods.csv"))
    targets = observations(data, gradients)
    for rows in targets.values():
        fit_widths(rows, gradients)
    widths = {
        (run, target): row
        for target, rows in targets.items()
        for run, row in rows.items()
    }
    results, pairs, decisions = panels(gradients, targets)
    compare(output / "width-report.csv", widths, "run_id", "analyte_id")
    compare(output / "panel-report.csv", results, "run_id")
    compare(output / "decisions.csv", decisions, "run_id")
    compare(output / "pairs.csv", pairs, "run_id", "evidence", "analyte_1", "analyte_2")


if __name__ == "__main__":
    if len(sys.argv) != 3:
        raise SystemExit("usage: verify_widths.py DATA_DIR OUTPUT_DIR")
    main(Path(sys.argv[1]), Path(sys.argv[2]))
