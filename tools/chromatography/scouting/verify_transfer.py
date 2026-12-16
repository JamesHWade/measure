"""Check LC timing, width and separation after training-only scenario selection."""

import sys
from pathlib import Path

from verify import T0, methods, number, read_rows
from verify_timing import candidates, inlet
from verify_widths import adjacent, compare, critical, fit_widths, observations


def scenarios(output):
    # verify_timing.py checks each score and its coverage independently.
    complete = sorted(
        (number(row["mae"]), row["candidate_id"])
        for row in read_rows(output / "timing-grid.csv")
        if row["stage"] == "initial" and row["status"] == "complete"
    )
    if len(complete) < 2 or not complete[0][0] < complete[1][0]:
        raise AssertionError("expected a unique best complete scenario")
    grid = {(h, d): name for name, h, d, stage in candidates() if stage == "initial"}
    hold, dwell = next(k for k, name in grid.items() if name == complete[0][1])
    controls = {
        (T0, 0.0): "Original",
        (T0, dwell): "Delay only",
        (hold, 0.0): "Hold-up only",
        (hold, dwell): "Both",
    }
    for (h, d), label in controls.items():
        yield grid[h, d], h, d, label
    for name, h, d, stage in candidates():
        if stage == "sensitivity":
            yield name, h, d, name


def panel(rows):
    observed = adjacent(rows, "location", "fwhm_min")
    predicted = adjacent(rows, "predicted_time", "predicted_fwhm")

    def closest(pairs):
        return set(min(pairs, key=lambda key: pairs[key]["resolution"]))

    return {
        "observed_critical_resolution": critical(observed),
        "predicted_critical_resolution": critical(predicted),
        "observed_meets_threshold": critical(observed) >= 1.5 if observed else None,
        "predicted_meets_threshold": critical(predicted) >= 1.5 if predicted else None,
        "same_pair": closest(observed) == closest(predicted)
        if observed and predicted
        else None,
        # adjacent() inserts the ordered pairs in elution order.
        "same_order": list(observed) == list(predicted)
        if observed and predicted
        else None,
    }


def main(data, output):
    gradients = methods(read_rows(data / "methods.csv"))
    peaks, panels = {}, {}
    for case, hold, dwell, label in scenarios(output):
        profiles = {run: inlet(method, dwell) for run, method in gradients.items()}
        targets = observations(data, profiles)
        for target, rows in targets.items():
            # An unobserved training peak contributes to neither fit. Its
            # modeled crossing may be outside the window at this delay.
            usable = {
                run: x
                for run, x in rows.items()
                if x["split"] != "train" or x["status"] == "observed"
            }
            model = fit_widths(usable, profiles, hold)
            for run, row in rows.items():
                if row["split"] == "train":
                    continue
                peaks[case, run, target] = {
                    **{
                        key: row[key]
                        for key in (
                            "method_id",
                            "method_revision",
                            "assignment_revision",
                            "split",
                            "feature_id",
                            "status",
                            "location",
                            "fwhm_min",
                            "prediction_status",
                            "predicted_time",
                            "predicted_fwhm",
                            "extrapolated",
                            "width_extrapolated",
                        )
                    },
                    "hold_up_time": hold,
                    "dwell_time": dwell,
                    "fit_revision": case,
                    "scenario": label,
                    "source_id": f"zenodo:22109729/Sample7C/{run}",
                    "time_unit": "min",
                    "ln_k0": model["ln_k0"],
                    "slope": model["slope"],
                    "residual": row["location"] - row["predicted_time"],
                }
        for run, method in profiles.items():
            if method.split != "train":
                panels[case, run] = {
                    "split": method.split,
                    "method_id": method.method_id,
                    "scenario": label,
                    "hold_up_time": hold,
                    "dwell_time": dwell,
                    **panel([rows[run] for rows in targets.values()]),
                }
    compare(
        output / "timing-transfer.csv", peaks, "candidate_id", "run_id", "analyte_id"
    )
    compare(output / "timing-panels.csv", panels, "candidate_id", "run_id")


if __name__ == "__main__":
    if len(sys.argv) != 3:
        raise SystemExit("usage: verify_transfer.py DATA_DIR OUTPUT_DIR")
    main(Path(sys.argv[1]), Path(sys.argv[2]))
