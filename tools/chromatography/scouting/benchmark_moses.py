"""Optional unmodified MoSeS 1.0.0 refit. See README.md for the pinned revision."""

import csv
import math
import sys
from collections import Counter
from pathlib import Path
from unittest.mock import patch

import numpy as np
import scipy.optimize
import torch
from moses import __version__
from moses.datatypes import LCGradient
from moses.simulator import Simulator
from verify import methods, number, read_rows
from verify_widths import observations


def run(data, output, model, step):
    if __version__ != "1.0.0" or step not in (0.01, 0.002):
        raise ValueError("expected MoSeS 1.0.0 and an interval of 0.01 or 0.002 min")
    profiles = methods(read_rows(data / "methods.csv"))
    targets = observations(data, profiles)
    gradients = {
        run: LCGradient(
            name=m.method_id,
            time_steps=m.time.tolist(),
            proportions_b=m.fraction.tolist(),
            flow_rate=[0.4] * len(m.time),
            eluents=("A", "B"),
            total_run_time=float(m.time[-1]),
            equilibration_time=1.0,
        )
        for run, m in profiles.items()
    }
    training = []
    for key, m in profiles.items():
        if m.split != "train":
            continue
        # Only observed assignments have a location and FWHM. Upstream
        # ignores NaN. Area sets amplitudes only and never enters the fits.
        rows = [target[key] for target in targets.values()]
        training.append(
            {
                "gradient": gradients[key],
                "retention_times": [number(row["location"]) for row in rows],
                "fwhms": [row["fwhm_min"] for row in rows],
                "peak_areas": [1.0] * len(rows),
            }
        )
    if sum(np.isfinite(r["retention_times"]).sum() for r in training) != 187:
        raise ValueError("expected 187 training peaks")

    # Record solver exit flags, including restarts the simulator may discard.
    # Return each result untouched. Upstream selects by objective value.
    minimize = scipy.optimize.minimize
    exits = Counter()

    def logged(*args, **kwargs):
        result = minimize(*args, **kwargs)
        exits[str(result.message)] += 1
        if exits.total() % 29 == 0:
            print(f"{exits.total()} optimizer calls", flush=True)
        return result

    np.random.seed(271)
    torch.manual_seed(271)
    torch.set_num_threads(1)
    with patch.object(scipy.optimize, "minimize", logged):
        simulator, compounds = Simulator.from_data(
            retention_model=model,
            column_length=0.1,
            simulation_interval=step,
            runs=training,
        )
    print(exits, simulator.parameters)
    name = f"moses-{model}-{step:g}"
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
        for key, m in profiles.items():
            if m.split == "train":
                continue
            simulator.gradient = gradients[key]
            for target, params in zip(targets, compounds, strict=True):
                t, sigma, _ = simulator.calculate_peak(**params)
                if float(t) == math.inf:
                    values = ("", "", "not_eluted")
                elif 0 < float(t) <= m.time[-1] and 0 < float(sigma) < math.inf:
                    values = (
                        float(t),
                        math.sqrt(8 * math.log(2)) * float(sigma),
                        "eluted",
                    )
                elif 0 < float(t) <= m.time[-1]:
                    values = (float(t), "", "invalid_width")
                else:
                    values = ("", "", "invalid_time")
                writer.writerow([name, key, target, *values])


if __name__ == "__main__":
    folder, destination, law, interval = sys.argv[1:]
    run(Path(folder), Path(destination), law, float(interval))
