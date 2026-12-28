"""Compare four R representations to one independent measure-methods calculation."""

import json
import math
import sys
from pathlib import Path

from measure_methods import constant_solvent_use, program_solvent_use

# Canonical inputs in minutes and mL/min, independent of the captured R results.
PHASES = {
    "pre_flush": (
        0.75,
        constant_solvent_use(0.75, 0.80, {"A": 0.50, "B": 0.25, "C": 0.25}),
    ),
    "analysis": (
        9,
        program_solvent_use(
            [0, 1.5, 4, 6.5, 9],
            [0.42, 0.95, 0.55, 1.10, 0.38],
            [
                {"A": 0.72, "B": 0.18, "C": 0.10},
                {"A": 0.25, "B": 0.60, "C": 0.15},
                {"A": 0.65, "B": 0.20, "C": 0.15},
                {"A": 0.15, "B": 0.70, "C": 0.15},
                {"A": 0.55, "B": 0.30, "C": 0.15},
            ],
        ),
    ),
    "post_flush": (
        1.25,
        constant_solvent_use(1.25, 0.30, {"A": 0.20, "B": 0.30, "C": 0.50}),
    ),
    "equilibration": (
        0.50,
        constant_solvent_use(0.50, 0.65, {"A": 0.60, "B": 0.10, "C": 0.30}),
    ),
}


def expected(time, volume):
    t = 60 if time == "s" else 1
    v = 1000 if volume == "uL" else 1
    rows = [
        {
            "phase": phase,
            "solvent": solvent,
            "volume": amounts[solvent] * v,
            "volume_unit": volume,
            "duration": duration * t,
            "time_unit": time,
        }
        for phase, (duration, amounts) in PHASES.items()
        for solvent in "ABC"
    ]
    totals = {
        key: math.fsum(values[key] for _, values in PHASES.values()) * v
        for key in "ABC"
    }
    resources = {
        "analytical_runtime": 9 * t,
        "overhead_time": 2.5 * t,
        "total_instrument_time": 11.5 * t,
        "detector_delay": 0.2 * t,
        "total_solvent_volume": math.fsum(totals.values()),
        "max_gradient_slope": (0.72 - 0.25) / (1.5 * t),
        "is_isocratic": False,
        "time_unit": time,
        "flow_unit": f"{volume}/min",
        "volume_unit": volume,
    }
    return {"phases": rows, "totals": totals, "resources": [resources]}


def compare(got, want, path="capture"):
    if isinstance(want, dict):
        if isinstance(got, dict) and got.keys() == want.keys():
            for key in want:
                compare(got[key], want[key], f"{path}.{key}")
            return
    elif isinstance(want, list):
        if isinstance(got, list) and len(got) == len(want):
            for index, item in enumerate(want):
                compare(got[index], item, f"{path}[{index}]")
            return
    elif type(want) in (int, float):
        if type(got) in (int, float) and math.isclose(
            got, want, rel_tol=2e-12, abs_tol=2e-12
        ):
            return
    elif type(got) is type(want) and got == want:
        return
    raise ValueError(f"{path} expected {want!r}, observed {got!r}")


if __name__ == "__main__":
    observed = json.loads(Path(sys.argv[1]).read_text(encoding="utf-8"))
    compare(
        observed,
        {
            "min_ml": expected("min", "mL"),
            "sec_ml": expected("s", "mL"),
            "min_ul": expected("min", "uL"),
            "sec_ul": expected("s", "uL"),
        },
    )
    print(
        "Verified 48 phase and solvent rows, channel totals and four resource summaries."
    )
