"""Extract every integrated feature, four early UV signals and start times."""

import csv
import hashlib
import io
import re
import sys
import zipfile
from datetime import datetime
from pathlib import Path

import numpy as np

from extract import ROOT, SHA256, TARGETS, write
from extract_uv import detector_trace

# Terpyridine elutes progressively later in the four signals shown in the guide.
TRACES = ("Experiment_117", "Experiment_128", "Experiment_134", "Experiment_196")


def half_width(x, y):
    """Interpolate the half-height crossings nearest the apex on each side."""
    apex = int(np.argmax(y))
    half = y[apex] / 2
    left = next((i for i in range(apex, -1, -1) if y[i] < half), None)
    right = next((i for i in range(apex, len(y)) if y[i] < half), None)
    if y[apex] <= 0 or left is None or right is None:
        return None
    first = np.interp(half, y[[left, left + 1]], x[[left, left + 1]])
    last = np.interp(half, y[[right, right - 1]], x[[right, right - 1]])
    return last - first


def features(run, table, time, uv):
    for i, row in enumerate(table, 1):
        start, end = float(row["Start Time"]), float(row["End Time"])
        # Sample times such as 0.9200000000000002 belong to a bound of 0.92.
        inside = (time >= start - 1e-9) & (time <= end + 1e-9)
        x, y = time[inside], uv[inside]
        if len(x) < 3:
            raise ValueError(f"{run}: too few samples in an integration window")
        # Measure above the line joining the first and last samples.
        net = y - np.interp(x, x[[0, -1]], y[[0, -1]])
        apex = int(np.argmax(net))
        name = next((t for t in TARGETS if row["Annotation"].startswith(t + " (")), "")
        if bool(name) != bool(row["Annotation"]):
            raise ValueError(f"{run}: unexpected annotation")
        width = half_width(x, net)
        yield (
            run,
            f"peak-{i}",
            name,
            float(row["Peak Time"]),
            start,
            end,
            float(row["Area"]),
            f"{x[apex]:.12g}",
            f"{net[apex]:.9g}",
            None if width is None else f"{width:.9g}",
        )


def extract_features(archive, output):
    with archive.open("rb") as stream:
        if hashlib.file_digest(stream, "sha256").hexdigest() != SHA256:
            raise ValueError("expected MoSeS v1 results.zip (Zenodo 22109729)")
    with (output / "methods.csv").open(newline="", encoding="utf-8") as stream:
        runs = list(dict.fromkeys(r["run_id"] for r in csv.DictReader(stream)))
    rows, traces, times = [], [], []
    with zipfile.ZipFile(archive) as source:
        for run in runs:
            base = f"{ROOT}/{run}/"
            (file,) = [
                f
                for f in source.namelist()
                if f.startswith(base) and f.endswith("_data.npz")
            ]
            prefix = file.removesuffix("data.npz")
            time, uv = detector_trace(source.read(file))
            table = io.StringIO(source.read(prefix + "analysis.csv").decode())
            rows.extend(features(run, csv.DictReader(table), time, uv))
            if run in TRACES:
                keep = (time >= 0.4) & (time <= 1.4)
                traces.extend(
                    (run, f"{t:.12g}", f"{value:.9g}")
                    for t, value in zip(time[keep], uv[keep], strict=True)
                )
            stamp = re.search(r"_(\d{4}-\d\d-\d\d_\d\d-\d\d)_$", prefix)[1]
            times.append(
                (run, datetime.strptime(stamp, "%Y-%m-%d_%H-%M").isoformat())
            )
    write(
        output / "features.csv",
        "run_id feature_id annotation reported_time start_min end_min "
        "reported_area uv_apex_min uv_height uv_fwhm_min",
        rows,
    )
    write(output / "early-uv.csv", "run_id time_min uv", traces)
    write(output / "run-times.csv", "run_id started", times)


if __name__ == "__main__":
    if len(sys.argv) != 3:
        raise SystemExit("usage: extract_features.py RESULTS_ZIP DATA_DIRECTORY")
    extract_features(Path(sys.argv[1]), Path(sys.argv[2]))
