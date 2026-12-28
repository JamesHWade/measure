"""Extract the nine UV windows used in the LC width sensitivity check."""

import csv
import hashlib
import io
import json
import pickletools
import sys
import zipfile
from pathlib import Path

import numpy as np
from extract import ROOT, SHA256, TARGETS, write


def detector_trace(payload):
    # The archive stores a NumPy object array. Inspect its literal buffers
    # without unpickling objects, importing their classes or invoking reducers.
    with zipfile.ZipFile(io.BytesIO(payload)) as source:
        data = io.BytesIO(source.read("dad_data.npy"))
    if np.lib.format.read_magic(data) != (1, 0):
        raise ValueError("unexpected DAD format")
    np.lib.format.read_array_header_1_0(data)
    signal, time, wavelength = [
        np.frombuffer(arg, dtype="<f8")
        for op, arg, _ in pickletools.genops(data)
        if op.name == "BINBYTES"
    ]
    if not np.array_equal(wavelength, np.arange(190, 502, 2)) or not np.allclose(
        np.diff(time) * 60, 0.2
    ):
        raise ValueError("unexpected DAD wavelength or time axis")
    band = (wavelength >= 240) & (wavelength <= 280)
    uv = signal.reshape(len(time), len(wavelength))[:, band].mean(axis=1)
    if not np.isfinite(uv).all():
        raise ValueError("invalid UV values")
    return time, uv


def extract_windows(archive, out):
    with archive.open("rb") as stream:
        if hashlib.file_digest(stream, "sha256").hexdigest() != SHA256:
            raise ValueError("expected MoSeS v1 results.zip (Zenodo 22109729)")
    # The initial gradient and its four repeats, then the two critical pairs.
    selection = {key: [4] for key in [1, 131, 132, 133, 183]}
    selection.update({124: [1, 3], 187: [3, 5]})
    rows = []
    with zipfile.ZipFile(archive) as source:
        for i, targets in selection.items():
            run = f"Experiment_{i}"
            base = f"{ROOT}/{run}/Optimization_{i}_Sample7C_"
            (file,) = [
                f
                for f in source.namelist()
                if f.startswith(base) and f.endswith("_data.npz")
            ]
            time, uv = detector_trace(source.read(file))
            prefix = file.removesuffix("data.npz")
            record = json.loads(source.read(prefix + "experiment.json"))
            table = list(
                csv.DictReader(
                    io.StringIO(source.read(prefix + "analysis.csv").decode())
                )
            )
            for j in targets:
                ((index, row),) = [
                    (k, x)
                    for k, x in enumerate(table, 1)
                    if x["Annotation"].startswith(TARGETS[j] + " (")
                ]
                start, end = float(row["Start Time"]), float(row["End Time"])
                apex = record["retention_times"][j]
                if not start < apex < end or min(abs(time - apex)) > 1e-9:
                    raise ValueError(f"unmatched target in {run}")
                keep = (time >= start - 0.02) & (time <= end + 0.02)
                for t, value in zip(time[keep], uv[keep], strict=True):
                    rows.append((run, f"peak-{index}", start, end, t, f"{value:.12g}"))
    write(out, "run_id feature_id start_min end_min time_min uv", rows)


if __name__ == "__main__":
    if len(sys.argv) != 3:
        raise SystemExit("usage: extract_uv.py RESULTS_ZIP OUTPUT_CSV")
    extract_windows(Path(sys.argv[1]), Path(sys.argv[2]))
