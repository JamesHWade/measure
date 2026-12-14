"""Derive the attributed scouting tables from the published MoSeS v1 archive."""

import csv
import hashlib
import io
import json
import math
import sys
import zipfile
from pathlib import Path

SHA256 = "880533ded926f766ce9504d4f164e9c5195b775e40061c18d70ae79497f03f71"
ROOT = "results/known_mixture_optimization/Optimization_Campaign_2026-03-17_13-14"
# Positional order in scripts/run_known_mixture_bo.py, cross-checked below
# against the named annotations in each injection's independent CSV export.
TARGETS = [
    "Terpyridine",
    "2-Bromo-5-chloropyridine",
    "4-Bromo-2-nitrobenzoic acid",
    "1-(p-Toluenesulfonyl)pyrrole-2-boronic acid MIDA ester",
    "3,6-Dimethylcarbazole",
    "1,3,5-Trimethoxybenzene",
    "3-Chloro-benzo[B]thiophene-2-carboxylic acid",
]
HEADER = [
    "time",
    "Water (0.1% Formic Acid)",
    "Acetonitrile (0.1% Formic Acid)",
    "flow_rate",
]


def write(path, fields, rows):
    with path.open("w", newline="", encoding="utf-8") as out:
        writer = csv.writer(out, lineterminator="\n")
        writer.writerow(fields.split())
        writer.writerows(rows)


def finite(value):
    return value if math.isfinite(value) else None


def check_experiment(run, record, detail):
    for key in ("gradient", "fidelity_level", "critical_resolution"):
        if record[key] != detail[key]:
            raise ValueError(f"{run}: inconsistent {key}")
    # Both files use JSON NaN for unavailable measurements.
    for key in ("retention_times", "fwhms", "peak_resolutions"):
        left, right = record[key], detail[key]
        if len(left) != len(TARGETS) or len(right) != len(TARGETS):
            raise ValueError(f"{run}: unexpected {key} length")
        for a, b in zip(left, right, strict=True):
            if a != b and not (math.isnan(a) and math.isnan(b)):
                raise ValueError(f"{run}: inconsistent {key}")


def assignments(run, times, payload):
    table = list(csv.DictReader(io.StringIO(payload.decode("utf-8"))))
    for name, time in zip(TARGETS, times, strict=True):
        hits = [
            (i, row)
            for i, row in enumerate(table, 1)
            if row["Annotation"].startswith(name + " (")
        ]
        feature = location = None
        if not math.isfinite(time):
            status, reason = "missing", "no_finite_time"
        elif times.count(time) > 1:
            status, reason = "unresolved", "shared_time"
        elif len(hits) != 1:
            status, reason = "unresolved", "annotation_count"
        else:
            i, row = hits[0]
            if float(row["Start Time"]) <= time <= float(row["End Time"]):
                status, reason = "observed", "named_peak"
                feature, location = f"peak-{i}", time
            else:
                status, reason = "unresolved", "outside_peak"
        yield (
            run,
            name,
            status,
            location,
            feature,
            reason,
            time if math.isfinite(time) else None,
        )


def extract(archive, output):
    with archive.open("rb") as stream:
        digest = hashlib.file_digest(stream, "sha256").hexdigest()
    if digest != SHA256:
        raise ValueError(
            "Expected the original MoSeS v1 results.zip from Zenodo 22109729"
        )

    methods, peaks, widths, seen = [], [], [], set()
    with zipfile.ZipFile(archive) as source:
        campaign = json.loads(source.read(f"{ROOT}/campaign_summary.json"))
        for i, record in enumerate(campaign["experiments"], 1):
            if record["fidelity_level"] != 1:
                continue
            run = f"Experiment_{i}"
            prefix = f"{ROOT}/{run}/Optimization_{i}_Sample7C_"
            files = [p for p in source.namelist() if p.startswith(prefix)]
            (analysis,) = [p for p in files if p.endswith("_analysis.csv")]
            detail = json.loads(
                source.read(analysis.removesuffix("analysis.csv") + "experiment.json")
            )
            check_experiment(run, record, detail)
            gradient = record["gradient"]
            table = gradient["gradient_table"]
            if (
                gradient["header_gradient_table"] != HEADER
                or table[-1][0] != gradient["run_time"]
            ):
                raise ValueError(f"{run}: unexpected method")
            signature = tuple((t, b, flow) for t, a, b, flow in table)
            if signature in seen:
                split = "repeat"
            else:
                split = "train" if len(seen) < 30 else "holdout"
            seen.add(signature)
            for time, a, b, flow in table:
                if abs(a + b - 1) > 5e-6 or flow != 0.4:
                    raise ValueError(f"{run}: unexpected composition or flow")
                methods.append((run, gradient["name"], split, time, b, flow, a))
            assigned = list(
                assignments(run, detail["retention_times"], source.read(analysis))
            )
            peaks.extend(assigned)
            for assignment, fwhm, resolution in zip(
                assigned, detail["fwhms"], detail["peak_resolutions"], strict=True
            ):
                _, target, status, _, feature, _, _ = assignment
                reported = finite(fwhm)
                widths.append(
                    (
                        run,
                        target,
                        feature,
                        reported,
                        reported if status == "observed" and fwhm > 0 else None,
                        finite(resolution),
                        finite(detail["critical_resolution"]),
                    )
                )

    if (len(seen), len(methods), len(peaks), len(widths)) != (46, 200, 350, 350):
        raise ValueError("Expected 46 distinct programs and 50 seven-target runs")
    output.mkdir(parents=True, exist_ok=True)
    write(
        output / "methods.csv",
        "run_id method_id split time B flow_rate reported_A",
        methods,
    )
    write(
        output / "peaks.csv",
        "run_id analyte_id status location feature_id reason reported_time",
        peaks,
    )
    write(
        output / "widths.csv",
        "run_id analyte_id feature_id reported_fwhm fwhm_min "
        "source_resolution source_critical_resolution",
        widths,
    )


if __name__ == "__main__":
    extract(Path(sys.argv[1]), Path(sys.argv[2]))
