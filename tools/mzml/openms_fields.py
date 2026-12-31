#!/usr/bin/env python3
"""List what pyOpenMS keeps from two measure mzML exports, field by field."""

from __future__ import annotations

import argparse
import csv
import hashlib
import io
import json
import sys
from functools import partial
from pathlib import Path

import numpy as np
import pyopenms as oms

POLARITY = {
    "positive": oms.IonSource.Polarity.POSITIVE,
    "negative": oms.IonSource.Polarity.NEGATIVE,
}
SPECTRUM_TYPE = {
    "centroid": oms.SpectrumSettings.SpectrumType.CENTROID,
    "profile": oms.SpectrumSettings.SpectrumType.PROFILE,
}
CASES = ("seconds", "minutes")


def parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("directory", type=Path, help="Output of export_openms.R")
    parser.add_argument("--expected", type=Path, help="Table that must match")
    return parser.parse_args()


def text(value) -> str:
    return value.decode() if isinstance(value, bytes) else str(value)


def meta(item) -> dict[str, str]:
    keys: list[bytes] = []
    item.getKeys(keys)
    return {text(key): text(item.getMetaValue(key)) for key in keys}


def load(path: Path, sort: bool | None = None) -> oms.MSExperiment:
    """Read with the OpenMS defaults, or with an explicit choice to sort peaks."""
    reader = oms.MzMLFile()
    if sort is not None:
        options = reader.getOptions()
        options.setSortSpectraByMZ(sort)
        reader.setOptions(options)
    run = oms.MSExperiment()
    reader.load(str(path), run)
    return run


def software(run):
    """Return the one processing step shared by every spectrum."""
    steps = {
        (
            text(step.getSoftware().getName()),
            text(step.getSoftware().getVersion()),
            tuple(step.getProcessingActions()),
        )
        for spectrum in run
        for step in spectrum.getDataProcessing()
    }
    if len(steps) != 1:
        raise ValueError(f"Expected one processing step, found {steps}")
    return steps.pop()


def all_text(run) -> str:
    """Collect the descriptive text that OpenMS holds for a run."""
    instrument = run.getInstrument()
    parts = [run.getSample().getName(), run.getSample().getNumber()]
    parts += [instrument.getName(), instrument.getVendor(), instrument.getModel()]
    parts += [f.getNameOfFile() for f in run.getSourceFiles()]
    parts += [c.getNativeID() for c in run.getChromatograms()]
    for item in (run, instrument, run.getSample(), *run):
        for key, value in meta(item).items():
            parts += [key, value]
    for spectrum in run:
        for arrays in (spectrum.getFloatDataArrays(), spectrum.getStringDataArrays()):
            parts += [array.getName() for array in arrays]
    return "\n".join(text(part) for part in parts)


def same(found, wanted) -> str:
    return "exact" if found == wanted else "changed"


def unhex(values) -> np.ndarray:
    return np.array([float.fromhex(value) for value in values], dtype=np.float64)


def compare_order(run, mz) -> str:
    """Compare the m/z sequence of every scan with the one that R held."""
    found = [spectrum.get_peaks()[0] for spectrum in run]
    if all(map(np.array_equal, found, mz)):
        return "exact"
    if all(map(np.array_equal, found, map(np.sort, mz))):
        return "sorted"
    return "changed"


def compare_values(found, wanted) -> str:
    """Compare values. Recognize binary32 storage only when it explains all."""
    if all(map(np.array_equal, found, wanted)):
        return "exact"
    if all(
        a.dtype == np.float32 and np.array_equal(a, w.astype(np.float32))
        for a, w in zip(found, wanted, strict=True)
    ):
        return "rounded"
    return "changed"


def compare_times(found, wanted, unit) -> str:
    if np.array_equal(found, wanted) and unit == "s":
        return "exact"
    if unit == "min" and np.array_equal(found, wanted * 60):
        return "converted"
    return "changed"


def compare_run(run, unsorted, r, document, version) -> dict[str, str]:
    """Return one status for each field that measure held."""
    spectra = list(run)
    peaks = [spectrum.get_peaks() for spectrum in spectra]
    mz = [unhex(values) for values in r["mz"]]
    counts = [unhex(values) for values in r["intensity"]]
    if [len(p[0]) for p in peaks] != [len(values) for values in mz]:
        raise ValueError("The number of points differs")
    # Compare values as pairs in m/z order, so that a sort alone is not a change.
    order = [np.argsort(values, kind="stable") for values in mz]
    run_meta = meta(run)
    held = all_text(run)
    settings = [spectrum.getInstrumentSettings() for spectrum in spectra]
    name, found_version, actions = software(run)

    def lost(value) -> str:
        """Say where descriptive text disappeared."""
        if not value:
            return "not present"
        if value in held:
            return "exact"
        return "not read" if value in document else "not exported"

    empty = [len(values) == 0 for values in mz]
    return {
        "scan order": same(
            [text(s.getNativeID()) for s in spectra], list(r["scan_id"])
        ),
        "scan_id": same({text(s.getNativeID()) for s in spectra}, set(r["scan_id"])),
        "source_scan_id": same(
            [meta(s).get("measure:source_scan_id") for s in spectra],
            r["source_scan_id"],
        ),
        "retention_time": compare_times(
            np.array([s.getRT() for s in spectra]),
            unhex(r["retention_time"]),
            r["time_unit"],
        ),
        "time_unit": lost({"s": "second", "min": "minute"}[r["time_unit"]]),
        "polarity": same(
            [s.getPolarity() for s in settings], [POLARITY[p] for p in r["polarity"]]
        ),
        "ms_level": same([s.getMSLevel() for s in spectra], r["ms_level"]),
        "spectrum_type": same(
            [s.getType() for s in spectra],
            [SPECTRUM_TYPE[t] for t in r["spectrum_type"]],
        ),
        "point order": compare_order(run, mz),
        "point order (sorting off)": compare_order(unsorted, mz),
        "m/z values": compare_values(
            [p[0] for p in peaks], [v[i] for v, i in zip(mz, order, strict=True)]
        ),
        "mz_unit": lost("MS:1000040"),
        "intensity values": compare_values(
            [p[1] for p in peaks], [v[i] for v, i in zip(counts, order, strict=True)]
        ),
        "value_unit": lost("number of counts"),
        "acquired-empty scans": same([s.size() == 0 for s in spectra], empty)
        if any(empty)
        else "not present",
        "unknown saturation": lost("saturat"),
        "sample_id": same(text(run.getSample().getName()), r["sample_id"]),
        **{
            field: same(run_meta.get(f"measure:{field}"), r[field])
            for field in (
                "injection_id",
                "channel_id",
                "stream_id",
                "source_id",
                "source_sha256",
            )
        },
        "software name": same(name, "measure"),
        "software version": same(found_version, version),
        "conversion step": same(
            actions, (oms.DataProcessing.ProcessingAction.CONVERSION_MZML,)
        ),
        "other streams": lost("".join(r["other_stream"])),
        "instrument_model": lost(r.get("instrument_model")),
        **{
            name.replace("_", " "): "refused" if error else "exported"
            for name, error in r["refused"].items()
        },
    }


def check_control(compare, r) -> None:
    """Raise one m/z by the smallest step. Only the m/z fields may change."""
    altered = json.loads(json.dumps(r))
    value = float.fromhex(altered["mz"][0][0])
    altered["mz"][0][0] = float(np.nextafter(value, np.inf)).hex()
    before, after = compare(r), compare(altered)
    changed = {field for field in before if before[field] != after[field]}
    if changed != {"point order", "point order (sorting off)", "m/z values"}:
        raise ValueError(f"A changed m/z altered {sorted(changed)}")


def main() -> int:
    args = parse_args()
    capture = json.loads((args.directory / "capture.json").read_text("utf-8"))
    statuses = {}
    for case in CASES:
        r = capture["cases"][case]
        data = (args.directory / r["file"]).read_bytes()
        if hashlib.sha256(data).hexdigest() != r["sha256"]:
            raise ValueError(f"{r['file']} is not the file that R wrote")
        compare = partial(
            compare_run,
            load(args.directory / r["file"]),
            load(args.directory / r["file"], sort=False),
            document=data.decode("utf-8"),
            version=capture["measure"],
        )
        statuses[case] = compare(r)
        check_control(compare, r)

    buffer = io.StringIO()
    writer = csv.writer(buffer, lineterminator="\n")
    writer.writerow(["field", *CASES])
    for field in statuses["seconds"]:
        writer.writerow([field, *(statuses[case][field] for case in CASES)])
    table = buffer.getvalue()
    print(f"measure {capture['measure']}, pyOpenMS {oms.__version__}", file=sys.stderr)
    print(table, end="")
    if args.expected and table != args.expected.read_text("utf-8"):
        print(f"The table differs from {args.expected}", file=sys.stderr)
        return 1
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
