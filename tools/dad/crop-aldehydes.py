"""Cut inst/extdata/dad-aldehydes out of the published archive.

    python -I tools/dad/crop-aldehydes.py knoevenagel.tar.bz2 OUT_DIR

The archive is src/mocca2/example_data/data/knoevenagel.tar.bz2 in
https://github.com/Bayer-Group/MOCCA at commit
df59bc1c669573e68c440d18a060227f58b51c2f (MIT license). Readings are copied
without any change; only runs, scans and wavelengths are left out. Nothing is
unpacked to disk.
"""

import csv
import gzip
import hashlib
import io
import re
import sys
import tarfile

SHA256 = "220d093764817a762723471b5a4f04e82cde785c72c46688f21b446904dfabfc"
# Known concentrations in mM, from knoevenagel_calibration() in the same source.
KNOWN = {
    "ba": {"100": 0.9947, "075": 0.7618, "050": 0.4841, "025": 0.2486},
    "ome": {"100": 1.3162, "075": 0.9911, "050": 0.6379, "025": 0.2968},
    "nme2": {"100": 0.9676, "075": 0.7219, "050": 0.4753, "025": 0.2483},
}
NAMES = {
    "ba": "benzaldehyde",
    "ome": "4-methoxybenzaldehyde",
    "nme2": "4-(dimethylamino)benzaldehyde",
}
TIMES = (0.55, 0.95)
CHANNELS = [str(w) for w in range(220, 401, 4)]

source, out = sys.argv[1:3]
with open(source, "rb") as handle:
    if hashlib.sha256(handle.read()).hexdigest() != SHA256:
        sys.exit("This is not the published archive.")


def choose(names):
    """The shortest gradient, where the peaks are closest together."""
    short = sorted(n for n in names if re.search(r"_050_\w+\.D/DAD1\.CSV$", n))
    keep = []
    for folder, mixtures in [
        ("calibration2", None),
        ("reaction_ba_ome_nme2", [0, 5, 9]),
        ("reaction_ba_ome", [0, 4]),
    ]:
        runs = [n for n in short if n.split("/")[1] == folder]
        other = [n for n in runs if "_grad.D" not in n]
        chosen = other if mixtures is None else [other[i] for i in mixtures]
        keep += sorted([n for n in runs if "_grad.D" in n] + chosen)
    return keep


def read(raw):
    encoding = "utf-16" if raw[:2] == b"\xff\xfe" else "utf-8"
    rows = list(csv.reader(io.StringIO(raw.decode(encoding))))
    columns = [0] + [rows[0].index(w) for w in CHANNELS]
    return [
        [row[c] for c in columns]
        for row in rows[1:]
        if TIMES[0] <= float(row[0]) <= TIMES[1]
    ]


readings = io.StringIO()
readings.write("run_id,time," + ",".join(f"nm{w}" for w in CHANNELS) + "\n")
manifest = io.StringIO()
table = csv.writer(manifest, lineterminator="\n")
table.writerow(
    ["run_id", "series", "run_type", "compound", "conc_mm", "started", "source_folder"]
)
counts = {}
with tarfile.open(source, "r:bz2") as archive:
    members = {m.name: m for m in archive.getmembers() if m.isfile()}
    for name in choose(members):
        _, folder, run, _ = name.split("/")
        started, label = re.match(r"(.+)_050_(\w+)\.D$", run).groups()
        series = {
            "calibration2": "standards",
            "reaction_ba_ome": "mixture2",
            "reaction_ba_ome_nme2": "mixture3",
        }[folder]
        compound, conc = "", ""
        if label == "grad":
            run_type = "blank"
        elif series == "standards":
            run_type = "standard"
            short, level = label.split("_")
            compound, conc = NAMES[short], KNOWN[short][level]
        else:
            run_type = "mixture"
        if run_type == "standard":
            run_id = label.replace("_", "-")
        else:
            stem = f"{series}-blank" if run_type == "blank" else series
            counts[stem] = counts.get(stem, 0) + 1
            run_id = f"{stem}-{counts[stem]}"
        table.writerow([run_id, series, run_type, compound, conc, started, f"{folder}/{run}"])
        for row in read(archive.extractfile(members[name]).read()):
            values = ",".join("0.0" if v == "-0.0" else v for v in row)
            readings.write(f"{run_id},{values}\n")

with open(f"{out}/readings.csv.gz", "wb") as handle:
    handle.write(gzip.compress(readings.getvalue().encode(), 9, mtime=0))
with open(f"{out}/manifest.csv", "w", newline="") as handle:
    handle.write(manifest.getvalue())
