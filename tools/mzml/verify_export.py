#!/usr/bin/env python3
"""Qualify a measure mzML export with an independent Pyteomics decode."""

from __future__ import annotations

import argparse
import base64
import hashlib
import json
from importlib.metadata import version
from io import BytesIO
from pathlib import Path

import numpy as np
from lxml import etree
from pyteomics import mzml

from oracle import EXPECTED_SOURCE_SHA256

NS = {"m": "http://psi.hupo.org/ms/mzml"}
SCHEMA_SHA256 = "141877fd774653617ad1c067533bc74d51e63fb9f19f78558faff50a3e14a206"
SOURCE_SHA256 = {
    "mm8": EXPECTED_SOURCE_SHA256,
    "synthetic": "62a36bd39f6538114d6c52ef70a71476d29a9501671f51bb4743654b0a5b1f07",
}
SAMPLE_NAME = {"mm8": "MM8", "synthetic": "mixture & control"}
RUN_PARAMS = {
    "measure:injection_id": "inj-1",
    "measure:channel_id": "detector",
    "measure:stream_id": "ms1",
    "measure:source_id": "input",
}
UNITS = {
    "m/z": ("MS", "MS:1000040", "m/z"),
    "intensity": ("MS", "MS:1000131", "number of counts"),
}


def parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser(description=__doc__)
    for name in ("input", "output", "schema", "report"):
        parser.add_argument(f"--{name}", required=True, type=Path)
    parser.add_argument("--case", required=True, choices=sorted(SOURCE_SHA256))
    return parser.parse_args()


def require(condition, message):
    if not condition:
        raise ValueError(message)


def one(node, xpath):
    matches = node.xpath(xpath, namespaces=NS)
    require(len(matches) == 1, f"Expected one {xpath}, found {len(matches)}")
    return matches[0]


def check_provenance(root, case, source_sha):
    sample = one(root, "m:sampleList/m:sample")
    run = one(root, "m:run")
    require(sample.get("name") == SAMPLE_NAME[case], "Sample name differs")
    require(run.get("sampleRef") == sample.get("id"), "Wrong sample reference")
    for name, value in {**RUN_PARAMS, "measure:source_sha256": source_sha}.items():
        param = one(run, f"m:userParam[@name='{name}']")
        require(param.get("value") == value, f"Unexpected {name}")

    software = one(root, "m:softwareList/m:software[@id='measure']")
    one(software, "m:cvParam[@accession='MS:1001457']")
    require(software.get("version"), "Missing measure version")
    processing = one(root, "m:dataProcessingList/m:dataProcessing")
    method = one(processing, "m:processingMethod[@softwareRef='measure']")
    one(method, "m:cvParam[@accession='MS:1000544']")
    spectra = one(run, "m:spectrumList")
    require(
        spectra.get("defaultDataProcessingRef") == processing.get("id"),
        "Wrong processing reference",
    )
    return software.get("version")


def check_unit(param, expected, label):
    unit = tuple(param.get(k) for k in ("unitCvRef", "unitAccession", "unitName"))
    require(unit == expected, f"{label} unit differs: {unit}")


def decode(data):
    with mzml.MzML(BytesIO(data), use_index=False, read_schema=False) as reader:
        return list(reader)


def compare(source, exported, root):
    nodes = root.xpath("m:run/m:spectrumList/m:spectrum", namespaces=NS)
    require(len(source) == len(exported) == len(nodes) > 0, "Spectrum count differs")
    require(
        int(nodes[0].getparent().get("count")) == len(nodes),
        "Incorrect spectrumList count",
    )
    for i, (left, right, node) in enumerate(zip(source, exported, nodes, strict=True)):
        scan = left["id"]
        require(
            scan == right["id"] and left["index"] == right["index"] == i,
            f"{scan} order differs",
        )
        source_id = one(node, "m:userParam[@name='measure:source_scan_id']")
        require(source_id.get("value") == scan, f"{scan} original ID differs")
        require(left["ms level"] == right["ms level"] == 1, f"{scan} level differs")
        for term in ("positive scan", "centroid spectrum"):
            require(term in left and term in right, f"{scan} missing {term}")
        for term in ("negative scan", "profile spectrum"):
            require(term not in right, f"{scan} unexpected {term}")
        for accession in ("MS:1000130", "MS:1000127", "MS:1000579"):
            one(node, f"m:cvParam[@accession='{accession}']")
        one(node, "m:cvParam[@accession='MS:1000511'][@value='1']")
        a, b = (s["scanList"]["scan"][0]["scan start time"] for s in (left, right))
        require(a == b and a.unit_info == b.unit_info, f"{scan} time differs")
        time = one(node, "m:scanList/m:scan/m:cvParam[@accession='MS:1000016']")
        check_unit(
            time,
            (
                "UO",
                {"minute": "UO:0000031", "second": "UO:0000010"}[a.unit_info],
                a.unit_info,
            ),
            scan,
        )
        require(
            len(left["m/z array"]) == right["defaultArrayLength"],
            f"{scan} length differs",
        )
        for name, role in (("m/z", "MS:1000514"), ("intensity", "MS:1000515")):
            key = name + " array"
            param = one(
                node,
                f"m:binaryDataArrayList/m:binaryDataArray/m:cvParam[@accession='{role}']",
            )
            check_unit(param, UNITS[name], f"{scan} {name}")
            array = param.getparent()
            one(array, "m:cvParam[@accession='MS:1000523']")
            one(array, "m:cvParam[@accession='MS:1000576']")
            require(
                len(one(array, "m:binary").text or "")
                == int(array.get("encodedLength")),
                f"{scan} encodedLength differs",
            )
            require(right[key].dtype == np.float64, f"{scan} {key} precision differs")
            require(np.array_equal(left[key], right[key]), f"{scan} {key} differs")


def negative_control(root, schema, source):
    # Both fixed runs start with a nonempty spectrum. Change only one m/z.
    param = one(
        root,
        "m:run/m:spectrumList/m:spectrum[1]/m:binaryDataArrayList/m:binaryDataArray/m:cvParam[@accession='MS:1000514']",
    )
    binary = one(param.getparent(), "m:binary")
    values = np.frombuffer(
        base64.b64decode(binary.text, validate=True), dtype="<f8"
    ).copy()
    values[0] += 1
    binary.text = base64.b64encode(values.tobytes()).decode("ascii")
    schema.assertValid(root)
    altered = decode(etree.tostring(root, encoding="UTF-8"))
    try:
        compare(source, altered, root)
    except ValueError as error:
        if str(error) == f"{source[0]['id']} m/z array differs":
            return str(error)
        raise
    raise ValueError("Accepted a changed m/z value")


def main():
    args = parse_args()
    schema_bytes = args.schema.read_bytes()
    require(
        hashlib.sha256(schema_bytes).hexdigest() == SCHEMA_SHA256,
        "Unexpected schema SHA-256",
    )
    schema = etree.XMLSchema(etree.fromstring(schema_bytes))
    original = args.input.read_bytes()
    source_sha = hashlib.sha256(original).hexdigest()
    require(source_sha == SOURCE_SHA256[args.case], "Unexpected input SHA-256")
    output = args.output.read_bytes()
    root = etree.fromstring(
        output, etree.XMLParser(resolve_entities=False, no_network=True)
    )
    schema.assertValid(root)
    measure_version = check_provenance(root, args.case, source_sha)
    source = decode(original)
    compare(source, decode(output), root)
    report = {
        "case": args.case,
        "input_sha256": source_sha,
        "output_sha256": hashlib.sha256(output).hexdigest(),
        "schema_sha256": SCHEMA_SHA256,
        "measure": measure_version,
        "pyteomics": version("pyteomics"),
        "numpy": version("numpy"),
        "lxml": version("lxml"),
        "spectra": len(source),
        "points": sum(len(s["m/z array"]) for s in source),
        "arrays_matched_exactly": 2 * len(source),
        "time_unit": source[0]["scanList"]["scan"][0]["scan start time"].unit_info,
        "rejected_control": negative_control(root, schema, source),
    }
    result = json.dumps(report, indent=2, sort_keys=True)
    with args.report.open("x", encoding="utf-8") as handle:
        print(result, file=handle)
    print(result)


if __name__ == "__main__":
    main()
