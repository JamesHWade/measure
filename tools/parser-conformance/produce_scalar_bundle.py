#!/usr/bin/env python3
"""Zero-R reference producer for a native measure-record v1 bundle (#232).

Uses only the Python standard library following the Producer Guide
(inst/specs/measure-record-v1.md, inst/specs/measure-parser-declaration-v1.md,
and inst/specs/measure-vocabularies-v1.md).

Usage:
    python3 produce_scalar_bundle.py <output_bundle_dir>
"""

from __future__ import annotations

import csv
import hashlib
import io
import pathlib
import sys


def encode_csv(headers: list[str], rows: list[list[str]]) -> bytes:
    buf = io.StringIO()
    writer = csv.writer(
        buf,
        delimiter=",",
        quotechar='"',
        quoting=csv.QUOTE_ALL,
        lineterminator="\n",
    )
    writer.writerow(headers)
    writer.writerows(rows)
    return buf.getvalue().encode("utf-8")


def write_bundle(dest: pathlib.Path) -> None:
    if dest.exists():
        raise FileExistsError(f"Destination already exists: {dest}")

    raw_source = b"wavenumber_cm-1,absorbance\n1700,0.12\n1740,0.58\n1780,0.15\n"
    source_sha = hashlib.sha256(raw_source).hexdigest()

    tables: list[tuple[str, str, list[str], list[list[str]]]] = [
        (
            "Sources",
            "sources.csv",
            ["source_id", "source_name", "source_sha256"],
            [["raw-01", "synthetic-ftir.txt", source_sha]],
        ),
        ("Samples", "samples.csv", ["sample_id"], [["film-01"]]),
        (
            "Injections",
            "injections.csv",
            ["injection_id", "sample_id"],
            [["scan-01", "film-01"]],
        ),
        (
            "Channels",
            "channels.csv",
            ["channel_id", "channel_name"],
            [["ftir", "FTIR Absorbance"]],
        ),
        (
            "Curves",
            "curves.csv",
            [
                "curve_id",
                "injection_id",
                "channel_id",
                "source_id",
                "axis_name",
                "axis_unit",
                "value_name",
                "value_unit",
            ],
            [
                [
                    "curve-01",
                    "scan-01",
                    "ftir",
                    "raw-01",
                    "wavenumber",
                    "1/cm",
                    "absorbance",
                    "AU",
                ]
            ],
        ),
        (
            "Points",
            "points.csv",
            ["curve_id", "point_index", "location", "value", "source_row"],
            [
                ["curve-01", "1", "1700", "0.12", "1"],
                ["curve-01", "2", "1740", "0.58", "2"],
                ["curve-01", "3", "1780", "0.15", "3"],
            ],
        ),
    ]

    parser_rows = [
        ["parser_name", "", "python-stdlib-demo-parser"],
        ["parser_version", "", "1.2.3"],
        ["profile", "", "measure-record"],
        ["profile_version", "", "1"],
        ["source_format", "", "Synthetic vendor FTIR ASCII"],
        ["source_format_vocabulary", "", "local"],
        ["source_format_term_id", "", "local:vendor-ftir-ascii-v1"],
        ["source_format_vocabulary_version", "", "local"],
        ["source_format_label", "", "Synthetic vendor FTIR ASCII"],
        ["instrument_family", "", "Benchtop FTIR Series A"],
        ["declared_at", "", "2026-12-05T18:00:00Z"],
        ["source_digest", "raw-01", source_sha],
        ["omitted_field", "1", "instrument_serial_number"],
        ["omitted_field", "2", "bench_temperature_c"],
        ["assumption", "1", "Parsed wavenumber column as 1/cm without unit conversion"],
    ]

    annotation_rows = [
        [
            "record",
            "",
            "technique",
            "chmo",
            "CHMO:0000630",
            "2024-06-01",
            "Fourier transform infrared spectroscopy",
            "parser:python-stdlib-demo-parser/1.2.3",
            "",
        ],
        [
            "curve",
            "curve-01",
            "axis_unit",
            "ucum",
            "cm-1",
            "2.1",
            "reciprocal centimeter",
            "parser:python-stdlib-demo-parser/1.2.3",
            "",
        ],
    ]

    dest.mkdir(parents=True, exist_ok=False)

    manifest_lines = [
        "Format: measure-record",
        "Version: 1",
        "Delimiter: csv",
    ]
    for prefix, filename, headers, rows in tables:
        payload = encode_csv(headers, rows)
        (dest / filename).write_bytes(payload)
        sha = hashlib.sha256(payload).hexdigest()
        manifest_lines.extend(
            [
                f"{prefix}-Rows: {len(rows)}",
                f"{prefix}-Columns: {len(headers)}",
                f"{prefix}-SHA256: {sha}",
            ]
        )

    # Sidecar: parser declaration
    parser_bytes = encode_csv(["field", "key", "value"], parser_rows)
    (dest / "parser.csv").write_bytes(parser_bytes)
    parser_manifest = (
        "\n".join(
            [
                "Format: measure-parser-declaration",
                "Version: 1",
                "Delimiter: csv",
                f"Parser-Rows: {len(parser_rows)}",
                "Parser-Columns: 3",
                f"Parser-SHA256: {hashlib.sha256(parser_bytes).hexdigest()}",
            ]
        )
        + "\n"
    )
    (dest / "parser-manifest.dcf").write_bytes(parser_manifest.encode("ascii"))

    # Sidecar: vocabulary annotations
    ann_headers = [
        "target_type",
        "target_id",
        "element",
        "vocabulary",
        "term_id",
        "vocabulary_version",
        "label",
        "declared_by",
        "note",
    ]
    ann_bytes = encode_csv(ann_headers, annotation_rows)
    (dest / "annotations.csv").write_bytes(ann_bytes)
    ann_manifest = (
        "\n".join(
            [
                "Format: measure-annotations",
                "Version: 1",
                "Delimiter: csv",
                f"Annotations-Rows: {len(annotation_rows)}",
                f"Annotations-Columns: {len(ann_headers)}",
                f"Annotations-SHA256: {hashlib.sha256(ann_bytes).hexdigest()}",
            ]
        )
        + "\n"
    )
    (dest / "annotations-manifest.dcf").write_bytes(ann_manifest.encode("ascii"))

    # Publish primary manifest.dcf last
    (dest / "manifest.dcf").write_bytes(
        ("\n".join(manifest_lines) + "\n").encode("ascii")
    )


if __name__ == "__main__":
    if len(sys.argv) != 2:
        sys.stderr.write("Usage: produce_scalar_bundle.py <output_bundle_dir>\n")
        sys.exit(2)
    write_bundle(pathlib.Path(sys.argv[1]))
