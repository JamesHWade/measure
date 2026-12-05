# Analytical vocabulary annotations profile, version 1

This specification defines optional, explicitly declared vocabulary annotations
for `measure` measurement records (`measure_record`, `measure_nd_tbl`,
`measure_nd_list`, `measure_acquisition`) and processed results
(`measure_results`). Annotations are never inferred automatically: every term
present on an object or bundle was explicitly declared by an importer, technique
pack, or analyst.

## Design decisions

### 1. Supported vocabularies, licenses, and versioning

Core `measure` ships a curated registry (`measure_vocabularies()`) of open,
permissively licensed or publicly referenceable vocabularies. Each entry fixes
the vocabulary key, license, default release version, identifier syntax regex,
and ownership scope:

| Vocabulary | Full name | License | Checked release | Identifier syntax | Owner |
| --- | --- | --- | --- | --- | --- |
| `chmo` | Chemical Methods Ontology | CC BY 4.0 | `2024-06-01` | `^CHMO:[0-9]{7}$` | Core |
| `qudt` | QUDT Quantities, Units, Dimensions and Data Types | CC BY 4.0 | `2.1.40` | `^(quantitykind\|unit):[A-Za-z][A-Za-z0-9._-]*$` | Core |
| `ucum` | Unified Code for Units of Measure | UCUM License | `2.1` | Case-sensitive printable ASCII, no whitespace, balanced `{}`/`[]` | Core |
| `afo` | Allotrope Foundation Ontology | CC BY 4.0 | `2024-09` | `^AF[EOPQRX]_[0-9]{7}$` | Core |
| `prov` | W3C PROV Ontology | W3C Software and Document License | `2013-04-30` | `^prov:[A-Za-z][A-Za-z0-9_-]*$` | Core |
| `psi-ms` | HUPO PSI-MS Controlled Vocabulary | CC BY 4.0 | `4.1.150` | `^MS:[0-9]{7}$` | Pack |
| `nmrcv` | nmrCV NMR Controlled Vocabulary | CC BY 4.0 | `1.1.0` | `^NMR:[0-9]{7}$` | Pack |
| `local` | Explicit local term namespace | Local declaration | `local` | `^local:[a-z0-9][a-z0-9._-]*$` | Core |

Identifiers are referenced by URI/CURIE/code string only; `measure` does not
bundle or redistribute full ontology files or perform ontological reasoning.
Technique packs may register additional vocabularies in `.onLoad()` via
`register_measure_vocabulary()`.

### 2. Native bundle placement and backward compatibility

Annotations live in an optional sidecar file pair beside the core v1 bundle:

- `annotations.csv` (or `annotations.tsv`, matching the bundle `Delimiter`)
- `annotations-manifest.dcf`

The core bundle `manifest.dcf` keeps its exact version-1 field set unchanged.
Consequently:

- Unannotated objects produce zero sidecar files and remain byte-identical to
  existing v1 bundles.
- Existing v1 readers ignore unselected directory entries and continue to read
  annotated bundles cleanly.
- Current `measure` readers enforce sidecar completeness: if either
  `annotations-manifest.dcf` or `annotations.<ext>` is present, both must exist,
  pass cumulative `max_bytes`, match exact SHA-256 digests and row/column counts,
  and contain only registered vocabularies and valid identifiers. Invalid
  annotations are rejected on write and read, never silently dropped.

### 3. Term representation and provenance

Every annotation row records nine canonical UTF-8 text columns:

1. `target_type`: controlled element kind (`record`, `sample`, `injection`,
   `channel`, `curve`, `axis`, `value`, `source`, `stream`, `scan`, `array`,
   `result`, `processing`).
2. `target_id`: entity identifier (`""` / `NA` allowed only for `record`,
   `result`, and `processing`).
3. `element`: controlled semantic aspect (`technique`, `quantity_kind`, `unit`,
   `sample_role`, `axis_quantity_kind`, `axis_unit`, `value_quantity_kind`,
   `value_unit`, `scan_property`, `processing_step`, `source_format`,
   `instrument_family`, `custom`).
4. `vocabulary`: lowercase registered vocabulary key.
5. `term_id`: machine-readable identifier matching the vocabulary syntax.
6. `vocabulary_version`: explicit release/version string checked against.
7. `label`: optional human-readable label (nullable).
8. `declared_by`: required non-blank declarer identity (e.g., `"analyst"`,
   `"importer:measure_read_jcamp"`, `"pack:measure.sec"`,
   `"parser:vendor-x/1.2"`).
9. `note`: optional clarifying text (nullable).

Composite uniqueness is enforced on `(target_type, target_id, element,
vocabulary, term_id)`.

### 4. Core vs. technique-pack ownership

- **Core (`measure`)** owns technique-neutral semantics: units (`ucum`, `qudt`),
  quantity kinds (`qudt`, `afo`), sample roles (`measure_role_vocabulary_map()`),
  processing provenance (`prov`), general technique classification (`chmo`), and
  the explicit `local` namespace.
- **Technique packs** own technique-specific vocabularies (`psi-ms`, `nmrcv`,
  or pack-registered vocabularies) and domain-specific term assignments such as
  MS scan polarity/level, NMR nuclei, or technique-specific peak/event types.

### 5. Handling unmapped concepts

When no published term matches the exact laboratory quantity or convention,
declare an explicit `local:<slug>` term (`vocabulary = "local"`,
`vocabulary_version = "local"`) with an explanatory `note`. Never substitute an
approximate or near-match published term.

## Sidecar manifest schema

`annotations-manifest.dcf` is an ASCII single-record DCF file with exactly these
six fields in any order:

| Field | Value |
| --- | --- |
| `Format` | `measure-annotations` |
| `Version` | `1` |
| `Delimiter` | `csv` or `tsv` (must match primary bundle `manifest.dcf`) |
| `Annotations-Rows` | Non-negative integer row count |
| `Annotations-Columns` | `9` |
| `Annotations-SHA256` | 64 lowercase hexadecimal SHA-256 of `annotations.<ext>` |

## Checked terms exercised in core tests

| Field / concept | Vocabulary | Term ID | Checked release | Label |
| --- | --- | --- | --- | --- |
| FTIR spectroscopy | `chmo` | `CHMO:0000630` | `2024-06-01` | Fourier transform infrared spectroscopy |
| Wavenumber quantity kind | `qudt` | `quantitykind:Wavenumber` | `2.1.40` | Wavenumber |
| Reciprocal centimetre | `ucum` | `cm-1` | `2.1` | reciprocal centimeter |
| Reciprocal centimetre (QUDT) | `qudt` | `unit:PER-CentiM` | `2.1.40` | Per Centimeter |
| Transmittance quantity kind | `qudt` | `quantitykind:Transmittance` | `2.1.40` | Transmittance |
| Absorbance quantity kind | `qudt` | `quantitykind:Absorbance` | `2.1.40` | Absorbance |
| Dimensionless ratio unit | `ucum` | `1` | `2.1` | unity |
| Blank sample role | `afo` | `AFR_0001122` | `2024-09` | blank role |
| Standard sample role | `afo` | `AFR_0001124` | `2024-09` | standard role |
| QC control sample role | `afo` | `AFR_0001123` | `2024-09` | control sample role |
| Reference sample role | `afo` | `AFR_0001125` | `2024-09` | reference sample role |
| Specimen sample role | `afo` | `AFR_0001119` | `2024-09` | sample role |
| Centroid MS spectrum | `psi-ms` | `MS:1000127` | `4.1.150` | centroid spectrum |
| Positive MS scan | `psi-ms` | `MS:1000130` | `4.1.150` | positive scan |
| Processing activity | `prov` | `prov:Activity` | `2013-04-30` | Activity |
| Endpoint-baseline band area | `local` | `local:endpoint-baseline-band-area` | `local` | Absorbance area above straight endpoint baseline |
