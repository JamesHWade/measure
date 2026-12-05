# Revise a correspondence graph under a new assignment revision

`measure_correspondence_revise()` applies curated assignments, chemical
confirmations, track splits, track merges, or unassignments without
mutating or erasing prior revisions. Every changed observation is logged
in `history` alongside `revision`, `parent_revision`, `action`, and
`reason`.

## Usage

``` r
measure_correspondence_revise(
  correspondence,
  action = c("assign", "confirm", "split", "merge", "unassign"),
  revision,
  run_ids = NULL,
  feature_ids = NULL,
  track_id = NULL,
  target_track_id = NULL,
  analyte_label = NULL,
  record_level = NULL,
  reason = NULL
)
```

## Arguments

- correspondence:

  A `measure_correspondence` object from
  [`measure_correspondence()`](https://jameshwade.github.io/measure/dev/reference/measure_correspondence.md).

- action:

  Revision operation:

  - `"assign"`: Assign specified `(run_id, feature_id)` observation(s)
    to `track_id` (enforcing at most one feature per `run_id` in the
    track).

  - `"confirm"`: Annotate `track_id` with `analyte_label` and update
    `record_level` (defaults to `"confirmed_compound"`).

  - `"split"`: Move specified `(run_id, feature_id)` observation(s) out
    of `track_id` into `target_track_id` (auto-generated when `NULL`).

  - `"merge"`: Merge `track_id` into `target_track_id` (errors if both
    tracks already contain a feature from the same `run_id`).

  - `"unassign"`: Set specified `(run_id, feature_id)` observation(s) to
    `track_id = NA_character_` and
    `assignment_status = "unresolved_manual"`.

- revision:

  Single non-empty string naming the new revision (must differ from the
  current `assignment_revision`).

- run_ids:

  Character vector of run IDs identifying target observations for
  `"assign"`, `"split"`, and `"unassign"`.

- feature_ids:

  Character vector of feature IDs paired with `run_ids`.

- track_id:

  Track ID operated on (required for `"assign"`, `"confirm"`, `"split"`,
  `"merge"`).

- target_track_id:

  Destination track ID for `"merge"` (required) or `"split"` (optional;
  auto-generated when `NULL`).

- analyte_label:

  Optional human-readable analyte label for `"confirm"` (or `"split"`).

- record_level:

  Optional `record_level` value (`"observed_peak"`,
  `"deconvolved_component"`, `"ion_feature"`, `"putative_analyte"`, or
  `"confirmed_compound"`). Defaults to `"confirmed_compound"` for
  `"confirm"`.

- reason:

  Optional single string explaining why the revision was made.

## Value

Updated `measure_correspondence` object with incremented
`assignment_revision`, rebuilt `tracks` and `matrix`, and appended
`history`.

## See also

[`measure_correspondence()`](https://jameshwade.github.io/measure/dev/reference/measure_correspondence.md)
