# Track features and analytes across runs with explicit correspondence evidence

`measure_correspondence()` links observed peaks, deconvolved components,
or ion features across multiple runs using explicit, recorded similarity
evidence (retention time or predicted retention time, peak width, UV/DAD
spectra, and polarity-specific MS spectra).

## Usage

``` r
measure_correspondence(
  observations,
  reference_standards = NULL,
  rt_sigma = 0.25,
  rt_max_diff = Inf,
  rt_weight = 1,
  width_weight = 0,
  uv_weight = NULL,
  ms_weight = NULL,
  min_uv_cosine = NULL,
  min_ms_cosine = NULL,
  mz_tol = 0.05,
  min_similarity = 0.65,
  ambiguity_margin = 0.05,
  cross_method_policy = c("require_evidence", "allow", "disallow"),
  assignment_revision = "corr-v1"
)

# S3 method for class 'measure_correspondence'
print(x, ...)

# S3 method for class 'measure_correspondence'
summary(object, ...)

# S3 method for class 'measure_correspondence'
tidy(
  x,
  type = c("assignments", "tracks", "edges", "matrix", "reference_matches", "history"),
  ...
)
```

## Arguments

- observations:

  Data frame with required columns:

  - `run_id`: Non-empty character run or injection identifier.

  - `feature_id`: Non-empty character feature identifier (unique within
    each `run_id`).

  - `location`: Finite numeric retention time (or axis coordinate).
    Optional columns:

  - `predicted_location`: Retention time projected onto a common axis,
    for example to correct drift between runs or to compare methods. Two
    observations are compared by `predicted_location` when both have a
    finite value, and by `location` otherwise. Reference standards are
    always compared by `location`.

  - `width`: Positive numeric peak width.

  - `area`, `height`: Numeric peak metrics (carried into tracks and the
    analyte-by-run matrix; area changes are never treated as proof of a
    different compound).

  - `uv_spectrum`: List-column of numeric vectors (same-length spectral
    profiles) or `measure_tbl`/data frames with `location` and `value`.

  - `ms_spectrum`: List-column of data frames with numeric `mz` and
    `intensity` columns.

  - `polarity`: Character polarity declaration (e.g., `"positive"`,
    `"negative"`, or `NA`). Opposite polarities are never matched.

  - `record_level`: One of `"observed_peak"` (default),
    `"deconvolved_component"`, `"ion_feature"`, `"putative_analyte"`, or
    `"confirmed_compound"`.

  - `method_id`, `detector_id`, `source_id`, `source_sha256`: Optional
    compatibility and provenance metadata.

- reference_standards:

  Optional data frame of reference standards kept strictly separate from
  automatic cross-run tracking. Required columns: `analyte_id`,
  `location`; optional columns: `analyte_name`, `uv_spectrum`,
  `ms_spectrum`, `polarity`, `method_id`, `rt_tolerance`.

- rt_sigma:

  Positive finite Gaussian scale for retention similarity
  `exp(-0.5 * (diff / rt_sigma)^2)`. Default `0.25`.

- rt_max_diff:

  Positive numeric hard gate on retention-time difference (default
  `Inf`, allowing spectral evidence to resolve elution-order swaps). Set
  a limit when each run has thousands of features. Without one, every
  feature is compared with all the features in every other run.

- rt_weight:

  Non-negative finite weight for retention similarity. Default `1.0`.

- width_weight:

  Non-negative finite weight for peak-width similarity
  (`1 - |w1 - w2| / max(w1, w2)`). Default `0.0`.

- uv_weight:

  Optional non-negative finite weight for UV/DAD spectral cosine
  similarity. Defaults to `2.0` when `uv_spectrum` is supplied, else
  `0.0`.

- ms_weight:

  Optional non-negative finite weight for polarity-matched MS spectral
  cosine similarity. Defaults to `2.0` when `ms_spectrum` is supplied,
  else `0.0`.

- min_uv_cosine:

  Optional hard minimum UV cosine similarity in `[0, 1]` required when
  both observations have UV spectra.

- min_ms_cosine:

  Optional hard minimum MS cosine similarity in `[0, 1]` required when
  both observations have MS spectra.

- mz_tol:

  Positive finite `m/z` matching tolerance for MS cosine similarity.
  Positive finite intensities are normalized by each spectrum's maximum,
  then candidate centroids within this tolerance are paired greedily
  one-to-one by descending normalized-intensity product, followed by
  increasing absolute `m/z` difference. Ties use centroid positions
  sorted by increasing `m/z` then decreasing intensity. The spectrum
  whose ordered (m/z, normalized intensity) pairs come first
  lexicographically supplies the first tie-break position. Default
  `0.05`.

- min_similarity:

  Minimum combined similarity in `(0, 1]` required to propose a
  correspondence edge. Default `0.65`.

- ambiguity_margin:

  Non-negative margin in `[0, 1]`. When a runner-up candidate in the
  same target run (or a same-run transitive bridge) falls within
  `ambiguity_margin` of the best score, the link is marked ambiguous
  rather than guessed. Default `0.05`.

- cross_method_policy:

  Compatibility policy when two observations have different non-missing
  `method_id` values: `"require_evidence"` (default: require shared
  spectral evidence or `predicted_location`), `"allow"`, or
  `"disallow"`.

- assignment_revision:

  Non-empty character identifier for this correspondence revision.
  Default `"corr-v1"`.

- x:

  A `measure_correspondence` object.

- ...:

  Additional arguments (unused).

- object:

  A `measure_correspondence` object.

- type:

  Table to extract: `"assignments"` (default), `"tracks"`, `"edges"`,
  `"matrix"`, `"reference_matches"`, or `"history"`.

## Value

A `measure_correspondence` S3 object with components:

- `assignments`: One row per observation with `track_id` (`NA` if
  unresolved), `assignment_status`, `record_level`, `analyte_label`,
  `reference_analyte_id`, `n_alternatives`, `conflict_flag`, and
  `assignment_revision`.

- `tracks`: One row per track summarizing `n_runs`, `mean_location`,
  `sd_location`, `analyte_label`, `is_unknown`, `record_level`,
  `reference_analyte_id`, and `assignment_revision`.

- `edges`: Candidate inter-run correspondence edges with the retention
  difference `rt_diff`, the column it compares (`rt_source`, either
  `"location"` or `"predicted_location"`), component similarities
  (`rt_sim`, `width_sim`, `uv_cosine`, `ms_cosine`), combined
  `similarity`, `edge_status`, and `evidence_note`.

- `matrix`: Complete analyte-by-run table (`track_id` x `run_id`) with
  `detection_status` (`"detected"` or `"missing"`), `feature_id`,
  `location`, `area`, `assignment_status`, and `n_alternatives`.

- `reference_matches`: Separate reference-standard matching evidence
  table.

- `history`: Non-destructive audit log of revision actions (empty on
  initial creation; populated by
  [`measure_correspondence_revise()`](https://jameshwade.github.io/measure/dev/reference/measure_correspondence_revise.md)).

- `method`: Named list of exact similarity weights, thresholds,
  compatibility rules, and revision metadata.

## Details

Similarity scores are heuristic matching metrics, not calibrated
probabilities of chemical identity. Observed peaks, deconvolved
components, ion features, putative analytes, and chemically confirmed
compounds remain distinct `record_level` states, and unknown components
are tracked as first-class objects (`track_id`).

Ambiguous competitions, same-run transitive bridges, split/merge
candidates, and polarity or method incompatibilities are explicitly
represented rather than silently forced into a single track.
Reference-standard matches are computed and stored separately from
automatic cross-run clustering.

## See also

[`measure_correspondence_revise()`](https://jameshwade.github.io/measure/dev/reference/measure_correspondence_revise.md),
[`measure_correspondence_quantify()`](https://jameshwade.github.io/measure/dev/reference/measure_correspondence_quantify.md),
[`measure_correspondence_peaks()`](https://jameshwade.github.io/measure/dev/reference/measure_correspondence_peaks.md),
[`measure_batch_integrals()`](https://jameshwade.github.io/measure/dev/reference/measure_batch_integrals.md)

## Examples

``` r
# Two runs with an elution-order swap resolved by UV spectra and one missing peak
s_a <- c(0.1, 0.9, 0.4, 0.1)
s_b <- c(0.1, 0.2, 0.9, 0.5)
s_c <- c(0.8, 0.3, 0.1, 0.1)
obs <- tibble::tibble(
  run_id = c("R1", "R1", "R1", "R2", "R2"),
  feature_id = c("F1", "F2", "F3", "F1", "F2"),
  location = c(4.0, 5.2, 7.0, 5.3, 4.1),
  area = c(100, 200, 150, 95, 210),
  uv_spectrum = list(s_a, s_b, s_c, s_a, s_b)
)
corr <- measure_correspondence(obs, rt_sigma = 2.0, min_uv_cosine = 0.95)
corr
#> <measure_correspondence>
#>   Revision: corr-v1 (runs = 2, observations = 5)
#>   Tracks: 3 (confirmed = 0, unresolved observations = 0)
#>   Evidence weights: rt=1, width=0, uv=2, ms=0 (min_sim=0.65)
tidy(corr, type = "matrix")
#> # A tibble: 6 × 12
#>   track_id analyte_label reference_analyte_id record_level  run_id
#>   <chr>    <chr>         <chr>                <chr>         <chr> 
#> 1 TRK-001  TRK-001       NA                   observed_peak R1    
#> 2 TRK-001  TRK-001       NA                   observed_peak R2    
#> 3 TRK-002  TRK-002       NA                   observed_peak R1    
#> 4 TRK-002  TRK-002       NA                   observed_peak R2    
#> 5 TRK-003  TRK-003       NA                   observed_peak R1    
#> 6 TRK-003  TRK-003       NA                   observed_peak R2    
#> # ℹ 7 more variables: detection_status <chr>, feature_id <chr>, location <dbl>,
#> #   area <dbl>, assignment_status <chr>, n_alternatives <int>,
#> #   assignment_revision <chr>
```
