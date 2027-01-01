# wireframe Association Schema (v0.1)

This specification defines the companion association file used with a
wireframe data dictionary (`canonical-schema.md`) to share a compact,
reviewable statistical description of a dataset without sharing raw rows.
The companion file is extracted from data by `gen_assoc()`; it can also be
hand-edited against this schema.

Phase 4a supports one table per companion file and the marginal types listed
below. Later phases extend the schema to multi-table derived data, survey
design, spatial data, survival/cohort data, network analysis and richer
messiness profiles.

## File format

- UTF-8 YAML (JSON is compatible), conventionally `*.assoc.yaml` or
  `generation.yaml`.
- `schema_version` is `"0.1"`.
- Variable references are names from the matching dictionary table; the
  companion file records marginal `type` for validation but does not duplicate
  labels, options, constraints or skip logic from the dictionary.
- The file stores aggregate statistical summaries only (no raw rows or
  free-text values). Category probabilities and quantiles can still disclose
  small cells or extreme values, especially for small datasets; privacy review
  is explicit and user-driven, with no automatic thresholds or coarsening.
- Quote string codes that YAML 1.1 would parse as booleans or numbers (for
  example `'yes'`, `'no'`, `'true'`, `'01'`). Unquoted `yes`/`no` are read as
  strings for `select_one` codes, but quoting is the portable convention.

## Top-level structure

```yaml
schema_version: "0.1"
meta:
  generator: wireframe
  generator_version: "0.0.0.9000"
  source_format: data.frame
tables:
  main:
    marginals: [...]
    associations: [...]
privacy:
  sanitised: false
  audit: []
```

| Field | Type | Required | Description |
| :--- | :--- | :--- | :--- |
| `schema_version` | string | Yes | Schema version (`"0.1"`). |
| `meta` | object | No | Producer metadata (`generator`, `generator_version`, `source_format`). |
| `tables` | object | Yes | Non-empty named mapping of table name to table entry. Phase 4a has one table. |
| `privacy` | object | Yes | Review/audit state (`sanitised`, `audit`). |

## Table entry

Each table entry has `marginals` and `associations`.

### `marginals`

One record per supported variable (the example uses a shortened quantile grid
for brevity; the default grid is `seq(0, 1, by = 0.05)`):

```yaml
- name: age
  type: integer
  missing_rate: 0.0
  quantiles:
    probs: [0, 0.25, 0.5, 0.75, 1]
    values: [1, 18, 30, 45, 90]

- name: sex
  type: select_one
  missing_rate: 0.0
  categories:
    - {code: f, probability: 0.52}
    - {code: m, probability: 0.48}
```

| Field | Type | Description |
| :--- | :--- | :--- |
| `name` | string | Dictionary variable name. |
| `type` | string | One of `integer`, `decimal`, `date`, `datetime`, `boolean`, `select_one` (must match the dictionary). |
| `missing_rate` | number in `[0, 1]` | Share of missing values among rows where the variable is eligible under the dictionary's `relevant` rule (structural skip NAs are not double-counted as random missingness). |
| `categories` | array | Required for `boolean`/`select_one`: ordered `{code, probability}` records with positive probabilities summing to 1. Boolean codes are exactly `"true"`/`"false"`. |
| `quantiles` | object | Required for `integer`/`decimal`/`date`/`datetime`: `probs` (strictly increasing in `[0, 1]`, length >= 2) and matching non-decreasing `values` (numbers, or ISO `YYYY-MM-DD` / `YYYY-MM-DDTHH:MM:SS` strings). Generation interpolates linearly between grid points and extrapolates tails using the edge segments, then clamps to dictionary `min`/`max` when present. |

`text`, `select_multiple`, `geopoint`, `unique = TRUE`, already-sanitised
variables, and all-NA variables are omitted from the companion file; the
dictionary handles them independently. Quantile marginals are compact
summaries: low-cardinality discrete or multimodal distributions may need a
denser `quantile_probs` grid (later versions may add explicit PMF support).

### `associations`

Pairwise association records (symmetric latent correlations; `from`/`to` are
stored in dictionary order and reversed duplicate pairs are rejected):

```yaml
- from: age
  to: hospitalised
  latent_correlation: 0.35
  measure: correlation_ratio
  estimate: 0.45
- from: exposure
  to: hospitalised
  latent_correlation: 0.30
  measure: odds_ratio
  estimate: 2.1
```

| Field | Type | Required | Description |
| :--- | :--- | :--- | :--- |
| `from` / `to` | string | Yes | Marginal variable names; must differ and exist in `marginals`. |
| `latent_correlation` | number in `[-1, 1]` | Yes | Calibrated Gaussian-copula latent correlation used by `gen_data()`. |
| `measure` | string | No | Readable target measure: `odds_ratio`, `spearman`, `cramers_v`, or `correlation_ratio`. |
| `estimate` | number | No | Value of `measure` in the source data (a target summary, not used directly for sampling). |

Pairs with fewer than two complete observations or zero variance are omitted.
For binary pairs, the stored `odds_ratio` uses the first stored category of
each variable as the reference level. `select_one` categories are ordered by
dictionary `option_order` in the latent Gaussian representation, so nominal
codes without a meaningful order should document that ordering or wait for
nominal association support in a later phase.

## Privacy block

```yaml
privacy:
  sanitised: false
  audit:
    - table: main
      name: phone
      action: sanitised_assoc
      detail: "Removed marginal; removed 4 association(s)"
```

- `sanitised` is `false` until `apply_assoc_sanitisation()` is applied.
- `audit` records `table`, `name`, `action`, and `detail` per removal.
- Phase 4a applies no default cell-count floor, coarsening, predictor cap or
  silent suppression; privacy review is explicit via
  `suggest_assoc_sanitisation()` / `apply_assoc_sanitisation()`.

## Generation semantics

Pairwise latent correlations are projected to a positive-definite correlation
matrix during `gen_assoc()` before writing (preserving omitted pair entries at
zero and scaling stored correlations to a maximum absolute value of 0.99), so
the stored values form a valid joint matrix. `gen_data(dict, assoc = ...)`
samples correlated latent standard normals using that matrix (projecting
hand-edited or externally produced files if needed), maps them back through
each target marginal, applies per-variable missingness from association
marginals for matched non-`required`/non-`unique` variables (overriding the
`missing_rate` argument for those columns), applies `relevant` skip logic,
and enforces `constraint` rules. Constraint retries redraw constrained
association-backed variables conditionally on the other latent variables
where possible. Unsupported or omitted variables are generated using the
dictionary's standard independent rules. This reproduces target marginals and
pairwise/multivariable associations without hand-supplied coefficients.

### Performance notes

Binary-binary latent correlations are calibrated numerically using
bivariate-normal integration and root finding, so extraction cost grows
quadratically with the number of binary variables. In our development
environment a 300-row dataset with 20 binary variables (190 pairs) extracted
in roughly 0.1 seconds; wider binary forms will take longer. Later versions
may consider faster bivariate-normal approximations, caching or vectorised
calibration.

## Later phases and roadmap

The following are intentionally out of scope for Phase 4a and need further
schema work; they are tracked in the wireframe roadmap issue (#9):

- **Derived/linked tables** (line list + reconciled aggregates + lab): cross-table
  dependencies, parent-determined row counts, aggregation rules and small-cell
  privacy.
- **Survey designs** (clusters, strata, weights, ICC): design variables change
  what marginal and association targets mean.
- **Spatial data** (points/polygons/rasters, CRS): geometries, neighbour
  structure, spatial autocorrelation, location and link privacy.
- **Survival/cohort data:** entry/exit times, time-varying covariates,
  censoring, competing risks and delay distributions; baseline hazards and HRs
  rather than only cross-sectional associations.
- **Network analysis:** node/edge tables, non-independent dyadic observations,
  topology targets (degree, reciprocity, transitivity, community structure),
  temporal/weighted graphs and graph-specific privacy risks.
- **Richer messiness profiles:** duplicates, miscoding, date inversions,
  outliers and missingness mechanisms, and their interaction with constraints
  and calibration order.
- **Optional `simulist` integration:** domain-specific outbreak parameters
  (branching process, delays, age-stratified risks, right truncation).
- **Cross-language conformance:** shared fixtures for future Python/Julia
  implementations.
