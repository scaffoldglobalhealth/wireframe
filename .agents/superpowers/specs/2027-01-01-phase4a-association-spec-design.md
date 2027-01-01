# Phase 4a Association Spec Design (Issue #9)

**Date:** 2027-01-01
**Status:** Approved for planning

## Intent

Add the first Layer 2 slice: a data-extracted companion association file for a
single canonical dictionary, plus `gen_data(dict, assoc = ...)` calibrated
generation. Data owners run `gen_dict()` + `gen_assoc()` on their data and share
only the dictionary and association files; a recipient uses `gen_data()` to
recreate a statistically similar dataset without receiving raw rows.

The workflow is extraction-first: users should not hand-author structural
coefficients. The schema is documented and validated so hand-authored YAML is
possible, but `gen_assoc()` is the primary producer.

## Goals

- Add one versioned, language-neutral YAML schema (`assoc` schema v0.1) with a
  JSON Schema and example, anchored to dictionary `table`/`name` references.
- Implement `gen_assoc(x, dict, ...)` to extract:
  - per-variable marginals (categorical probabilities or numeric/date quantile
    summaries, plus missingness rates);
  - pairwise latent associations calibrated to empirical associations, with
    readable target measures (e.g. odds ratio for binary pairs, Spearman for
    numeric pairs);
  - a privacy block reserved for review/audit state.
- Implement separate `suggest_assoc_sanitisation()` /
  `apply_assoc_sanitisation()` functions returning numbered review tables and
  audit rows with the same shape/feel as `suggest_sanitisation()` /
  `apply_sanitisation()`.
- Implement `read_assoc()` / `write_assoc()` for YAML round-tripping and
  validation.
- Wire `gen_data(dict, assoc = ...)` to generate calibrated single-table data
  from a `<wireframe_assoc>`, while preserving all existing dictionary rules,
  labels, language, seeding and `assoc = NULL` behaviour.
- Add a single-table line-list-style fixture, tests and docs for the two-file
  workflow and later phases.

## Non-Goals (Phase 4a)

- Multi-table association files, derived/reconciled tables, foreign-key
  calibration.
- Survey design (clusters/strata/weights/ICC), spatial data, survival/cohort
  models, network analysis and competing risks.
- Rich messiness profiles (duplicates, miscoding, date inversions, outliers,
  missingness mechanisms beyond per-variable MCAR missingness).
- Hand-authoring helpers beyond the documented schema/validator.
- Optional `simulist` integration.
- Automatic small-cell thresholds, coarsening, predictor caps or silent
  suppression. Sparse cells are not automatically dropped or suggested for
  removal; users decide via explicit privacy review.

These later phases and their association-file complications (including network
analysis) are documented in issue #9 and must be summarised in the docs.

## Constraints

- R >= 3.6; lean dependencies. `yaml (>= 2.1.19)` is an Import used for association I/O and data-dict adapters.
- All new output must pass existing dictionary validation and contain no raw
  row values/PII.
- Existing tests and `gen_data(dict)` output/behaviour must remain unchanged.
- Keep the implementation small, plain and consistent with existing helpers.

## Why a new companion schema

No existing schema covers the Phase 4a companion file without cloning
irrelevant structure or missing required meaning:

- **simspec** (closest overall) is a full standalone dataset spec: it
  duplicates the dictionary schema, requires storage/logical/source blocks for
  every column, uses SQL/DuckDB expressions, assumes a k-threshold/coarsening
  privacy model, and has no directed target effects (OR/RR) or calibrated
  association parameters. Adopting it would still need wireframe-specific
  extensions for our core data.
- **Generative Metadata Format (GMF) / metasyn** is closest for per-variable
  distribution metadata and auditable provenance, but is univariate-first
  (metasyn intentionally omits multivariate relations by default), has no
  pairwise effect targets/latent correlations, no external dictionary
  references, and no suggest/apply privacy audit workflow.
- **SDV Metadata JSON**, **data-dict.yaml**, **Frictionless Table Schema /
  Data Package** and **ODCS** describe schema/relationships/contracts, not
  extracted marginals, calibrated associations or privacy review state.
- **dagitty**, **simstudy**, **simDAG**, **simcausal** and similar tools use
  code-level objects or DAG/expression syntax; they do not provide a
  dictionary-anchored, language-neutral two-file schema with privacy review.

We therefore keep one small, versioned wireframe-specific companion schema,
borrowing concepts (versioning, privacy audit, distribution summaries,
readable edge records) from these projects. Future export/mapping to simspec,
Frictionless/ODCS or GMF can be added without changing the canonical wireframe
format.

## Approaches Considered

1. **Parametric conditional regressions / structural equations per variable.**
   Fit a regression for each outcome conditioned on predictors and store
   coefficients. Rejected for Phase 4a: requires choosing/inferring an
   outcome/order and handling every type (multi-category, dates, counts) with
   many model families; more complexity and overfitting/privacy surface before
   the basic workflow exists.
2. **Empirical conditional probability tables / cell resampling.** Store
   conditional distributions or resample cells. Rejected: sparse cells and
   privacy/variance issues, large files, and directly conflicts with the
   decision not to impose cell thresholds.
3. **Gaussian copula with rank/quantile marginals and extracted latent
   correlations (chosen).** Store target marginals (category probabilities or
   quantile summaries) and pairwise latent correlations estimated from data;
   `gen_data()` samples correlated latent normals, maps them back through the
   target marginals, then applies dictionary skip logic/constraints. Handles
   mixed scalar types uniformly, preserves marginals, captures pairwise and
   induced multivariable associations, is dependency-free and language-neutral.
   Binary-binary pairs use an exact polychoric-style calibration; continuous
   pairs use rank-normal scores; mixed/categorical pairs use interval normal
   scores with attenuation correction.
4. **Sequential chain of univariate conditional models in dictionary order.**
   Rejected: still needs per-type modelling and can overfit; copula is simpler
   and symmetric, with room to add DAG/conditional models in later phases.
5. **Privacy API: separate exported functions (chosen) vs S3 generics on the
   existing dictionary functions.** Separate functions keep documentation and
   table shapes clear now; similar table/audit columns allow merging later.

## Decisions

### Companion file schema v0.1

YAML/JSON-compatible structure, one companion file with a single schema version:

```yaml
schema_version: "0.1"
meta:
  generator: wireframe
  generator_version: "0.0.0.9000"
  source_format: data.frame
tables:
  main:
    marginals:
      - name: sex
        type: select_one
        missing_rate: 0.0
        categories:
          - {code: female, probability: 0.52}
          - {code: male, probability: 0.48}
      - name: age
        type: integer
        missing_rate: 0.01
        quantiles:
          probs: [0, 0.05, 0.25, 0.5, 0.75, 0.95, 1]
          values: [1, 5, 18, 30, 45, 65, 90]
    associations:
      - from: age
        to: hospitalised
        latent_correlation: 0.31
        measure: odds_ratio
        estimate: 1.8
privacy:
  sanitised: false
  audit: []
```

- `tables` is a named map (Phase 4a supports one table).
- Supported marginal types: `integer`, `decimal`, `date`, `datetime`,
  `boolean`, `select_one`. `text`, `select_multiple`, `geopoint` and
  `unique = TRUE` variables are omitted from the companion file (dictionary
  generation handles them independently).
- `categories` stores ordered `code`/`probability` records; boolean codes are
  `"true"`/`"false"`. For continuous/date/datetime variables, `quantiles`
  stores a probability grid and values (numbers, or ISO strings for dates).
  Default grid: `seq(0, 1, by = 0.05)`; configurable via
  `gen_assoc(..., quantile_probs =)`. Custom interior grids extrapolate tails.
- `associations` stores directed pair records in dictionary order with
  `from`, `to`, `latent_correlation`, optional `measure`/`estimate`. Target
  measures:
  - binary/binary: `odds_ratio` (Haldane-Anscombe 0.5 correction only when a
    zero cell occurs);
  - numeric/date–numeric/date: `spearman`;
  - categorical/categorical (non-binary): `cramers_v`;
  - mixed numeric–categorical: `correlation_ratio`.
- No raw rows, count matrices or free text are stored. Margin/association
  summaries are statistical releases and may still disclose small cells or
  extremes; privacy review is user-driven with no automatic thresholds.
- `privacy` stores `sanitised` (logical) and `audit` (list of rows with
  `table`, `name`, `action`, `detail`). No threshold settings are applied or
  stored by default.

### Extraction (`gen_assoc`)

- Signature: `gen_assoc(x, dict, quantile_probs = seq(0, 1, by = 0.05))`.
- Requires a data frame `x` and a single-table `<wireframe_dict>`; errors clearly
  for multi-table lists/dictionaries and missing variables.
- Supported variables are those in the dictionary table with supported types
  and `unique != TRUE`. Values are coerced according to dictionary type
  (option codes for select_one; logical for boolean; Date/POSIXct/numeric for
  others). Unknown option codes error with a clear message.
- Marginals: non-missing proportions per category or `stats::quantile()` over
  the default probability grid; `missing_rate` is computed among rows eligible
  under the dictionary `relevant` rule.
- Latent correlations:
  - continuous/date/datetime -> van der Waerden normal scores
    `qnorm((rank - 0.5) / n_obs)`;
  - categorical/boolean -> latent interval normal score
    `(dnorm(a) - dnorm(b)) / p` using target cumulative probabilities
    (thresholds `qnorm(cumsum(p))`);
  - pair estimate uses complete rows: correlation of scores for
    continuous-continuous, attenuation correction for mixed continuous-categorical
    pairs, exact bivariate-normal polychoric calibration for binary-binary
    pairs, and variance-corrected interval-score correlation for multi-level
    categorical pairs, clamped to `[-0.99, 0.99]`;
  - pairs with <2 complete rows or zero variance are omitted;
  - reconstruct the symmetric correlation matrix and project stored pairs
    to a positive-definite correlation matrix while preserving omitted pairs
    at zero; `gen_data()` re-projects hand-authored files if needed.
- Return a `<wireframe_assoc>` S3 list with `schema_version`, `meta`, `tables`
  (with `marginals` and `associations` tibbles), and `privacy`.

### Privacy review split

- `suggest_assoc_sanitisation(assoc, dict, terms = NULL)` returns a numbered
  tibble with columns `id`, `table`, `name`, `reason`, `note`, matching the
  dictionary suggestion shape. It uses the existing dictionary suggestion
  heuristics (`suggest_sanitisation(dict, terms)`) restricted to variables
  present in the association file; no cell-count/coarsening thresholds are
  added. `note` summarises association-file components (for example marginal
  and number of associations).
- `apply_assoc_sanitisation(assoc, vars, table = NULL)` accepts a character
  vector or dataframe with `table`/`name` like `apply_sanitisation()`, removes
  the selected variables' marginals and incident associations, appends
  `action = "sanitised_assoc"` audit rows, sets `privacy$sanitised = TRUE`,
  and returns the updated association object.
- `gen_assoc()` itself performs clean extraction only; it does not silently
  apply privacy decisions.

### I/O and validation

- `write_assoc(assoc, path)` / `read_assoc(path)` convert between the S3 object
  and YAML wire format, requiring the `yaml` package. Validation checks schema
  version, required fields, probabilities summing to 1, quantile ordering,
  association references and correlation bounds; dictionary compatibility is
  checked when a `dict` is available.
- Exported API: `gen_assoc`, `suggest_assoc_sanitisation`,
  `apply_assoc_sanitisation`, `read_assoc`, `write_assoc`; update `gen_data()`
  docs and NAMESPACE/man pages.

### Generation (`gen_data` integration)

- `assoc` accepts a `<wireframe_assoc>` object (read from a path first with
  `read_assoc()`). Non-`NULL` `assoc` requires a single-table dictionary;
  multi-table association specs error clearly in Phase 4a.
- For variables with marginal targets, sample one correlated latent normal
  matrix using the projected correlation matrix, then map through the target
  marginals:
  - categorical/boolean: thresholds on `pnorm(z)` using stored probabilities;
  - numeric/date/datetime: piecewise-linear inverse quantile interpolation on
    the stored grid, rounded for integer/date, clamped to dictionary
    `min`/`max` when present.
- Variables without marginal targets (unsupported types or `unique = TRUE`) use
  the existing independent `draw_column()` logic, preserving unique IDs and
  dictionary bounds.
- Apply per-variable missingness: association marginal `missing_rate` for
  matched variables when non-`required`/non-`unique`; existing `missing_rate`
  fallback otherwise.
- Apply existing `relevant` skip logic and `constraint` retry handling in
  topological order; preserve `lang`, `labelled`, `seed` RNG-state restoration,
  and return a single tibble.
- `assoc = NULL` follows the existing code path unchanged.
- "Calibration" means the extracted latent correlations and marginals are the
  calibrated generation targets: `gen_assoc()` solves latent correlations to
  match observed pairwise effects, and `gen_data()` samples from that calibrated
  copula. Tests verify recovered marginals and target effects within documented
  tolerances at adequate n.

### Docs and tests

- `spec/assoc-schema.md`, `spec/assoc-schema.json`, example YAML; sync into
  `docs/spec/` and add a navbar specification entry.
- Docs/vignette section for the two-file workflow and the Phase 4a limits;
  mention later phases and complications, including network analysis, without
  claiming support.
- Tests: extraction marginals/probabilities, latent correlation/OR recovery,
  privacy suggest/apply, YAML round-trip, invalid inputs/validation, `gen_data`
  marginal/association recovery, skip logic/constraints, seed determinism, and
  `assoc = NULL` regression checks.

## Left to the Builder

- Final helper names and internal layout (e.g. `R/assoc.R`, `R/assoc_io.R`) and
  exact test tolerance values.
- Doc wording and where the workflow example sits relative to
  `docs/articles/getting-started.qmd`.
- Any small refactors needed in `R/gen_data.R` to share scaling/label helpers
  without changing existing behaviour.
