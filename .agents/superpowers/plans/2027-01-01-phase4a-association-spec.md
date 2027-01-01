# Phase 4a Association Spec Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Add a data-extracted companion association file (schema + `gen_assoc()` + privacy review + YAML I/O) and calibrated `gen_data(dict, assoc = ...)` generation for single-table dictionaries.

**Architecture:** A `<wireframe_assoc>` S3 list stores per-table marginal summaries and directed pair associations with calibrated Gaussian-copula latent correlations. `gen_assoc()` extracts and calibrates these from data + dictionary; privacy review is a separate suggest/apply pass; `gen_data()` samples correlated latent normals from the stored correlation matrix, maps back through target marginals, and then reuses existing dictionary skip-logic/constraint/label handling.

**Tech Stack:** R (>= 3.6), existing Imports (`tibble`, `dplyr`, `stats`, `tools`, `utils`), existing `Suggests` (`yaml` for association I/O, `testthat`), testthat 3e. No new dependencies.

**Spec:** `.agents/superpowers/specs/2027-01-01-phase4a-association-spec-design.md`

## Global Constraints

- R >= 3.6; no new hard dependencies; load `yaml` with `require_pkg("yaml", ...)`.
- Do not commit changes unless asked.
- No raw row values, free text, or PII in association outputs.
- No hard-coded/default small-cell thresholds, coarsening, predictor caps, or silent dropping.
- Existing `gen_data(dict, assoc = NULL)` behaviour, return shape, labels, and RNG-state restoration must stay unchanged.
- Phase 4a is single-table only: non-`NULL` `assoc` with a multi-table dictionary errors clearly.
- New exported functions: `gen_assoc`, `suggest_assoc_sanitisation`, `apply_assoc_sanitisation`, `read_assoc`, `write_assoc`.

## Review Focus

- `gen_data(dict, assoc)` with `required`/`unique`, `relevant`, `constraint`, `lang`, `labelled`, and `seed` must preserve all dictionary semantics while adding calibrated associations.
- `gen_data(dict)` with `assoc = NULL` must be unchanged, including deterministic output and caller RNG-state restoration.
- `gen_assoc()` must handle missing values, constant/tiny columns, and small complete-pair counts without errors/NaNs or non-positive-definite matrices; it must omit unsupported/unique variables and store no raw row values.
- `read_assoc()`/`write_assoc()` must round-trip date/datetime quantile strings, boolean categories, optional `measure`/`estimate`, and privacy audit rows; malformed/incompatible files must error clearly.
- Privacy review must not add hidden threshold suggestions; `apply_assoc_sanitisation()` must remove selected marginals/incident associations, append audit rows, and leave unrelated entries intact.

---

### Task 1: Association Object, Validation, and YAML I/O

**Files:**
- Create: `R/assoc.R`
- Create: `R/assoc_io.R`
- Create: `tests/testthat/helper-assoc.R`
- Create: `tests/testthat/test-assoc.R`

**Interfaces:**
- Consumes: `dict_meta()`, `require_pkg()`, `validate_dict()`
- Produces:
  - `new_wireframe_assoc(tables = list(), meta = list(), privacy = list())` -> list class `c("wireframe_assoc", "list")` with fields `schema_version = "0.1"`, `meta`, `tables`, `privacy`; each table entry has tibbles `marginals` (`name`, `type`, `missing_rate`, `categories`, `quantiles`) and `associations` (`from`, `to`, `latent_correlation`, `measure`, `estimate`); `privacy` has `sanitised = FALSE` and `audit` tibble (`table`, `name`, `action`, `detail`).
  - `validate_assoc(assoc, dict = NULL, error = TRUE)` internal validator (returns invisible assoc when valid, or `list(valid, errors)` when `error = FALSE`).
  - `read_assoc(path)` -> `<wireframe_assoc>`; `write_assoc(assoc, path)` -> `invisible(path)` (requires `{yaml}`).

- [ ] **Step 1: Create deterministic test fixtures in `tests/testthat/helper-assoc.R`**

  Add helpers:
  - `assoc_with_seed(seed, expr)` preserves `.Random.seed` in `.GlobalEnv` around `set.seed(seed); force(expr)`.
  - `assoc_test_dict()` returns a single-table `new_wireframe_dict()` with:
    - `case_id` (`text`, `unique = TRUE`, `required = TRUE`)
    - `age` (`integer`, `min = "0"`, `max = "90"`, `required = TRUE`)
    - `sex` (`select_one`, choices `c("f", "m")`, `required = TRUE`)
    - `exposure` (`boolean`, `required = TRUE`)
    - `hospitalised` (`boolean`)
    - `onset` (`date`, `min = "2025-01-01"`, `max = "2025-12-31"`)
    - `pregnant` (`select_one`, choices `c("yes", "no")`, `relevant = "sex == 'f'"`)
    - `phone` (`select_one`, choices `c("yes", "no")`) for privacy heuristic tests
    - `notes` (`text`, unsupported for assoc extraction)
  - `assoc_test_data(n = 600L, seed = 101L)` returns a tibble of those columns using a deterministic
    latent-variable construction where `age` drives `exposure`/`hospitalised` (positive
    associations), `sex` is roughly 50/50, dates span 2025, `notes` are free text, and `case_id`
    is unique. `pregnant` is `yes` only where `sex == "f"` and `NA` otherwise.
  - `assoc_test_marginals()`/`assoc_test_assoc()`/`assoc_test_object()` return a small valid
    `<wireframe_assoc>` for I/O and generation tests.

- [ ] **Step 2: Write failing tests in `tests/testthat/test-assoc.R`**

  Tests:
  - `new_wireframe_assoc()` has class, `schema_version == "0.1"`, default `privacy$sanitised == FALSE`, audit tibble columns.
  - `validate_assoc()` accepts `assoc_test_object()`; with `error = FALSE` returns `valid = TRUE`.
  - Validation errors (regex on message):
    - unsupported `schema_version` (`"Unsupported association schema version"`)
    - probabilities not summing to 1 (`"probabilities must sum to 1"`)
    - quantile `probs` not strictly increasing or values length mismatch (`"quantile"`)
    - `latent_correlation` outside `[-1, 1]` (`"latent_correlation"`)
    - duplicate marginal names (`"Duplicate"`)
    - association referencing unknown variable (`"Unknown variable"`)
    - `dict` compatibility: unknown/mistyped marginal name or association ref (`"dictionary"` or `"Unknown variable"`).
  - `write_assoc()`/`read_assoc()` round-trip (skip if `yaml` absent): write valid object to temp `.yaml`, read back, `expect_equal(read, original)` (or equal after normalising tibble row order/attributes), including date quantiles (`"2025-01-01"`), boolean categories (`"true"`/`"false"`), optional NA `measure`/`estimate`, and a privacy audit row.
  - `read_assoc()` errors for missing file and malformed/invalid YAML; `write_assoc()` validates first.
  - YAML text contains no raw data values beyond stored summary fields (e.g. fixture `notes` string not present).

- [ ] **Step 3: Run tests to verify failure**

  Run: `Rscript -e 'testthat::test_local(filter = "assoc", reporter = "summary")'`
  Expected: FAIL (functions not found).

- [ ] **Step 4: Implement `R/assoc.R` constructor/validator and `R/assoc_io.R`**

  - `new_wireframe_assoc()` fills default metadata (`generator = "wireframe"`,
    `source_format = NA_character_`, etc.), ensures table entries have standard tibble columns,
    and sets class `c("wireframe_assoc", "list")`.
  - `validate_assoc()` checks: list/class minimally, schema version `"0.1"`, named table entries with
    valid marginals/associations tibbles, supported types (`integer`, `decimal`, `date`, `datetime`,
    `boolean`, `select_one`), unique marginal names per table, `missing_rate` in `[0, 1]`,
    categorical probabilities `> 0` and summing to `1` within `1e-6` with non-empty codes,
    quantile `probs` strictly increasing within `[0, 1]`, matching `values` length, finite numeric or
    ISO date/datetime character values, association `from`/`to` existing in marginals and distinct,
    no duplicate unordered pairs, `latent_correlation` finite in `[-1, 1]`, optional numeric
    `measure`/`estimate`; if `dict` supplied, check single table/name/type consistency.
  - `assoc_to_wire()`/`assoc_from_wire()` convert tibble/list-columns to plain YAML maps/lists and
    back. `write_assoc()`/`read_assoc()` use `require_pkg("yaml", ...)`, validate, and write/read
    via `yaml::write_yaml()`/`yaml::read_yaml()`. Errors for missing paths/invalid objects are clear.

- [ ] **Step 5: Run tests to verify they pass**

  Run: `Rscript -e 'testthat::test_local(filter = "assoc", reporter = "summary")'`
  Expected: PASS.

---

### Task 2: `gen_assoc()` Extraction

**Files:**
- Modify: `R/assoc.R`
- Modify: `tests/testthat/test-assoc.R`

**Interfaces:**
- Consumes: Task 1 object/validator; dictionary helpers `parse_bound_value()`, option helpers.
- Produces: `gen_assoc(x, dict, quantile_probs = c(0, 0.05, 0.25, 0.5, 0.75, 0.95, 1))` -> `<wireframe_assoc>` with single table entry; helper functions `assoc_supported_row()`, `assoc_marginal()`, `assoc_scores()`, `assoc_latent_correlation()`, `assoc_nearest_pd()`.

- [ ] **Step 1: Write failing extraction tests in `tests/testthat/test-assoc.R`**

  Using `assoc_test_dict()` + `assoc_test_data()`:
  - `gen_assoc(df, d)` returns `<wireframe_assoc>`, `schema_version == "0.1"`, `names(a$tables) == "main"`, `validate_assoc(a, d)` passes.
  - Supported marginals include `age`, `sex`, `exposure`, `hospitalised`, `onset`, `pregnant`, `phone`; `case_id` (unique text) and `notes` (text) are absent from marginals and associations; no `notes` text appears in serialized output.
  - `sex` categories probabilities match `table(df$sex)/sum(!is.na(df$sex))` and sum to 1; `age` quantile values match `as.numeric(stats::quantile(df$age, probs, na.rm = TRUE))`; `missing_rate` values match `mean(is.na(df$col))`.
  - Associations cover unordered pairs of supported variables with ≥2 complete observations; all `from`/`to` exist in marginals; `latent_correlation` in `[-1, 1]`; age–exposure and age–hospitalised latent correlations are positive; binary-binary pairs have `measure == "odds_ratio"` and numeric estimate; numeric-numeric pairs have `measure == "spearman"`.
  - Deterministic: two calls on the same data give identical objects.
  - Errors: multi-table dict (`"single-table"`), missing column in `x`, unknown select_one code, invalid `quantile_probs` (non-numeric, length < 2, out of `[0,1]`, not strictly increasing).
  - Robustness: data with all-NA/constant columns and tiny n produce finite correlations (0 where undefined) and a valid object; `assoc_nearest_pd()` returns a symmetric correlation matrix with unit diagonal and non-negative eigenvalues for an indefinite 3x3 input.

- [ ] **Step 2: Run tests to verify failure**

  Run: `Rscript -e 'testthat::test_local(filter = "assoc", reporter = "summary")'`
  Expected: FAIL on missing `gen_assoc`/helpers.

- [ ] **Step 3: Implement extraction in `R/assoc.R`**

  - Validate `x` is a data frame, `dict` valid and single-table; determine table name and supported variables (`type` in supported set and `!isTRUE(unique)`). Coerce `x[[name]]` per dictionary type; unknown `select_one` codes error; `boolean` accepted as logical; dates/datetimes accept Date/POSIXct/ISO character.
  - Build marginals:
    - categorical (`select_one`, `boolean`): counts over non-missing; categories tibble `code`/`probability`; boolean canonical codes `"true"`/`"false"`; drop zero-probability categories.
    - continuous (`integer`, `decimal`, `date`, `datetime`): `stats::quantile(..., names = FALSE, na.rm = TRUE, type = 7)` on numeric or numeric date/datetime values; date/datetime values formatted ISO `YYYY-MM-DD` / `YYYY-MM-DDTHH:MM:SS` (UTC); list `list(probs = probs, values = values)`.
    - `missing_rate = mean(is.na(x[[name]]))`.
  - Build scores and pair latent correlations:
    - continuous -> `qnorm((rank(v, ties.method = "average") - 0.5) / n_obs)` on non-missing.
    - categorical -> interval score `(dnorm(a) - dnorm(b)) / p` with `a = qnorm(cumsum(p)[k-1])`/`b = qnorm(cumsum(p)[k])` using `-Inf`/`Inf` boundaries.
    - complete-pair sets: both continuous -> Pearson correlation of scores; mixed -> `sum(s_c * s_d) / sum(s_d^2)` using categorical score `s_d` and continuous score `s_c`; both categorical binary -> `sin(pi/2 * cor(g1, g2))`; both categorical non-binary -> clamped correlation of interval scores; omitted if <2 complete rows or zero variance.
    - compute target `measure`/`estimate` (binary/binary odds ratio with 0.5 Haldane-Anscombe correction only if a zero cell; continuous/continuous Spearman; categorical/categorical Cramér's V; mixed correlation ratio).
    - `assoc_nearest_pd()` projects symmetric pairwise matrix (via eigen clipping and re-normalising diagonal) for internal verification/tests.
  - Build `<wireframe_assoc>` with `meta = list(generator = "wireframe", generator_version = as.character(utils::packageVersion("wireframe")), source_format = dict_meta(dict)$source_format %||% "data.frame")`.

- [ ] **Step 4: Run tests to verify they pass**

  Run: `Rscript -e 'testthat::test_local(filter = "assoc", reporter = "summary")'`
  Expected: PASS.

---

### Task 3: Association Privacy Suggest / Apply

**Files:**
- Modify: `R/assoc.R`
- Modify: `tests/testthat/test-assoc.R`

**Interfaces:**
- Consumes: Task 1/2; `suggest_sanitisation()`, `apply_sanitisation()` validation patterns.
- Produces:
  - `suggest_assoc_sanitisation(assoc, dict, terms = NULL)` -> tibble `id`, `table`, `name`, `reason`, `note`.
  - `apply_assoc_sanitisation(assoc, vars, table = NULL)` -> updated `<wireframe_assoc>`.

- [ ] **Step 1: Write failing privacy tests in `tests/testthat/test-assoc.R`**

  - `a <- gen_assoc(assoc_test_data(), assoc_test_dict())`.
  - `suggest_assoc_sanitisation(a, d)` returns tibble columns/types `id` integer, `table`/`name`/`reason`/`note` character; includes `phone` (dictionary name-term heuristic) and excludes `age`; ids sequential `1..n`; `note` contains `"marginal"` and association count; no reason contains threshold/cell terms.
  - Empty result when no flagged variables returns 0-row tibble with same columns.
  - Filtered suggestion dataframe (e.g. `sugs[1, , drop = FALSE]`) can be passed to `apply_assoc_sanitisation()`.
  - `apply_assoc_sanitisation(a, "phone")` removes `phone` from marginals and all associations involving `phone`, keeps `age`/`hospitalised` marginals and their association, sets `privacy$sanitised = TRUE`, appends audit row `table = "main"`, `name = "phone"`, `action = "sanitised_assoc"`, detail mentioning removed marginal/association count; existing audit rows kept.
  - Errors: unknown variable, empty/NA vars, `table` supplied with dataframe vars, multi-table/unknown table, invalid assoc/dict.
  - No threshold behavior: a variable with a tiny category probability in `assoc` is not automatically suggested (only dictionary heuristics).

- [ ] **Step 2: Run tests to verify failure**

  Run: `Rscript -e 'testthat::test_local(filter = "assoc", reporter = "summary")'`
  Expected: FAIL on missing functions.

- [ ] **Step 3: Implement in `R/assoc.R`**

  - `suggest_assoc_sanitisation()` validates assoc/dict, calls `suggest_sanitisation(dict, terms = terms)`, filters to `(table, name)` present in assoc marginals, recomputes sequential `id`, and replaces `note` with `sprintf("marginal; %d association(s)", n_incident)` (count associations where `from`/`to` matches). No additional heuristics/thresholds.
  - `apply_assoc_sanitisation()` mirrors `apply_sanitisation()` validation for character vs dataframe `vars` and optional `table`, resolves `(table, name)` against assoc tables/marginals, removes marginals rows and associations where `from` or `to` is selected, appends audit tibbles, sets `privacy$sanitised <- TRUE`, returns assoc (validated).

- [ ] **Step 4: Run tests to verify they pass**

  Run: `Rscript -e 'testthat::test_local(filter = "assoc", reporter = "summary")'`
  Expected: PASS.

---

### Task 4: Calibrated `gen_data(dict, assoc = ...)`

**Files:**
- Create: `R/assoc_sim.R`
- Modify: `R/gen_data.R`
- Create: `tests/testthat/test-assoc-gen-data.R`

**Interfaces:**
- Consumes: Tasks 1–2; existing `draw_column()`, `order_vars_topo()`, `parse_bound_value()`, `apply_labels()`, `resolve_label_col()`.
- Produces:
  - `assoc_correlation_matrix(assoc_table)` -> projected symmetric correlation matrix named by marginal variables.
  - `assoc_draw_values(col_name, marginal, dict_row, n, z, lang, labelled)` -> list(display, codes) for one variable.
  - `gen_data()` accepts `<wireframe_assoc>` in `assoc` and returns a single tibble; errors if non-`NULL` assoc with multi-table dict or invalid/mismatched assoc.

- [ ] **Step 1: Write failing generation tests in `tests/testthat/test-assoc-gen-data.R`**

  - `d <- assoc_test_dict(); df <- assoc_test_data(n = 800L, seed = 202L); a <- gen_assoc(df, d)`.
  - `s <- assoc_with_seed(77L, gen_data(d, n = 1500L, assoc = a, seed = 77L, missing_rate = 0.0))` (or just `gen_data(... seed = 77L)`):
    - returns tibble with `names(s) == d$name` (or same columns), types match dictionary (`integer`, `logical`, `character`, `Date`, etc.).
    - marginal recovery: proportions of `sex == "f"` and `exposure`/`hospitalised` TRUE within `0.05` of assoc target; `median(age)` within `2` of target; `mean(abs(...))` checks; `missing_rate = 0` case has no NA except skip logic.
    - association recovery: for pairs with `measure == "odds_ratio"`, compute observed OR from generated data (2x2) and compare `abs(log(or_obs) - log(estimate)) < 0.35`; for `spearman` pairs `abs(cor(..., method = "spearman") - estimate) < 0.15`; at least one positive association pair exists and recovered.
    - dictionary rules: `case_id` unique; `pregnant` is NA when `sex != "f"`; dictionary `min`/`max` bounds respected; `onset` Date within 2025 bounds.
  - Missingness: with a fixture dictionary/assoc whose marginal `missing_rate` is set (e.g. 0.2 for a non-required variable), generated missing share is near 0.2 (tolerance 0.06) while `required`/`unique` columns have no missing.
  - `lang = "fr"` with options having `option_label_fr` returns translated labels while skip logic still evaluated on codes; `labelled = TRUE` attaches labels via `apply_labels()`.
  - Determinism/RNG: two calls with same `seed` are identical; caller `.Random.seed` is restored.
  - Errors: `assoc = list()` / invalid object; multi-table dict with non-null assoc; assoc built for different dictionary variable/type; unsupported extra assoc variable; non-null assoc with multi-table dict. `gen_data(d, assoc = NULL)` still matches old seeded snapshot.
  - Constraint/skip: fixture with `constraint = "age >= 0"` or existing date constraint still holds after assoc generation and relevant skip works.

- [ ] **Step 2: Run tests to verify failure**

  Run: `Rscript -e 'testthat::test_local(filter = "assoc-gen-data", reporter = "summary")'`
  Expected: FAIL (`assoc` currently errors Phase 4).

- [ ] **Step 3: Implement `R/assoc_sim.R`**

  - `assoc_correlation_matrix(assoc_table)`: start identity over marginal names; fill pair `latent_correlation` (missing pairs 0); symmetrise; project via nearest-PD eigen clipping helper shared with `R/assoc.R` (move/export internal helper).
  - `assoc_draw_values()`:
    - categorical/boolean: thresholds on target probabilities; `u <- stats::pnorm(z)`; map to category code; boolean -> logical; select_one -> character code.
    - numeric/date/datetime: `u <- stats::pnorm(z)`; `stats::approx(probs, values_numeric, xout = u, rule = 2, ties = "ordered")`; dates/datetimes parse/format ISO to Date/POSIXct UTC; integer round + clamp dictionary bounds; clamp dictionary min/max when present.
    - display/codes: select_one display maps `lang` labels via `resolve_label_col()`, fallback `option_label`; codes raw; labelled mode returns raw codes for later `apply_labels()`.
  - `R/gen_data.R` modifications:
    - Validate `assoc`: if non-null require `inherits(assoc, "wireframe_assoc")`, validate against `dict`, require single-table dict and matching table; error clear.
    - After seed setup/warnings, when assoc non-null precompute `assoc_vals` for the table (supported variables with marginals): sample latent normal matrix `n x p` from projected R using eigen decomposition; call `assoc_draw_values()` per variable. Unsupported variables remain NULL and use existing `draw_column()`.
    - In existing per-column loop: if variable has precomputed values use them instead of `draw_column()` (skip absent); compute `miss_p` from assoc marginal `missing_rate` for matched variables unless `required`/`unique`, else existing `missing_rate`; keep existing relevant/constraint retry/language/labelled code and unique handling.
    - Keep `assoc = NULL` code path untouched; return single tibble for single-table dict as before.
    - Update roxygen for `assoc` param in `R/gen_data.R` (no "Reserved").
  - Include `R/assoc_sim.R` helpers in namespace internal (no exports).

- [ ] **Step 4: Run tests to verify they pass**

  Run: `Rscript -e 'testthat::test_local(filter = "assoc-gen-data", reporter = "summary")'`
  Expected: PASS. If recovery tolerances fail due to sample size, verify extraction formula/debug implementation rather than loosening beyond documented tolerance.

- [ ] **Step 5: Run full test suite**

  Run: `Rscript -e 'testthat::test_local(reporter = "summary")'`
  Expected: PASS (existing DHIS2 warning may remain).

---

### Task 5: Association Schema Docs, Example, and Website Sync

**Files:**
- Create: `spec/assoc-schema.md`
- Create: `spec/assoc-schema.json`
- Create: `spec/assoc-example.yaml`
- Create: `docs/spec/assoc-schema.qmd`
- Modify: `docs/_build.R`
- Modify: `docs/_quarto.yml`

**Interfaces:**
- Consumes: Task 1 wire schema; Task 4 behavior.
- Produces: language-agnostic spec docs, JSON Schema, example file, synced docs partial and navbar entry.

- [ ] **Step 1: Write `spec/assoc-schema.md` and `spec/assoc-schema.json`**

  - Document schema v0.1: top-level `schema_version`, `meta`, `tables`, `privacy`; marginals (`categories`/`quantiles`, missing_rate, supported types), associations (`from`, `to`, `latent_correlation`, optional `measure`/`estimate`, measures), privacy audit, and semantics of Gaussian copula generation/calibration. Document Phase 4a single-table limitation and later-phase complications (derived tables, survey, spatial, survival, network analysis, messiness, `simulist`) pointing to the roadmap issue.
  - JSON Schema draft 2020-12 matching the design fixtures: requires `schema_version` (`const`/enum `"0.1"`), `tables`, `privacy`; table objects require `marginals`/`associations`; marginal `oneOf` categorical/continuous requirements; association fields, bounds `latent_correlation` [-1,1], etc.
  - `spec/assoc-example.yaml` is a valid example using dictionary variable names and a privacy audit entry.

- [ ] **Step 2: Add test that example is valid and reads**

  In `tests/testthat/test-assoc.R`, add test (skip if yaml/jsonlite not installed where needed):
  - `read_assoc("spec/assoc-example.yaml")`? Path from tests working dir maybe `testthat::test_path`? Use `system.file`? Tests run package root? Existing tests read testdata via helper maybe check pattern. Use `file.path("..", "..", "spec", ...)`? Inspect test files for file paths. Better add test in test-assoc.R using `test_path("..", "..", "spec", "assoc-example.yaml")` (testthat sets working dir to tests/testthat). Verify `read_assoc()` succeeds and `validate_assoc(..., error = FALSE)$valid`.
  - `jsonlite::fromJSON(test_path("..", "..", "spec", "assoc-schema.json"))` parses and has `$schema`.

- [ ] **Step 3: Update docs sync/navbar**

  - `docs/_build.R`: add `sync_spec("assoc-schema.md", "_assoc-schema.md")`.
  - `docs/spec/assoc-schema.qmd`: title "Association Schema (v0.1)" + include `_assoc-schema.md` (match existing qmd style).
  - `docs/_quarto.yml`: add Specifications menu entry "Association Schema" -> `spec/assoc-schema.qmd`; add reference contents entries for new exported functions under "Generate data"/new section (exact pkgsite pages: `gen_assoc.qmd`, `suggest_assoc_sanitisation.qmd`, `apply_assoc_sanitisation.qmd`, `read_assoc.qmd`, `write_assoc.qmd`).

- [ ] **Step 4: Verify docs build tools if available**

  Run: `Rscript docs/_build.R` (if `{pkgsite}` available; otherwise verify sync by reading files and note requirement). Run `Rscript -e 'testthat::test_local(filter = "assoc", reporter = "summary")'`.
  Expected: spec sync succeeds, test passes; Quarto render if installed.

---

### Task 6: API Docs, NAMESPACE, README, Workflow Example, and Final Verification

**Files:**
- Create: `man/gen_assoc.Rd`, `man/suggest_assoc_sanitisation.Rd`, `man/apply_assoc_sanitisation.Rd`, `man/read_assoc.Rd`, `man/write_assoc.Rd`
- Modify: `man/gen_data.Rd`
- Modify: `NAMESPACE`
- Modify: `README.md`
- Modify: `docs/articles/getting-started.qmd`
- Modify: roxygen comments in `R/assoc.R`, `R/assoc_io.R`, `R/gen_data.R`

- [ ] **Step 1: Add roxygen comments and Rd files**

  - Document all exported association functions with args, return, details (no raw rows, no threshold defaults, single-table Phase 4a, `read_assoc`/`write_assoc` require `{yaml}`).
  - Update `gen_data` roxygen/details/Rd for non-null `assoc`.
  - `NAMESPACE`: export 5 new functions. No new importFrom needed (use `stats::` qualified calls; existing imports remain).

- [ ] **Step 2: Update README and getting-started workflow docs**

  - README status: Phase 4a association spec & calibrated generation; add short two-file workflow snippet:
    ```r
    d <- gen_dict(my_linelist)
    a <- gen_assoc(my_linelist, d)
    sug <- suggest_assoc_sanitisation(a, d)
    a <- apply_assoc_sanitisation(a, sug[sug$name == "phone", ])
    write_assoc(a, "associations.yaml")
    sim <- gen_data(d, assoc = read_assoc("associations.yaml"), n = 300, seed = 42)
    ```
  - `docs/articles/getting-started.qmd`: add "Sharing a dictionary and association file" section with the same workflow, supported types/single-table Phase 4a scope, privacy review split, no threshold defaults, link to assoc schema and roadmap issue #9 (later phases incl. network analysis).

- [ ] **Step 3: Run package checks**

  - `Rscript -e 'testthat::test_local(reporter = "summary")'` -> PASS.
  - `Rscript -e 'devtools::check(document = FALSE, args = c("--no-manual"))'` (or `R CMD check --no-manual .`) -> no errors/warnings/notes from new code (existing known DHIS2 test warning may remain in tests only).
  - Verify `R CMD check` doesn't complain about undocumented exports (`man`/NAMESPACE).

- [ ] **Step 4: Sanity-check example workflow manually**

  Run a quick Rscript (using `pkgload::load_all()` or `devtools::load_all()`) executing `gen_dict -> gen_assoc -> suggest/apply -> write_assoc -> read_assoc -> gen_data` and print summary; confirm no raw fixture text appears in YAML and generated associations/marginals recover.
