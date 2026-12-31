# Sanitisation Functions Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Replace automatic `sanitise_dict()` with explicit `suggest_sanitisation()` and `apply_sanitisation()` functions for user-selected PII masking.

**Architecture:** New `R/sanitise.R` owns suggestion/application of PII sanitisation. `R/gen_dict.R` keeps inference only. Existing tests/docs that relied on `sanitise_dict()`, `gen_dict(sanitise = ...)`, rare-category suppression, or bound coarsening are removed or migrated to the new API.

**Tech Stack:** R (>= 3.6), existing Imports (`dplyr`, `tibble`, `stats`, `tools`, `utils`), testthat 3e, roxygen2, pkgsite.

**Spec:** `.agents/superpowers/specs/2026-12-31-sanitisation-functions-design.md`

## Global Constraints

- R >= 3.6; no new package dependencies.
- Output dictionaries must pass `validate_dict(dict, error = TRUE)`.
- Do not commit changes (repository workflow preference overrides commit steps in skill templates).
- No read/write function gains a sanitisation argument.
- `gen_data()` behaviour is unchanged.
- Audit details must never contain raw PII values.

## Review Focus

1. `terms` is empty, `NA`, or non-character: `suggest_sanitisation()` must error clearly, not silently return no suggestions or crash.
2. Variable names or terms contain regex metacharacters (e.g. `age (years)`, `x+y`): token matching must treat them literally and not crash or over-match.
3. Multi-table dictionaries with the same variable name in two tables: character selection must error as ambiguous unless `table` is supplied; dataframe selection must disambiguate by `table`.
4. Expressions referencing a PII variable, including unparseable `ext$raw_relevant` / `ext$raw_constraint` strings: `note` must report them, and `apply_sanitisation()` must leave all expression content untouched.
5. Selecting an already-sanitised variable again, or selecting rows with no options/bounds/ext to scrub: `apply_sanitisation()` must remain valid, keep options empty/text, and append audit without error.

---

### Task 1: `suggest_sanitisation()`

**Files:**
- Create: `R/sanitise.R`
- Create: `tests/testthat/test-sanitise.R`
- Modify: `NAMESPACE` (add `export(suggest_sanitisation)`)

**Interfaces:**
- Produces: `suggest_sanitisation(dict, terms = NULL)` returning a tibble with columns `id` (integer), `table` (character), `name` (character), `reason` (character), `note` (character). Non-mutating.

- [ ] **Step 1: Write failing tests** in `tests/testthat/test-sanitise.R`

```r
test_that("suggest_sanitisation returns numbered PII suggestions with notes without modifying dict", {
  df <- tibble::tibble(
    patient_name = rep(c("Alice", "Bob"), 5),
    prenom = rep(c("Anne", "Paul"), 5),
    age = rep(c(20L, 40L), 5)
  )
  d <- gen_dict(df)
  before <- d
  s <- suggest_sanitisation(d)
  expect_s3_class(s, "tbl_df")
  expect_equal(names(s), c("id", "table", "name", "reason", "note"))
  expect_equal(s$id, seq_len(nrow(s)))
  expect_true(all(c("patient_name", "prenom") %in% s$name))
  expect_false("age" %in% s$name)
  expect_true(any(grepl("name_term:name", s$reason[s$name == "patient_name"], fixed = TRUE)))
  expect_true(any(grepl("name_term:prenom", s$reason[s$name == "prenom"], fixed = TRUE)))
  expect_identical(d, before)

  d$relevant[d$name == "age"] <- "prenom == 'Anne'"
  d$constraint[d$name == "age"] <- "prenom != 'Paul'"
  s2 <- suggest_sanitisation(d)
  note_prenom <- s2$note[s2$name == "prenom"]
  expect_true(grepl("main.age (relevant)", note_prenom, fixed = TRUE))
  expect_true(grepl("main.age (constraint)", note_prenom, fixed = TRUE))
  expect_true(is.na(s2$note[s2$name == "patient_name"]))
})

test_that("suggest_sanitisation uses metadata heuristics and custom terms replace defaults", {
  d <- new_wireframe_dict(tibble::tibble(
    table = rep("main", 7),
    name = c("patient_name", "patient_nom", "geburtsdatum", "site", "secret", "rec", "algo"),
    type = c("text", "text", "text", "geopoint", "select_one", "text", "text"),
    unique = c(NA, NA, NA, NA, NA, TRUE, NA),
    ext = list(list(), list(), list(), list(), list(identifier = "y"),
               list(), list(redcap_validation = "email"))
  ))
  s_default <- suggest_sanitisation(d)
  expect_true(all(c("patient_name", "site", "secret", "rec", "algo") %in% s_default$name))
  expect_true(any(grepl("geopoint", s_default$reason[s_default$name == "site"])))
  expect_true(any(grepl("identifier", s_default$reason[s_default$name == "secret"])))
  expect_true(any(grepl("unique", s_default$reason[s_default$name == "rec"])))
  expect_true(any(grepl("redcap_validation:email", s_default$reason[s_default$name == "algo"], fixed = TRUE)))

  s_custom <- suggest_sanitisation(d, terms = c("geburtsdatum"))
  expect_equal(s_custom$name, "geburtsdatum")
  s_nom <- suggest_sanitisation(d, terms = c("nom"))
  expect_true("patient_nom" %in% s_nom$name)
  expect_false("patient_name" %in% s_nom$name)
})

test_that("suggest_sanitisation validates terms and handles regex metacharacters", {
  d <- gen_dict(tibble::tibble(age_years = rep(c(1L, 2L), 5)))
  expect_error(suggest_sanitisation(d, terms = character()), "terms")
  expect_error(suggest_sanitisation(d, terms = c("name", NA)), "terms")
  s <- suggest_sanitisation(d, terms = c("age (years)", "x+y"))
  expect_equal(s$name, "age_years")
})
```

Terms are normalised with `normalise_pii_name()` before matching (so `"age (years)"` becomes `"age_years"`), and then matched token-bounded/case-insensitively against normalised variable names.

- [ ] **Step 2: Run the test to verify failure**

Run: `Rscript -e 'devtools::test(filter = "sanitise")'`
Expected: FAIL because `suggest_sanitisation` does not exist.

- [ ] **Step 3: Implement `suggest_sanitisation()` in `R/sanitise.R`**

Define `default_pii_terms()` returning the exact default vector in the spec (previous built-in heuristic terms, without `prenom`). Implement `normalise_pii_name()` (moved from `R/gen_dict.R`) and a token-bounded matcher using `regmatches`/fixed token splitting or escaped regex so terms and names with regex metacharacters match literally. For each row:
- collect metadata reasons per spec;
- collect name-term reason for the first matching term per row as `name_term:<term>`;
- flag if any reason exists;
- compute `note` from same-table rows' `relevant`, `constraint`, `ext$raw_relevant`, `ext$raw_constraint`, using `expr_parse()` + `ast_vars()` when parseable and literal token matching otherwise;
- return zero-row tibble with columns `id = integer()`, `table = character()`, `name = character()`, `reason = character()`, `note = character()` when nothing is flagged.
Validate `terms` as non-NULL: non-empty character vector with no `NA` and no blank strings.

- [ ] **Step 4: Run the test to verify pass**

Run: `Rscript -e 'devtools::test(filter = "sanitise")'`
Expected: PASS.

---

### Task 2: `apply_sanitisation()`

**Files:**
- Modify: `R/sanitise.R`
- Modify: `tests/testthat/test-sanitise.R`
- Modify: `NAMESPACE` (add `export(apply_sanitisation)`)

**Interfaces:**
- Consumes: `suggest_sanitisation()` output shape.
- Produces: `apply_sanitisation(dict, vars, table = NULL)` returning `<wireframe_dict>`.

- [ ] **Step 1: Append failing tests** to `tests/testthat/test-sanitise.R`

```r
test_that("apply_sanitisation masks only selected variables and records audit", {
  df <- tibble::tibble(
    patient_name = rep(c("Alice", "Bob"), 5),
    clinic = rep(c("A", "B"), 5),
    age = rep(c(20L, 30L), 5)
  )
  d <- gen_dict(df)
  i_name <- which(d$name == "patient_name")
  d$ext[[i_name]] <- list(
    redcap_choices_raw = "1, Alice | 2, Bob",
    redcap_field_annotation = "@HIDDEN",
    examples = "Alice",
    dhis2_uid = "UID123",
    raw_relevant = "patient_name == 'Alice'"
  )
  d$relevant[which(d$name == "age")] <- "patient_name == 'Alice'"
  before_relevant <- d$relevant

  chosen <- suggest_sanitisation(d)
  chosen <- chosen[chosen$name == "patient_name", , drop = FALSE]
  out <- apply_sanitisation(d, chosen)

  expect_equal(nrow(out$options[[i_name]]), 0L)
  expect_equal(out$type[i_name], "text")
  expect_true(is.na(out$choice_list[i_name]))
  expect_null(out$ext[[i_name]]$redcap_choices_raw)
  expect_null(out$ext[[i_name]]$redcap_field_annotation)
  expect_null(out$ext[[i_name]]$examples)
  expect_equal(out$ext[[i_name]]$dhis2_uid, "UID123")
  expect_equal(out$ext[[i_name]]$raw_relevant, "patient_name == 'Alice'")
  expect_identical(out$relevant, before_relevant)
  expect_equal(out$options[[which(out$name == "clinic")]], d$options[[which(d$name == "clinic")]])
  expect_true(is.na(out$min[which(out$name == "patient_name")]))
  expect_true(isTRUE(dict_meta(out)$sanitised))
  expect_true("sanitised_pii" %in% dict_meta(out)$privacy_audit$action)
  expect_silent(validate_dict(out))
  sim <- gen_data(out, n = 5L, seed = 1L)
  expect_true(all(c("patient_name", "clinic", "age") %in% names(sim)))
  expect_false(any(sim$patient_name %in% c("Alice", "Bob")))
})

test_that("apply_sanitisation accepts character vectors, disambiguates tables, and errors cleanly", {
  d <- new_wireframe_dict(tibble::tibble(
    table = c("a", "b", "a"),
    name = c("name", "name", "other"),
    type = c("text", "text", "text")
  ))
  expect_error(apply_sanitisation(d, "name"), "multiple tables")
  out_a <- apply_sanitisation(d, "name", table = "a")
  expect_true(isTRUE(dict_meta(out_a)$sanitised))
  expect_equal(nrow(dict_meta(out_a)$privacy_audit), 1L)
  out_b <- apply_sanitisation(d, c("name"), table = "b")
  expect_equal(dict_meta(out_b)$privacy_audit$table, "b")
  expect_error(apply_sanitisation(d, "missing"), "not found")
  expect_error(apply_sanitisation(d, character()), "vars")
  expect_error(apply_sanitisation(d, "missing", table = "a"), "not found")
})

test_that("apply_sanitisation is repeatable on already-sanitised variables", {
  d <- gen_dict(tibble::tibble(patient_name = rep(c("Alice", "Bob"), 5)))
  out1 <- apply_sanitisation(d, "patient_name")
  out2 <- apply_sanitisation(out1, "patient_name")
  expect_equal(out2$type[out2$name == "patient_name"], "text")
  expect_equal(nrow(out2$options[[which(out2$name == "patient_name")]]), 0L)
  expect_silent(validate_dict(out2))
})
```

- [ ] **Step 2: Run tests to verify failure**

Run: `Rscript -e 'devtools::test(filter = "sanitise")'`
Expected: FAIL because `apply_sanitisation` does not exist.

- [ ] **Step 3: Implement `apply_sanitisation()` in `R/sanitise.R`**

Resolution rules:
- If `vars` is a data frame: require `table` and `name` columns; if `table` argument is non-NULL error; use unique pairs.
- If `vars` is character: validate non-empty/no NA/no blank; if `table` supplied validate scalar existing table; resolve matching rows; if a selected name matches multiple tables with `table = NULL`, error mentioning "multiple tables".
- Error if resolved selection is empty or any `table.name` does not exist.

For each resolved row:
- keep `name`, `label`, `description`, `relevant`, `constraint`;
- if options exist, replace with `empty_options(langs)`, set `type = "text"`, `choice_list = NA_character_`;
- set non-NA `min`/`max` to `NA_character_`;
- strip `ext` keys not in the structural allow-list (`raw_name`, `redcap_field_type`, `redcap_validation`, `redcap_form_name`, `redcap_section_header`, `redcap_matrix_group`, `datadict_type`, `primary_key`, `dhis2_entity`, `dhis2_value_type`, `dhis2_uid`, `dhis2_domain_type`, `dhis2_aggregation_type`, `godata_template`, `godata_answer_type`, `cdisc_item_oid`, `cdisc_data_type`, `cdisc_origin_type`) while also preserving `raw_relevant` and `raw_constraint`;
- append an audit row (`table`, `name`, `action = "sanitised_pii"`, non-disclosive `detail`) per selected row; combine with any existing `meta$privacy_audit`; set `meta$sanitised <- TRUE`.

- [ ] **Step 4: Run tests to verify pass**

Run: `Rscript -e 'devtools::test(filter = "sanitise")'`
Expected: PASS.

---

### Task 3: Remove Old Sanitisation API and Migrate Tests

**Files:**
- Modify: `R/gen_dict.R`
- Modify: `NAMESPACE`
- Modify: `tests/testthat/test-gen_dict.R`
- Modify: `tests/testthat/test-redcap.R`
- Modify: `tests/testthat/test-datadict.R`
- Modify: `tests/testthat/test-roundtrip-real.R`
- Modify: `tests/testthat/test-roundtrip-msf.R`
- Modify: `tests/testthat/test-roundtrip-full.R`

**Interfaces:**
- Removes `sanitise_dict`, `gen_dict(sanitise=, min_count=)`, `nice_step`, `coarsen_num_bounds`, `coarsen_date_bounds`.
- Relocates `normalise_pii_name()` to `R/sanitise.R`.

- [ ] **Step 1: Update `R/gen_dict.R`**

Remove `sanitise` and `min_count` parameters and roxygen lines; remove `cleaned_tables`, `id_col_maps`, `tbl_for_sanitise`, and the `if (sanitise)` block. Remove old sanitisation helpers and `sanitise_dict()`. Keep `normalise_pii_name()` in `R/sanitise.R` (Task 1).

- [ ] **Step 2: Update old tests**

- `test-gen_dict.R`: remove the three `sanitise_dict()`/`gen_dict(sanitise = ...)` tests; add:
  ```r
  test_that("gen_dict has no automatic sanitisation arguments", {
    expect_false("sanitise" %in% names(formals(gen_dict)))
    expect_false("min_count" %in% names(formals(gen_dict)))
  })
  ```
- `test-redcap.R`: replace the `sanitise_dict(d, quiet = TRUE)` block with `s <- suggest_sanitisation(d); ds <- apply_sanitisation(d, s[s$name %in% c("full_label", "contact_mail"), ])`; assert audit contains `full_label` and `contact_mail`, sensitive values not in written CSV.
- `test-datadict.R`: replace `sanitise_dict(d_sub, quiet = TRUE)` with `ds <- apply_sanitisation(d_sub, "patientid", table = "Patients")`; assert `ext$examples` is `NULL`.
- `test-roundtrip-real.R`, `test-roundtrip-msf.R`, `test-roundtrip-full.R`: remove `sanitise = TRUE` / `min_count = ...` from `gen_dict()` calls and remove `dict_meta(...)$sanitised` assertions; keep round-trip validation/simulation assertions. Rename test descriptions that mention sanitising.

- [ ] **Step 3: Update `NAMESPACE`**

Remove `export(sanitise_dict)`; keep `export(suggest_sanitisation)` and `export(apply_sanitisation)` plus all existing exports.

- [ ] **Step 4: Run full test suite**

Run: `Rscript -e 'devtools::test()'`
Expected: all tests pass, no failures/warnings from removed API. Also run `Rscript -e 'grep("sanitise_dict", readLines("NAMESPACE"), value = TRUE)'` and confirm empty.

---

### Task 4: Documentation and Package Metadata

**Files:**
- Modify: `R/gen_dict.R` roxygen
- Create/modify: `man/gen_dict.Rd`, `man/suggest_sanitisation.Rd`, `man/apply_sanitisation.Rd`, `NAMESPACE` (via roxygen2)
- Modify: `DESCRIPTION`
- Modify: `docs/_quarto.yml`
- Modify: `docs/reference/*` (regenerated via `Rscript docs/_build.R`)
- Modify: `docs/articles/getting-started.qmd`, `docs/index.qmd`, `README.md`

- [ ] **Step 1: Update roxygen docs**

- `gen_dict()` title/description: infer from data; remove `sanitise`/`min_count` params/description.
- Document `suggest_sanitisation()` and `apply_sanitisation()` with full usage/arguments/value, default terms list (including `prenom`), replacement semantics of `terms`, note column, allowed `vars` forms, and preserved expressions.
- Update `DESCRIPTION` description wording from "infers privacy-sanitised dictionaries" to user-guided PII sanitisation wording; keep no new dependencies.

- [ ] **Step 2: Regenerate Rd/NAMESPACE and reference docs**

Run: `Rscript -e 'roxygen2::roxygenise()'`
Run: `Rscript docs/_build.R`
Expected: `man/gen_dict.Rd` has no `sanitise_dict` alias/args; new man pages exist; NAMESPACE has both new exports and no `sanitise_dict`; `docs/reference/` includes the new pages and `docs/reference/index.qmd` links them.
Add new pages to `docs/_quarto.yml` pkgsite contents if not auto-added:
`suggest_sanitisation.qmd` and `apply_sanitisation.qmd` under "Infer, sanitise & generate data".

- [ ] **Step 3: Update narrative docs**

- `README.md`: replace `gen_dict(sanitise = TRUE)` example with `suggest_sanitisation()` → filter → `apply_sanitisation()` example; update bullet mentioning `sanitise_dict()`.
- `docs/index.qmd`: update feature copy/code snippet similarly.
- `docs/articles/getting-started.qmd`: replace `gen_dict(..., sanitise = TRUE)` usage with `gen_dict()` then suggest/apply; do not claim automatic sanitisation preserves rare categories/coarsens bounds.
- Ensure no remaining documentation mentions rare-category suppression, bound coarsening, or `sanitise_dict()`:
  Run: `Rscript -e 'f <- c("README.md","DESCRIPTION","docs/index.qmd","docs/articles/getting-started.qmd","R","man"); cat(grep("sanitise_dict|rare.categor|bound coarsen|coarsen", unlist(lapply(f, function(x) if (dir.exists(x)) list.files(x, full.names=TRUE, recursive=TRUE) else x))), sep="\n")'`
  Expected: no matches outside `docs/superpowers/` and `Feedback/`.

- [ ] **Step 4: Final verification**

Run: `Rscript -e 'devtools::test()'`
Run: `Rscript -e 'devtools::check(document = FALSE, args = c("--no-manual"))'` (if feasible)
Expected: tests pass; check has no new errors/warnings/notes caused by these changes.
