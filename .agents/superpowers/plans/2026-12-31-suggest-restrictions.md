# Suggest and Apply Restrictions Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Move rule inference out of `gen_dict()` into explicit `suggest_restrictions()` and `apply_restrictions()` helpers with a validated shared rule dataframe format.

**Architecture:** New `R/restrictions.R` owns rule validation, default heuristics, suggestion formatting, and applying rules. `R/gen_dict.R` becomes pure inference. Tests for restrictions live in `tests/testthat/test-restrictions.R`; existing gen_dict tests are updated for NA bounds/relevance.

**Tech Stack:** R (>= 3.6), existing Imports (`dplyr`, `tibble`, `stats`, `tools`, `utils`), testthat 3e, roxygen2, pkgsite.

**Spec:** `.agents/superpowers/specs/2026-12-31-suggest-restrictions-design.md`

## Global Constraints

- R >= 3.6; no new package dependencies.
- Resulting dictionaries must pass `validate_dict(dict, error = TRUE)`.
- Do not commit unless the user asks.
- Reuse normalisation/token matching helpers from `R/sanitise.R` (`normalise_pii_name()`, `pii_token_match()`), `parse_bound_value()`, `expr_parse()`, `ast_vars()`, and `format_lit_dsl()`.
- No onset/admission default date pair.

## Review Focus

1. Malformed rule dataframes (non-data.frame, missing columns, NA/blank/wrong types, invalid `restriction_type`, zero-row valid df) error clearly or return typed empty output without crashing.
2. Expressions referencing unknown variables or invalid bounds for a non-bounded target type are rejected before mutating the dictionary.
3. Multiple rules for one variable: duplicate `min`/`max` errors; multiple constraints/relevant combine with `and` and preserve precedence via parentheses; appending to an existing expression warns once and keeps the existing expression.
4. Observed bounds with `x`: missing tables/columns skipped, single unique values skipped, tiny decimal range preserved, date/datetime formatted correctly, and fixed age/month bounds suppressed only when observed bounds were emitted.
5. Yes/no follow-up heuristic handles boolean and select-one yes/no with label variants, only later variables in the same table, reason/not polarity, and the vaccinated→doses synonym.

---

### Task 1: Make `gen_dict()` Pure Inference

**Files:**
- Modify: `R/gen_dict.R`
- Create: `R/restrictions.R` (move `match_sex_col()`, `match_female_val()`, `is_preg_col()` here)
- Modify: `tests/testthat/test-gen_dict.R`
- Modify: `tests/testthat/test-gen_data.R`
- Modify: `tests/testthat/test-sanitise.R` (make dob bounds clearing test explicit)

**Interfaces:**
- Produces: `gen_dict()` without `constraints` argument; `min`/`max`/`relevant` remain `NA_character_`.
- Produces internal helpers in `R/restrictions.R`: `match_sex_col(col_names)`, `match_female_val(opt_df)`, `is_preg_col(col_names)`.

- [ ] **Step 1: Update failing tests**

In `tests/testthat/test-gen_dict.R`:
- First test: rename to `"gen_dict infers types, labels, options, and relevant metadata"`; replace expectations for `age` min/max and `pregnant` relevant with `expect_true(is.na(d$min[d$name == "age"]))`, `expect_true(is.na(d$max[d$name == "age"]))`, `expect_true(is.na(d$relevant[d$name == "pregnant"]))`.
- `clean = TRUE` test: replace `expect_true(!is.na(d$min[d$name == "dob"]))` and max equivalent with `expect_true(is.na(d$min[...]))`/max.
- Add to the no-automatic-sanitisation test: `expect_false("constraints" %in% names(formals(gen_dict)))` and assert some bounds/relevance are NA.

In `tests/testthat/test-gen_data.R` end-to-end test around `d_inf <- gen_dict(src_df, id_cols = "id")`: explicitly set `d_inf$relevant[d_inf$name == "pregnant"] <- "sex == 'female'"` before writing to ODK so the test still exercises cross-field simulation.

In `tests/testthat/test-sanitise.R` apply test: set `d$min[i_dob] <- "1980-01-15"; d$max[i_dob] <- "1990-06-20"` before applying sanitisation so the test still proves bounds are cleared.

- [ ] **Step 2: Run tests to verify failure**

Run: `Rscript -e 'devtools::test(filter = "gen_dict|gen_data|sanitise")'`
Expected: FAIL because `gen_dict()` still has `constraints` and fills bounds/relevance.

- [ ] **Step 3: Implement**

- In `R/gen_dict.R`: remove `constraints` parameter/roxygen, `mins`/`maxs`/`relevants` inference, the `if (constraints)` blocks, and move `match_sex_col()`, `match_female_val()`, `is_preg_col()` verbatim to new `R/restrictions.R`. Keep output columns `min`, `max`, `relevant` absent or NA so `new_wireframe_dict()` supplies `NA_character_` defaults.
- Run tests to verify pass.

---

### Task 2: Shared Rule Validation and `apply_restrictions()`

**Files:**
- Modify: `R/restrictions.R`
- Create: `tests/testthat/test-restrictions.R`
- Modify: `NAMESPACE` (add `export(apply_restrictions)`)

**Interfaces:**
- Produces internal `validate_restriction_rules(dict, rules)` returning a normalised tibble with columns `table`, `name`, `restriction_type`, `value`, `reason`, `constraint_message` or calling `stop()` with row-specific messages.
- Produces exported `apply_restrictions(dict, rules)` returning updated `<wireframe_dict>`.

- [ ] **Step 1: Write failing tests** in `tests/testthat/test-restrictions.R`

```r
test_that("apply_restrictions combines expressions, overwrites bounds, and handles messages", {
  d <- new_wireframe_dict(tibble::tibble(
    table = rep("main", 4),
    name = c("age", "consent", "reason_consent", "discharge_date"),
    type = c("integer", "select_one", "text", "date"),
    min = c("10", NA, NA, NA),
    max = c("90", NA, NA, NA),
    constraint = c("age >= 10", NA, NA, NA),
    relevant = c(NA, NA, "consent == 'yes'", NA),
    constraint_message = c("old message", NA, NA, NA)
  ))
  rules <- tibble::tibble(
    table = "main",
    name = c("age", "age", "reason_consent", "discharge_date", "consent"),
    restriction_type = c("constraint", "min", "relevant", "constraint", "constraint"),
    value = c("age <= 90", "0", "consent == 'no'", "discharge_date >= '2020-01-01'", "consent == 'no'"),
    constraint_message = c("age message A", NA, NA, NA, "consent message")
  )
  expect_warning(out <- apply_restrictions(d, rules), "existing")
  expect_equal(out$constraint[out$name == "age"], "(age >= 10) and (age <= 90)")
  expect_equal(out$constraint_message[out$name == "age"], "age message A")
  expect_equal(out$min[out$name == "age"], "0")
  expect_equal(out$max[out$name == "age"], "90")
  expect_equal(out$relevant[out$name == "reason_consent"], "(consent == 'yes') and (consent == 'no')")
  out_reason <- apply_restrictions(d, tibble::tibble(
    table = "main", name = "reason_consent",
    restriction_type = "relevant", value = "consent == 'no'"
  ))
  expect_false(is.na(out_reason$relevant[out_reason$name == "reason_consent"]))
  expect_silent(validate_dict(out))
})

test_that("apply_restrictions applies multiple constraints and leaves messages alone unless supplied", {
  d <- new_wireframe_dict(tibble::tibble(
    table = "main", name = c("x", "y"),
    type = c("integer", "integer"),
    options = list(tibble::tibble(), tibble::tibble())
  ))
  rules <- tibble::tibble(
    table = "main", name = "x", restriction_type = "constraint",
    value = c("x > 0", "x < 10")
  )
  out <- apply_restrictions(d, rules)
  expect_equal(out$constraint[out$name == "x"], "(x > 0) and (x < 10)")
  expect_true(is.na(out$constraint_message[out$name == "x"]))
  expect_silent(validate_dict(out))
})

test_that("rule validation errors identify invalid rules clearly", {
  d <- new_wireframe_dict(tibble::tibble(
    table = "main", name = c("x", "txt", "d"),
    type = c("integer", "text", "date"),
    options = list(tibble::tibble(), tibble::tibble(), tibble::tibble())
  ))
  expect_error(apply_restrictions(d, list()), "data frame")
  expect_error(apply_restrictions(d, tibble::tibble(table = "main")), "required")
  base <- tibble::tibble(table = "main", name = "x", restriction_type = "min", value = "1")
  expect_error(apply_restrictions(d, transform(base, name = NA_character_)), "row 1")
  expect_error(apply_restrictions(d, transform(base, restriction_type = "bad")), "row 1")
  expect_error(apply_restrictions(d, transform(base, name = "missing")), "row 1")
  expect_error(apply_restrictions(d, tibble::tibble(
    table = "main", name = "txt", restriction_type = "min", value = "1"
  )), "row 1")
  expect_error(apply_restrictions(d, tibble::tibble(
    table = "main", name = "x", restriction_type = "constraint", value = "x >"
  )), "row 1")
  expect_error(apply_restrictions(d, tibble::tibble(
    table = "main", name = "x", restriction_type = "constraint", value = "nope > 1"
  )), "row 1")
  expect_error(apply_restrictions(d, tibble::tibble(
    table = "main", name = "x", restriction_type = "min", value = "abc"
  )), "row 1")
  expect_error(apply_restrictions(d, tibble::tibble(
    table = "main", name = "x", restriction_type = c("min", "min"), value = c("1", "2")
  )), "row 2")
  expect_error(apply_restrictions(d, tibble::tibble(
    table = "main", name = "x", restriction_type = "min", value = "1",
    constraint_message = "not allowed"
  )), "row 1")
})
```

- [ ] **Step 2: Run tests to verify failure**

Run: `Rscript -e 'devtools::test(filter = "restrictions")'`
Expected: FAIL because `apply_restrictions` does not exist.

- [ ] **Step 3: Implement validation and `apply_restrictions()`**

Validation helper checks per spec: data frame/required columns; non-NA/non-blank character scalar required fields; `restriction_type` in allowed set; target exists; expression parses and references only same-table variables; min/max type/bound parse and bounded type requirement; optional `reason`/`constraint_message` types; constraint_message only on constraint rows; duplicate min/max per `(table,name)` errors identifying later row. `apply_restrictions()` groups rules by `(table,name)`, combines constraints/relevant with parenthesised `and`, warns once for existing non-blank expression append, writes combined unique non-NA constraint messages, overwrites min/max, calls `validate_dict(dict, error = TRUE)`, returns dict.

- [ ] **Step 4: Run tests to verify pass**

Run: `Rscript -e 'devtools::test(filter = "restrictions")'`
Expected: PASS.

---

### Task 3: `suggest_restrictions()` Custom Rules, Output Shape, and Notes

**Files:**
- Modify: `R/restrictions.R`
- Modify: `tests/testthat/test-restrictions.R`
- Modify: `NAMESPACE` (add `export(suggest_restrictions)`)

**Interfaces:**
- Consumes: `validate_restriction_rules()`.
- Produces: internal `empty_rule_tibble()` and `suggest_restrictions(dict, x = NULL, rules = NULL)` returning `id, table, name, restriction_type, value, reason, note, constraint_message`; internal `format_existing_rule_note(dict, i, type)`.

- [ ] **Step 1: Write failing tests**

```r
test_that("suggest_restrictions returns user rules with ids, notes, and messages", {
  d <- new_wireframe_dict(tibble::tibble(
    table = rep("main", 3),
    name = c("age", "consent", "reason_consent"),
    type = c("integer", "select_one", "text"),
    constraint = c("age >= 18", NA, NA),
    min = c(NA_character_, NA_character_, NA_character_),
    max = c(NA_character_, NA_character_, NA_character_),
    relevant = c(NA_character_, NA_character_, "consent == 'yes'"),
    options = list(tibble::tibble(), tibble::tibble(), tibble::tibble())
  ))
  rules <- tibble::tibble(
    table = "main",
    name = c("age", "reason_consent"),
    restriction_type = c("constraint", "relevant"),
    value = c("age <= 90", "consent == 'no'"),
    constraint_message = c("custom msg", NA),
    extra = c("ignored", "ignored")
  )
  s <- suggest_restrictions(d, rules = rules)
  expect_equal(names(s), c("id", "table", "name", "restriction_type", "value",
                           "reason", "note", "constraint_message"))
  expect_equal(s$id, c(1L, 2L))
  expect_equal(s$reason, c("user-supplied", "user-supplied"))
  expect_true(grepl("Existing constraint: age >= 18", s$note[1], fixed = TRUE))
  expect_false(is.na(s$note[2]))
  expect_true(grepl("Existing relevant: consent == 'yes'", s$note[2], fixed = TRUE))
  expect_equal(s$constraint_message[1], "custom msg")

  empty_rules <- tibble::tibble(
    table = character(), name = character(), restriction_type = character(), value = character()
  )
  s0 <- suggest_restrictions(d, rules = empty_rules)
  expect_equal(nrow(s0), 0L)
  expect_equal(names(s0), names(s))
  expect_error(suggest_restrictions(d, rules = rules[, 1:2]), "required")
})

test_that("suggest_restrictions validates supplied rules with the shared validator", {
  d <- new_wireframe_dict(tibble::tibble(table = "main", name = "age", type = "integer"))
  bad <- tibble::tibble(
    table = "main", name = "age", restriction_type = "constraint", value = "age >"
  )
  expect_error(suggest_restrictions(d, rules = bad), "row 1")
  expect_error(suggest_restrictions(d, rules = tibble::tibble(
    table = "main", name = "missing", restriction_type = "min", value = "0"
  )), "row 1")
})
```

- [ ] **Step 2: Run tests to verify failure**

Run: `Rscript -e 'devtools::test(filter = "restrictions")'`
Expected: FAIL because `suggest_restrictions` does not exist.

- [ ] **Step 3: Implement**

`suggest_restrictions()` validates `dict`; if `rules` non-NULL validates/normalises with `validate_restriction_rules()`, resets `reason` NA to `"user-supplied"`, computes notes, assigns `id`. If `rules` is NULL, delegate to internal `build_default_restriction_rules(dict, x)` (temporary stub returning typed empty rule tibble; Task 4 replaces it). `format_existing_rule_note()` returns `NA_character_` or `"Existing <type>: <value>"`.

- [ ] **Step 4: Run tests to verify pass**

Run: `Rscript -e 'devtools::test(filter = "restrictions")'`
Expected: PASS.

---

### Task 4: Built-In Restriction Heuristics

**Files:**
- Modify: `R/restrictions.R`
- Modify: `tests/testthat/test-restrictions.R`

**Interfaces:**
- Consumes: internal `match_sex_col()`, `match_female_val()`, `is_preg_col()`, `normalise_pii_name()`, `pii_token_match()`, `parse_bound_value()`, `format_lit_dsl()`.
- Produces internal `build_default_restriction_rules(dict, x)` returning rule tibble without `id`/`note` columns plus `reason` and `constraint_message` columns.

- [ ] **Step 1: Write failing tests**

Add tests covering:
- `dict <- gen_dict(df)` with `age`, `birth_month`, `temp`, `admission_date`, `discharge_date`, `birth_date`, `death_date`, `onset_date`; no `x`: age min/max `"0"`/`"120"`, month `"0"`/`"12"`, date constraints `discharge_date >= admission_date` on discharge, `death_date >= birth_date` on death, no onset/admission constraint, temp has no min/max.
- `suggest_restrictions(dict, x = df)` where `age` observed range 4..83 and `birth_month` observed 1..12: observed min/max replace fixed for those variables (`"4"`/`"83"`, `"1"`/`"12"`), reason contains `"observed"`; tiny decimal range `< 1e-2` preserved; a numeric column with single unique value gets no observed bounds; named-list `x` handles multiple tables and missing columns/tables skipped; date/datetime observed format exact.
- sex→pregnancy: dict with sex select_one `female`/`male` and `pregnant` -> relevant `sex == 'female'`, reason mentions sex-pregnancy.
- yes/no follow-up: dict with `consent` select_one yes/no, `reason_consent` text; `vaccinated` select_one no/yes, `doses` integer, `reason_not_vaccinated` text; `other` text before consent; dictionary order: consent before reason_consent; vaccinated before doses/reason_not_vaccinated. Expect relevant rules: reason_consent -> `consent == 'no'`; doses -> `vaccinated == 'yes'`; reason_not_vaccinated -> `vaccinated == 'no'`; boolean yes/no case -> `flag == true`/`flag == false`; no rule targets earlier `other`.
- IDs sequential and existing-value notes present for built-in suggestions.
- custom `rules` replaces defaults and ignores `x` (e.g. passing `x = "not data"` with valid custom rules returns custom rows without error).
- Multi-table heuristics only match within the same table.

- [ ] **Step 2: Run tests to verify failure**

Run: `Rscript -e 'devtools::test(filter = "restrictions")'`
Expected: FAIL because default builder returns empty.

- [ ] **Step 3: Implement `build_default_restriction_rules()`**

Implement observed bounds (`x` resolution, old rounding, reason `"observed range"`), fixed age/month bounds (token match; suppress when observed bounds emitted for that variable), sex-pregnancy, date pairs (admission/discharge, birth/death only), yes/no follow-up polarity/synonym, dedup by `(table,name,restriction_type,value)` keeping first, deterministic ordering by dictionary row order/category as in spec.

- [ ] **Step 4: Run tests to verify pass**

Run: `Rscript -e 'devtools::test(filter = "restrictions")'`
Expected: PASS.

---

### Task 5: Documentation, Metadata, and Final Verification

**Files:**
- Modify: `R/gen_dict.R` and `R/restrictions.R` roxygen; `man/gen_dict.Rd`; create `man/suggest_restrictions.Rd`, `man/apply_restrictions.Rd`; `NAMESPACE` (ensure exports)
- Modify: `README.md`, `docs/index.qmd`, `docs/articles/getting-started.qmd`, `docs/_quarto.yml`
- Modify: `.agents/skills/get_feedback/SKILL.md` and `config.json` (mention `R/restrictions.R` helpers)
- Regenerate `docs/reference/` via `Rscript docs/_build.R`

- [ ] **Step 1: Update documentation**

Document `suggest_restrictions()`/`apply_restrictions()` signatures, shared rule dataframe format (required/optional columns, constraint_message only on constraint rows), validation errors, built-in heuristics, `note` format, overwrite/append semantics. Update `gen_dict()` docs to remove `constraints` argument and mention `suggest_restrictions()` for rules. Update examples in README/getting-started/index to run `gen_dict()` then `suggest_restrictions(dict, x = data)` and `apply_restrictions()` on selected rows. Keep docs free of stale `constraints` arg/automatic bounds/relevance claims. Update `get_feedback` prompt to mention `R/restrictions.R` validation/heuristics.

- [ ] **Step 2: Regenerate docs**

Run: `Rscript -e 'roxygen2::roxygenise()'` then remove any newly generated `man/dict_meta.Rd` duplicate if it reappears; run `Rscript docs/_build.R`; ensure `docs/_quarto.yml` contents includes `suggest_restrictions.qmd` and `apply_restrictions.qmd`.

- [ ] **Step 3: Final verification**

Run: `Rscript -e 'devtools::test()'`
Expected: all tests pass (the pre-existing `test-dhis2.R` shared-choice-list warning may remain).
Run: `Rscript -e 'devtools::check(document = FALSE, args = c("--no-manual"))'`
Expected: Status OK (0 errors, 0 warnings, 0 notes).
Run: `Rscript -e 'grep("constraints|constr", readLines("man/gen_dict.Rd"), value = TRUE)'`
Expected: no `constraints` argument mention in `gen_dict` docs.
