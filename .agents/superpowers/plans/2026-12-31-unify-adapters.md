# Unify Read/Write Adapters Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** Simplify format names and tabular adapter input for `read_dict()` / `write_dict()`.

**Architecture:** `R/read_write.R` accepts only canonical formats and routes `tabular` to a unified adapter that dispatches CSV/XLSX paths or in-memory data frames/lists. `R/adapter_datadict.R` exposes `datadict_yaml` naming and metadata. Existing tests/docs migrate from aliases.

**Tech Stack:** R (>= 3.6), existing Imports, testthat 3e, roxygen2, pkgsite.

**Spec:** `.agents/superpowers/specs/2026-12-31-unify-adapters-design.md`

## Global Constraints

- R >= 3.6; no new package dependencies.
- Preserve CSV/XLSX round-trip behavior.
- `.xls` writes blocked; tabular path extension must be `.csv` or `.xlsx`.
- Remove old format aliases outright.
- Do not commit unless asked.

## Review Focus

1. `format` validation: only the 7 canonical names accepted; old aliases error clearly; missing/blank format errors still work.
2. In-memory `read_dict()` for tabular: flat dataframe preserves options/`is_missing`/leading zeros; `list(variables, choices)` preserves two-sheet behavior; invalid shapes/format combinations error clearly.
3. Tabular file dispatch: `.csv`/`.xlsx` dispatch correctly, `.xls` and unknown extensions error clearly on read and write.
4. `datadict_yaml` round-trip and `source_format` metadata.

---

### Task 1: Canonical Format Names and Tabular Adapter Refactor

**Files:**
- Modify: `R/read_write.R`
- Modify: `R/adapter_tabular.R`
- Modify: `R/adapter_datadict.R`
- Modify: `tests/testthat/test-tabular.R`, `tests/testthat/test-datadict.R`, `tests/testthat/test-cdisc.R`, `tests/testthat/test-roundtrip-real.R`, `tests/testthat/test-roundtrip-msf.R`, `tests/testthat/test-roundtrip-full.R`

- [ ] **Step 1: Update failing tests** for canonical names/behavior:
  - Replace `format = "csv"`/`"xlsx"` with `format = "tabular"` in tests; expected `source_format` becomes `"tabular"`.
  - Replace `format = "datadict"`/`"yaml"` with `format = "datadict_yaml"`; expected `source_format` becomes `"datadict_yaml"`.
  - Replace `format = "define_xml"` with `format = "cdisc"`.
  - Add tests: old aliases error unsupported; `read_dict(flat_df, format = "tabular")` and `read_dict(list(variables=..., choices=...), format = "tabular")` work; data frame/list with other format errors; tabular path unknown extension errors; tabular read/write `.csv`/`.xlsx` works; write `.xls` errors.
- [ ] **Step 2: Run tests to verify failure**

Run: `Rscript -e 'devtools::test(filter = "tabular|datadict|cdisc|roundtrip")'`
Expected: FAIL on aliases/new tabular inputs.

- [ ] **Step 3: Implement**
  - `WIREFRAME_FORMATS <- c("odk", "tabular", "datadict_yaml", "redcap", "dhis2", "godata", "cdisc")`; update `validate_dict_format()` message.
  - `read_dict()`: validate format; if input is character path validate existence (as now); if data.frame or named list of data.frames, require `format == "tabular"` and call `read_dict_tabular(input)`; otherwise error. Dispatch switch canonical names only.
  - `R/adapter_tabular.R`: rename entry functions to `read_dict_tabular(x)` and `write_dict_tabular(dict, path)`; extract `dict_from_split_frames(vars, chs, source_format = "tabular")`; `read_dict_tabular` handles data.frame flat renesting, named list (`variables`/`choices`, case-insensitive names) split builder, `.csv`/`.xlsx` paths, and errors for other extensions / malformed list; `write_dict_tabular` dispatches `.csv`/`.xlsx`, errors otherwise; all `renest_flat_dict`/split `source_format = "tabular"`.
  - `R/adapter_datadict.R`: rename to `read_dict_datadict_yaml()` / `write_dict_datadict_yaml()`, set `source_format = "datadict_yaml"`.
  - Update `R/read_write.R` switch mappings only to canonical names.
- [ ] **Step 4: Run tests**

Run: `Rscript -e 'devtools::test()'`
Expected: all pass (pre-existing test-dhis2 warning may remain).

---

### Task 2: Docs, Website, and Verification

**Files:**
- Modify: `R/read_write.R`, `R/gen_dict.R` roxygen if format examples mention old names; `man/read_dict.Rd`, `man/gen_dict.Rd`
- Modify: `README.md`, `docs/index.qmd`, `docs/articles/getting-started.qmd`, `spec/canonical-schema.md`
- Regenerate `docs/reference/` via `Rscript docs/_build.R`; verify `quarto render docs`

- [ ] **Step 1: Update docs**
  - `read_dict` docs: canonical formats list, tabular behavior (CSV/XLSX paths + flat dataframe / named list `variables`/`choices`), datadict_yaml, extension errors.
  - README format list: 7 formats, tabular covering CSV/XLSX, datadict_yaml; mention in-memory tabular input.
  - getting-started/index examples use canonical format names; `docs/index.qmd` and README format mentions updated; `spec/canonical-schema.md` source_format examples include `"tabular"`/`"datadict_yaml"` instead of csv/xlsx/datadict if present.
  - Update `man/read_dict.Rd` manually (or via roxygen if generated) and `R/gen_dict.R` examples if any.
- [ ] **Step 2: Regenerate reference docs and render website**

Run: `Rscript -e 'roxygen2::roxygenise()'` (remove `man/dict_meta.Rd` if generated), `Rscript docs/_build.R`, `quarto render docs`.
Expected: website renders successfully.

- [ ] **Step 3: Final verification**

Run: `Rscript -e 'devtools::test()'` and `Rscript -e 'devtools::check(document = FALSE, args = c("--no-manual"))'`.
Expected: tests pass; check Status OK.
Run grep for old format aliases in R/ man/ README/docs/ spec/ and confirm none remain as supported format values.
