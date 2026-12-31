# Unify Read/Write Adapters Design (Issue #4)

**Date:** 2026-12-31
**Status:** Approved for planning

## Intent

Simplify the format adapter surface for `read_dict()` / `write_dict()`: remove
redundant format aliases, expose one `tabular` format covering CSV and XLSX, one
`datadict_yaml` format covering `data-dict.yaml`, and allow `read_dict()` to
accept in-memory tabular data frames/lists.

## Goals

- Canonical supported formats only:
  `odk`, `tabular`, `datadict_yaml`, `redcap`, `dhis2`, `godata`, `cdisc`.
- Remove `csv`, `xlsx`, `datadict`, `yaml`, `define_xml`, `definexml` as format
  values (they error as unsupported).
- `format = "tabular"` handles CSV and two-sheet/flat XLSX by file extension on
  read/write, with clear errors for unrecognised extensions and legacy `.xls`.
- `read_dict(x, format = "tabular")` accepts:
  - a flat data frame with variable columns plus `option_*` / `is_missing`
    columns (same shape as `as_flat(..., keep_empty = TRUE)`);
  - a named list of two data frames with `variables` and `choices` elements
    (same shape as `as_split()`).
  - File paths remain supported for `format = "tabular"` (`.csv` / `.xlsx`).
- `write_dict()` still writes a `<wireframe_dict>` to a file path only; users
  use `as_flat()` / `as_split()` for in-memory shapes.
- `source_format` metadata uses canonical names (`"tabular"`, `"datadict_yaml"`).

## Non-Goals

- New adapters or changes to REDCap/DHIS2/Go.Data/CDISC/ODK behavior.
- In-memory write functions.
- Keeping backward-compatible format aliases.

## Constraints

- R >= 3.6, no new dependencies.
- Preserve existing CSV/XLSX round-trip behavior and encoding/leading-zero logic.
- `.xls` writes remain blocked; tabular read/write requires `.csv` or `.xlsx`.
- Do not commit unless asked.

## Approaches Considered

1. Keep aliases and only change docs. Rejected: user wants canonical format names
   removed, not just documented differently.
2. Accept in-memory tabular shapes through new public functions. Rejected:
   `read_dict()` already is the facade; accepting data frames/lists there keeps
   API small.
3. Canonical format names + `read_dict()` in-memory tabular input + internal
   `read_dict_tabular()` / `write_dict_tabular()`. Chosen.

## Decisions

- `read_dict_tabular(input)` dispatches:
  - data.frame -> flat renesting;
  - named list containing `variables` and `choices` data frames (case-insensitive
    names) -> two-sheet builder;
  - character path -> `.csv` vs `.xlsx` by extension; other extension errors
    clearly; path existence validated.
- `write_dict_tabular(dict, path)` dispatches by `.csv` / `.xlsx`; other
  extensions error clearly; `.xls` blocked with legacy message.
- Rename adapter entry functions in `R/adapter_datadict.R` to
  `read_dict_datadict_yaml()` / `write_dict_datadict_yaml()` and set
  `source_format = "datadict_yaml"`. Internal helper names may remain.
- Rename `R/adapter_tabular.R` entry functions to `read_dict_tabular()` /
  `write_dict_tabular()`; split XLSX two-sheet reading into a reusable
  `dict_from_split_frames(vars, chs, source_format = "tabular")`.
- No new public functions beyond existing `read_dict()` / `write_dict()`.
