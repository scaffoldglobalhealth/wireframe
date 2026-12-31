# Suggest and Apply Restrictions Design (Issue #3)

**Date:** 2026-12-31
**Status:** Approved for planning

## Intent

After a user runs `gen_dict()`, provide helper functions to suggest and apply
dictionary rules (`relevant`, `constraint`, `min`, `max`, and optionally
`constraint_message`). Rule inference is no longer automatic in `gen_dict()`.
Users review suggestions in a numbered dataframe, filter the rows they want, and
apply them explicitly. Users can also supply their own rule dataframes.

## Goals

- Remove `constraints` and all automatic rule inference from `gen_dict()`.
- Add exported `suggest_restrictions(dict, x = NULL, rules = NULL)`.
- Add exported `apply_restrictions(dict, rules)`.
- Use one shared rule dataframe format for both functions.
- Validate user-supplied rules with clear row-specific errors.
- Provide built-in name/type/order heuristics: observed bounds (optional `x`),
  age and month bounds, sex-to-pregnancy relevance, date pair ordering, and
  yes/no follow-up relevance.
- Flag existing target values in suggestions; appending existing expressions
  warns in apply; min/max overwrites existing values.

## Non-Goals

- Cleaning-script parsing/inference (deferred).
- Default `constraint_message` values for suggestions.
- Automatic rule changes during `gen_dict()`.
- Onset/admission date ordering (direction is ambiguous; excluded).

## Shared Rule Dataframe Format

Required columns:

- `table`: character, existing table name.
- `name`: character, existing variable in that table.
- `restriction_type`: one of `"relevant"`, `"constraint"`, `"min"`, `"max"`.
- `value`: character expression/value in the canonical mini-DSL for
  `relevant`/`constraint` or a bound string for `min`/`max`.

Optional columns:

- `reason`: character; `NA`/missing defaults to `"user-supplied"`.
- `constraint_message`: character scalar or `NA`; only allowed on
  `restriction_type == "constraint"` rows.

`apply_restrictions()` ignores extra columns (`id`, `note`, etc.) so filtered
`suggest_restrictions()` output can be passed directly.

## Validation Rules

Both functions validate rule dataframes against `dict` and `stop()` with a
message identifying the offending row number and reason when:

- `rules` is not a data frame or lacks required columns.
- Any required field is `NA`/blank/wrong type.
- `restriction_type` is not one of the four allowed values.
- `(table, name)` does not exist in the dictionary.
- A `relevant`/`constraint` expression fails `expr_parse()` or references a
  variable not present in the same table.
- A `min`/`max` value fails `parse_bound_value()` for the target variable's
  type, or the target type is not `integer`, `decimal`, `date`, or `datetime`.
- Optional columns have invalid types; `constraint_message` is supplied on a
  non-constraint row.
- More than one `min` or more than one `max` row targets the same variable in
  one call (ambiguous). Multiple `constraint`/`relevant` rows are allowed.

## `suggest_restrictions(dict, x = NULL, rules = NULL)`

- Read-only; returns a tibble with columns:
  `id`, `table`, `name`, `restriction_type`, `value`, `reason`, `note`,
  `constraint_message`.
- `id` is sequential `1..n` over output rows.
- `note` is `NA_character_` unless the target dictionary column already has a
  non-blank value, in which case it is
  `"Existing <restriction_type>: <value>"`.
- `constraint_message` is `NA_character_` unless supplied in `rules`.
- If `rules` is supplied: validate it, replace all built-in heuristics, and
  ignore `x`. Missing/`NA` reasons become `"user-supplied"`.
- When `rules` is `NULL`, use built-in default heuristics (below).

### `x` Handling for Observed Bounds

- `x` may be a data frame (assigned to `"main"` if present in `dict`, otherwise
  the first dictionary table) or a named list of data frames matching table
  names. Invalid input errors. Source columns whose class does not match the
  dictionary type are skipped (e.g. character/factor for numeric, character for
  date, date for integer).
- For matching table/column pairs and types `integer`, `decimal`, `date`, and
  `datetime`, propose `min` and `max` from observed non-missing values when at
  least two distinct values exist, using the previous `gen_dict()` rounding:
  - integer: floor(min), ceiling(max)
  - decimal: exact min/max when range < 1e-2, else outward rounding to 1e-4
  - date: `YYYY-MM-DD`
  - datetime: `YYYY-MM-DDTHH:MM:SS`
  - reason: `"observed range"`.
- Observed bounds for a variable suppress fixed age/month bounds for that same
  variable. Missing columns/tables are skipped.

### Built-In Default Heuristics (when `rules = NULL`)

1. Observed bounds from `x`, when available.
2. Age-like numeric/integer variables whose normalised name matches token `age`
   (and have no observed bounds): `min = "0"`, `max = "120"`, reason
   `"heuristic: age bounds"`.
3. Month-like numeric/integer variables whose normalised name matches token
   `month` or `months` (and have no observed bounds): `min = "0"`,
   `max = "12"`, reason `"heuristic: month bounds"`.
4. Sex-to-pregnancy relevance, preserving the old `gen_dict()` behaviour:
   detect sex column with existing `match_sex_col()` patterns, require
   `type == "select_one"` and a valid mini-DSL identifier, find female option
   value, and for each pregnancy-like variable (`is_preg_col()`) suggest
   `relevant = "<sex> == <female>"`, reason `"heuristic: sex-pregnancy"`.
5. Date-pair constraints (same table, date/datetime variables, valid mini-DSL
   identifiers):
   - admission/discharge: on the discharge variable,
     `<discharge> >= <admission>`, reason
     `"heuristic: admission/discharge dates"`.
   - birth/death: on the death variable, `<death> >= <birth>`, reason
     `"heuristic: birth/death dates"`.
   - No onset/admission pair.
6. Yes/no follow-up relevance:
   - Detect yes/no variables: `boolean`, or `select_one` with option
     codes/labels matching yes (`yes`, `y`, `true`, `1`) and no (`no`, `n`,
     `false`, `0`).
   - For each later variable in the same table whose normalised name matches
     the yes/no variable name as a token (or, for names matching
     `vaccin*`/`immuni*`, has token `dose`/`doses`), suggest `relevant`:
     - follow-up name tokens containing `reason`, `why`, `not`, or `no` ->
       equals the no value (`"<var> == <no>"` or `"<var> == false"` for
       boolean).
     - otherwise equals the yes value (`"<var> == <yes>"` or
       `"<var> == true"`).
     - reason: `"heuristic: yes/no follow-up"`.
- Deduplicate identical `(table, name, restriction_type, value)` rows keeping
  the first; order deterministically by rule category, then dictionary row
  order within each category.

## `apply_restrictions(dict, rules)`

- Validate `dict` and `rules` using the shared validation rules.
- Rules grouped by `(table, name)` in first-seen order:
  - `constraint`: combine multiple new values with `and`, wrapping each part
    in parentheses when more than one part is present. If an existing
    non-blank constraint exists, include it as the first part and emit a single
    `warning()` listing all appended existing expressions. Non-`NA`
    `constraint_message` values from selected constraint rows are combined
    (unique, `"; "` separator) and written; if none supplied, existing
    `constraint_message` is unchanged.
  - `relevant`: same combine-with-`and` and warning-on-existing behaviour.
  - `min`/`max`: overwrite existing values directly (no warning; user chose
    them).
- Validate the resulting dictionary (`validate_dict(dict, error = TRUE)`) and
  return it. No new meta/audit fields.

## Constraints

- R >= 3.6, no new dependencies.
- Move `match_sex_col()`, `match_female_val()`, `is_preg_col()` from
  `R/gen_dict.R` into `R/restrictions.R`.
- Reuse normalisation/token helpers from `R/sanitise.R`.
- Do not commit unless asked.
