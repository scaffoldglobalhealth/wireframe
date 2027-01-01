# wireframe Data Dictionary Schema (v0.1.0)

This specification defines the shared data dictionary format used by
`wireframe` across R (reference implementation), Python, and Julia.

## Core Design

A dictionary is a **variable-level table** (one row per variable) paired with
optional table-level metadata (`meta`).

- Format-specific metadata that does not map to a core column is kept without
  information loss in each row's `ext` object and in `meta`.
- Choice sets for categorical variables are stored in `options` and can be
  flattened into one table or split into two related tables, `variables` and
  `choices`.
- Bounds for numeric and time-based variables live in single string columns
  `min` and `max` (parsed according to `type`).
- Complex validation and skip logic live in `constraint` and `relevant` using
  the shared expression syntax defined in [`expr-dsl.md`](expr-dsl.md).

## Core Columns

| Column | Type | Required | Description |
| :--- | :--- | :--- | :--- |
| `table` | `string` | Yes | Table, domain, or repeat-group name (default `"main"`). |
| `name` | `string` | Yes | Variable/column identifier. Unique within `table`. |
| `type` | `string` | Yes | Controlled type vocabulary (see below). |
| `label` | `string` | No | Primary human-readable variable label. |
| `label_<lang>` | `string` | No | Optional multilingual variable labels (e.g. `label_en`, `label_fr`). Placed immediately after `label`. |
| `choice_list` | `string` | No | Shared choice-set identifier (`null`/`NA` for non-categorical variables). |
| `options` | `array<object>` | Yes | Per-variable choice rows (empty for non-categorical variables). |
| `description` | `string` | No | Extended definition, prompt, or hint text. |
| `units` | `string` | No | Measurement unit (e.g. `"years"`, `"mg/dL"`, `"kg"`). |
| `required` | `boolean` | No | Whether non-missing values are required. |
| `unique` | `boolean` | No | Whether values must be unique within `table`. |
| `min` | `string` | No | Lower bound (numeric string or ISO-8601 date/datetime string). |
| `max` | `string` | No | Upper bound (numeric string or ISO-8601 date/datetime string). |
| `constraint` | `string` | No | Validation rule in the [`expr-dsl.md`](expr-dsl.md) expression syntax. |
| `constraint_message` | `string` | No | Human-readable message shown when `constraint` fails. |
| `relevant` | `string` | No | Skip/branching condition in the [`expr-dsl.md`](expr-dsl.md) expression syntax. |
| `group` | `string` | No | Logical section/form/ODK group path (e.g. `"demographics/age_block"`). |
| `ext` | `object` | Yes | Container for format-specific extras that need to survive round-trips (e.g. ODK `appearance`, `raw_relevant`, REDCap columns, DHIS2 UIDs). |

## Controlled `type` Vocabulary

| Type | Meaning | `min`/`max` format |
| :--- | :--- | :--- |
| `integer` | Whole number | Numeric string (e.g. `"0"`, `"120"`) |
| `decimal` | Floating-point number | Numeric string (e.g. `"0.5"`, `"42.0"`) |
| `text` | Free text / string identifier | Unused |
| `date` | Calendar date | ISO-8601 `"YYYY-MM-DD"` |
| `datetime` | Timestamp | ISO-8601 `"YYYY-MM-DDTHH:MM:SS"` |
| `boolean` | True / False | Unused |
| `select_one` | Single categorical choice from `options` | Unused |
| `select_multiple` | Space-separated set of codes from `options` | Unused |
| `geopoint` | Coordinate string (`"lat lon"`) | Unused |

## Nested `options` Schema

Each element of `options` contains:

| Field | Type | Description |
| :--- | :--- | :--- |
| `option_code` | `string` | Raw stored value/code. |
| `option_label` | `string` | Primary human-readable label. |
| `option_label_<lang>` | `string` | Optional multilingual labels (matching `label_<lang>` convention). |
| `option_order` | `integer` | 1-based display/factor ordering within the choice set. |
| `is_missing` | `boolean` | `true` if the code represents a missing/unknown sentinel. |

Using `option_*` prefixes guarantees that flattening `options` into the parent
variable table never collides with variable-level `label` / `label_<lang>`.

## Table-Level Metadata (`meta`)

| Key | Type | Description |
| :--- | :--- | :--- |
| `title` | `string` | Human-readable dictionary/form title. |
| `id` | `string` | Machine-readable dictionary/form identifier. |
| `version` | `string` | Dictionary version string. |
| `source_format` | `string` | Originating format (e.g. `"odk"`, `"tabular"`, `"datadict_yaml"`, `"data.frame"`). |
| `languages` | `array<string>` | Declared language codes (e.g. `["en", "fr"]`). |
| `settings` | `object` | Format-level settings (e.g. ODK `settings` sheet). |
| `relationships` | `array<object>` | Optional PK/FK links between tables (`parent_table`, `parent_key`, `child_table`, `child_key`). |
| `sanitised` | `boolean` | `true` when `apply_sanitisation()` has been applied to at least one variable. |
| `privacy_audit` | `array<object>` | Non-disclosive summary of sanitisation actions taken per variable. |

Format adapters may store additional round-trip metadata keys in `meta`
(for example, ODK's `odk_label_cols`, `odk_groups`, and `odk_repeats`).
