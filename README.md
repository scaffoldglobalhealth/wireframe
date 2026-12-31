# wireframe

Lightweight, format-neutral data dictionaries and schema-driven synthetic data
generation for epidemiology and global health workflows.

`wireframe` reads and writes multiple dictionary formats behind a single
two-verb facade (`read_dict()` / `write_dict()`), stores them in a canonical
`tibble` subclass (`<wireframe_dict>`) that works seamlessly with `{dplyr}`,
`{matchmaker}`, and `{labelled}`, infers dictionaries from existing data
frames (`gen_dict()`) with user-guided PII sanitisation (`suggest_sanitisation()`
/ `apply_sanitisation()`) and rule suggestions (`suggest_restrictions()` /
`apply_restrictions()`), and generates schema-driven synthetic datasets
(`gen_data()`).

## Status

Early development (Phases 0–3):

- Canonical `<wireframe_dict>` `tibble` subclass with lossless `ext` container,
  `validate_dict()`, `as_flat()`, `as_split()`, and `dplyr` class preservation.
- Language-neutral boolean mini-DSL for `relevant` skip logic and `constraint`
  rules (with safe base-R recursive-descent parser/evaluator, ODK XPath, and
  REDCap branching logic translation).
- Format adapters (7 formats behind `read_dict()` / `write_dict()`):
  - **ODK XLSForm** (`.xlsx`, preserving groups, repeats, multi-form `sheet =`,
    multilingual `label::<lang>`, and extra columns)
  - **Tabular** (`format = "tabular"`: flat CSV or two-sheet XLSX
    `variables` / `choices`; `read_dict()` also accepts a flat data frame or a
    named list of `variables` / `choices` data frames)
  - **`data-dict.yaml`** (`format = "datadict_yaml"`, `tidyverse/data-dict`
    v0.1.0, requires `{yaml}`)
  - **REDCap** (18-column CSV/XLSX, branching logic translation, `Identifier?`
    metadata)
  - **DHIS2** (metadata JSON & `OptionCodes` XLSX, requires `{jsonlite}` /
    `{readxl}` / `{writexl}`)
  - **WHO Go.Data** (outbreak template JSON with nested `additionalQuestions`,
    requires `{jsonlite}`)
  - **CDISC Define-XML** (1.0/2.0/2.1 / ODM 1.3 XML, requires `{xml2}`)
- Dictionary inference (`gen_dict()`) from single data frames or named lists of
  data frames (reading `haven`/`labelled` attributes directly) with explicit
  PII sanitisation (`suggest_sanitisation()` / `apply_sanitisation()`) and
  rule suggestions (`suggest_restrictions()` / `apply_restrictions()`).
- `{labelled}` / `{haven}` metadata application (`apply_labels()`).
- Layer 1 automatic synthetic data generation (`gen_data()`) across single- and
  multi-table dictionaries with topological skip-logic and constraint
  enforcement.

Language-agnostic specifications live under [`spec/`](spec/).

## Quick start

```r
library(wireframe)

# Read an ODK XLSForm into canonical <wireframe_dict>
dict <- read_dict("survey.xlsx", format = "odk")
validate_dict(dict)

# Infer a dictionary, review PII suggestions, and sanitise selected variables
d <- gen_dict(my_linelist)
suggestions <- suggest_sanitisation(d)
chosen <- suggestions[suggestions$name %in% c("patient_name", "phone"), ]
d <- apply_sanitisation(d, chosen)

# Suggest validation/skip-logic rules, review, and apply selected rules
rules <- suggest_restrictions(d, x = my_linelist)
rules
chosen_rules <- rules[rules$restriction_type %in% c("relevant", "constraint"), ]
d <- apply_restrictions(d, chosen_rules)
write_dict(d, "linelist_odk.xlsx", format = "odk")

# Generate synthetic data matching types, bounds, skip logic & constraints
sim <- gen_data(dict, n = 200, seed = 42)

# Recode or translate dataset values using {matchmaker}
flat <- as_flat(dict)
sim_fr <- matchmaker::match_df(
  sim, flat,
  from = "option_code", to = "option_label_fr",
  by = "name", order = "option_order"
)

# Translate already-labelled English values to French
sim_en <- matchmaker::match_df(
  sim, flat,
  from = "option_code", to = "option_label_en",
  by = "name", order = "option_order"
)
sim_fr2 <- matchmaker::match_df(
  sim_en, flat,
  from = "option_label_en", to = "option_label_fr",
  by = "name"
)

# Apply variable & value labels compatible with {labelled} / {haven}
sim_lbl <- apply_labels(sim, dict, lang = "en")
```

## License

MIT © Scaffold Global Health
