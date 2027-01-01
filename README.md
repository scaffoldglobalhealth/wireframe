# wireframe

Lightweight, format-neutral data dictionaries and synthetic data for
epidemiology and global health workflows.

`wireframe` reads and writes several dictionary formats behind one pair of
functions (`read_dict()` / `write_dict()`), stores them in a standardised
tibble-based `<wireframe_dict>` object that works with `{dplyr}`,
`{matchmaker}`, and `{labelled}`, creates dictionaries from existing data
frames (`gen_dict()`) with user-guided sanitisation of identifiable
information (`suggest_sanitisation()` / `apply_sanitisation()`) and rule
suggestions (`suggest_restrictions()` / `apply_restrictions()`), and generates
synthetic datasets (`gen_data()`).

## Status

Early development (Phases 0–4a):

- Standardised `<wireframe_dict>` object: a tibble with nested `options`,
  format-specific extras kept in `ext`, `as_flat()`, `as_split()`, and
  preserved class across `dplyr` operations.
- Simple shared expression syntax for `relevant` skip logic and `constraint`
  rules, with safe base-R parsing and evaluation, ODK XPath, and REDCap
  branching-logic translation.
- Format adapters (7 formats behind `read_dict()` / `write_dict()`):
  - **ODK XLSForm** (`.xlsx`, keeping groups, repeats, multi-form `sheet =`,
    multilingual `label::<lang>`, and extra columns)
  - **Tabular** (`format = "tabular"`: flat CSV or two-sheet XLSX
    `variables` / `choices`; `read_dict()` also accepts a flat data frame or a
    named list of `variables` / `choices` data frames)
  - **`data-dict.yaml`** (`format = "datadict_yaml"`, `tidyverse/data-dict`
    v0.1.0)
  - **REDCap** (18-column CSV/XLSX, branching logic translation, `Identifier?`
    metadata)
  - **DHIS2** (metadata JSON and `OptionCodes` XLSX, requires `{jsonlite}` /
    `{readxl}` / `{writexl}`)
  - **WHO Go.Data** (outbreak template JSON with nested `additionalQuestions`,
    requires `{jsonlite}`)
  - **CDISC Define-XML** (1.0/2.0/2.1 / ODM 1.3 XML, requires `{xml2}`)
- Creating dictionaries (`gen_dict()`) from single data frames or named lists
  of data frames (reading `haven` / `labelled` attributes directly), with
  user-guided sanitisation of identifiable information
  (`suggest_sanitisation()` / `apply_sanitisation()`) and suggestions for
  bounds, skip logic, and constraints (`suggest_restrictions()` /
  `apply_restrictions()`).
- `{labelled}` / `{haven}` metadata application (`apply_labels()`).
- Automatic synthetic data generation (`gen_data()`) for single- and
  multi-table dictionaries, respecting skip logic and constraints.
- Companion association files (`gen_assoc()`, `read_assoc()`, `write_assoc()`)
  with privacy review (`suggest_assoc_sanitisation()` /
  `apply_assoc_sanitisation()`) and calibrated single-table generation
  (`gen_data(dict, assoc = ...)`). The association schema lives in
  [`spec/assoc-schema.md`](spec/assoc-schema.md). See the
  [Dictionary and Association Workflow](https://scaffoldglobalhealth.github.io/wireframe/articles/association-workflow.html)
  walkthrough.

Shared specifications for other languages live under [`spec/`](spec/).

## Quick start

```r
library(wireframe)

# Read an ODK XLSForm into a standardised <wireframe_dict>
dict <- read_dict("survey.xlsx", format = "odk")

# Create a dictionary, review suggested identifiable variables, and
# sanitise selected variables
d <- gen_dict(my_linelist)
suggestions <- suggest_sanitisation(d)
chosen <- suggestions[suggestions$name %in% c("patient_name", "phone"), ]
d <- apply_sanitisation(d, chosen)

# Suggest bounds, skip logic, and constraints, review them, and apply
# selected rules
rules <- suggest_restrictions(d, x = my_linelist)
rules
chosen_rules <- rules[rules$restriction_type %in% c("relevant", "constraint"), ]
d <- apply_restrictions(d, chosen_rules)
write_dict(d, "linelist_odk.xlsx", format = "odk")

# Generate synthetic data matching types, ranges, skip logic and constraints
sim <- gen_data(d, n = 200, seed = 42)

# Extract a companion association file from data + dictionary, review
# privacy candidates, and write the file
assoc <- gen_assoc(my_linelist, d)
assoc_suggestions <- suggest_assoc_sanitisation(assoc, d)
assoc_suggestions
# assoc <- apply_assoc_sanitisation(assoc, chosen_assoc_suggestions)
write_assoc(assoc, "associations.yaml")

# Calibrated synthetic data from dictionary + association file
sim_assoc <- gen_data(d, n = 200, seed = 42, assoc = read_assoc("associations.yaml"))

# Recode or translate dataset values using {matchmaker}
flat <- as_flat(d)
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

# Add variable and value labels compatible with {labelled} / {haven}
sim_lbl <- apply_labels(sim, d, lang = "en")
```

## License

MIT © Scaffold Global Health
