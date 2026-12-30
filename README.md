# wireframe

Lightweight, format-neutral data dictionaries and schema-driven synthetic data
generation for epidemiology and global health workflows.

`wireframe` reads and writes multiple dictionary formats behind a single
two-verb facade (`read_dict()` / `write_dict()`), stores them in a canonical
`tibble` subclass (`<wireframe_dict>`) that works seamlessly with `{dplyr}`,
`{matchmaker}`, and `{labelled}`, infers privacy-sanitised dictionaries from
existing data frames (`gen_dict()` / `sanitise_dict()`), and generates
schema-driven synthetic datasets (`gen_data()`).

## Status

Early development (Phases 0–2):

- Canonical `<wireframe_dict>` `tibble` subclass with lossless `ext` container,
  `validate_dict()`, `as_flat()`, `as_split()`, and `dplyr` class preservation.
- Language-neutral boolean mini-DSL for `relevant` skip logic and `constraint`
  rules (with safe base-R recursive-descent parser/evaluator and ODK XPath
  translation).
- Format adapters: **ODK XLSForm** (`.xlsx`, preserving groups, repeats,
  multilingual `label::<lang>`, and extra columns) and generic **CSV** /
  two-sheet **XLSX**.
- Dictionary inference (`gen_dict()`) from single data frames or named lists of
  data frames (reading `haven`/`labelled` attributes directly) with privacy
  sanitisation (`sanitise_dict()`).
- `{labelled}` / `{haven}` metadata application (`apply_labels()`).
- Layer 1 automatic synthetic data generation (`gen_data()`) across single- and
  multi-table dictionaries with topological skip-logic and constraint
  enforcement.

Language-agnostic specifications live under [`spec/`](spec/).

## Quick start

```r
library(wireframe)

# Read an ODK XLSForm into canonical <wireframe_dict>
dict <- read_dict("survey.xlsx")
validate_dict(dict)

# Infer a sanitised dictionary from an existing data frame
d <- gen_dict(my_linelist, sanitise = TRUE)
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
