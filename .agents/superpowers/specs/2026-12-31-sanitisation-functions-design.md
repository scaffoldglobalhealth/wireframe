# Sanitisation Functions Design (Issue #2)

**Date:** 2026-12-31
**Status:** Approved for planning

## Intent

Replace automatic privacy sanitisation with two explicit, standalone functions so
users decide which variables are identifiers/PII and therefore cannot have their
contents shared in a dictionary or in generated synthetic data. Automatic
name-based guessing can over-flag things such as place names, so detection is
only a suggestion.

## Goals

- Remove the `sanitise` and `min_count` arguments from `gen_dict()`.
- Remove `sanitise_dict()`, rare-category suppression, and bound coarsening.
- Add exported `suggest_sanitisation(dict, terms = NULL)`:
  - takes only a `<wireframe_dict>` and returns a numbered tibble without
    modifying the dictionary;
  - columns: `id`, `table`, `name`, `reason`, `note`;
  - `id` is sequential `1..n` over suggested rows;
  - default metadata heuristics: `unique = TRUE`, REDCap `ext$identifier`
    (`y`/`yes`/`true`/`1`), REDCap validation types beginning with
    email/phone/zipcode/postalcode/ssn/mrn/vmrn/signature, REDCap field type
    `notes`, DHIS2 confidential, and `geopoint` type;
  - default name terms (token-bounded, case-insensitive on normalised names):
    `id`, `hhid`, `mrn`, `ssn`, `name`, `firstname`, `lastname`, `surname`,
    `dob`, `birth`, `birthdate`, `phone`, `tel`, `email`, `address`,
    `village`, `facility`, `clinic`, `hospital`, `postcode`, `zipcode`,
    `passport`, `gps`, `coord`, `lat`, `lon`, `latitude`, `longitude`, `note`,
    `comment`, `remarks`, `free_text`;
  - defaults are the previous name-heuristic terms (without `prenom`; users
    can pass language-specific terms such as `prenom` via `terms`);
  - terms are normalised with the same camelCase/punctuation normaliser as
    variable names, then matched token-bounded and case-insensitively;
  - when `terms` is supplied it **replaces** the default name terms; metadata
    heuristics still run;
  - `reason` records the matched heuristics, joined with `"; "`, using
    `name_term:<term>`, `unique`, `identifier`, `redcap_validation:<value>`,
    `redcap_field_type:notes`, `dhis2_confidential`, `geopoint`;
  - `note` is `NA_character_` if no expression in the same table references the
    variable; otherwise lists references as
    `<table>.<name> (relevant|constraint|raw_relevant|raw_constraint)` joined
    with `", "`. Parseable expressions use `ast_vars()`; unparseable/raw
    expressions use token-bounded literal matching.
- Add exported `apply_sanitisation(dict, vars, table = NULL)`:
  - `vars` accepts either a character vector of variable names or a dataframe
    with `table` and `name` columns (e.g. a filtered `suggest_sanitisation()`
    result);
  - character selections that match the same name in multiple tables error
    unless `table` is supplied;
  - unknown `table`/`name` selections and empty selections error;
  - selected variables keep `name`, `label`, and `description`;
  - options are cleared and type becomes `text` when options were present;
    `min`/`max` are cleared; non-structural `ext` entries are stripped while
    keeping the structural allow-list and keeping `raw_relevant` /
    `raw_constraint`;
  - `relevant`/`constraint` columns and expression content are never modified;
  - appends one `sanitised_pii` row per selected variable to
    `dict_meta(dict)$privacy_audit` (`table`, `name`, `action`, `detail`),
    sets `dict_meta(dict)$sanitised = TRUE`, and returns the dictionary.
- Keep `gen_dict()` itself and leave `gen_data()` behaviour unchanged.
- No read/write function gains a sanitisation argument; there is none today.

## Non-Goals

- Rare-category suppression and numeric/date bound coarsening.
- Rewriting or scrubbing expression literals when sanitising a variable.
- Changing synthetic data generation.
- Inferring PII from raw data values inside `suggest_sanitisation()`.

## Constraints

- R >= 3.6, base R plus existing Imports (`dplyr`, `tibble`, `stats`,
  `tools`, `utils`); no new dependencies.
- Resulting dictionaries must pass `validate_dict()`.
- Audit details must not include raw PII values.
- Do not commit changes (repository workflow preference).

## Approaches Considered

1. Keep `sanitise_dict()` automatic and add a wrapper. Rejected: automatic
   application causes false positives and keeps sanitisation coupled to
   inference.
2. One function that suggests and applies with confirmation. Rejected: the user
   wants to inspect/filter a suggestion table first.
3. Separate `suggest_sanitisation()` (inspect only) and `apply_sanitisation()`
   (explicit selection). Chosen.
4. For expressions, rewriting literals with placeholders was rejected because
   the literal would still leak in the dictionary and skip logic would silently
   compare against wrong values. Chosen: leave expressions untouched and warn
   through the `note` column.
5. For custom terms, additive terms were rejected in favour of replacement so
   users have full control; defaults are documented.

## Left to the Builder

- Test coverage for the new functions, removal of old tests, documentation and
  reference pages.
