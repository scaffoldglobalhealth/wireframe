# wireframe Expression Syntax (v0.1.0)

A small boolean expression syntax shared across R, Python, and Julia for
`relevant` skip logic and `constraint` rules.

Simple numeric/date range bounds belong in the `min` and `max` columns rather
than in `constraint`. Use this syntax for conditional skip logic and
cross-column constraints.

## Grammar (EBNF)

```ebnf
expr     := or_expr EOF
or_expr  := and_expr ( "or" and_expr )*
and_expr := not_expr ( "and" not_expr )*
not_expr := "not" not_expr | primary
primary  := "(" or_expr ")"
          | "is_na" "(" IDENT ")"
          | "contains" "(" IDENT "," literal ")"
          | IDENT "in" "(" literal ( "," literal )* ")"
          | IDENT ( "==" | "!=" | "<" | "<=" | ">" | ">=" ) value
          | IDENT
value    := literal | IDENT
literal  := STRING | NUMBER | "true" | "false"
```

- Precedence (highest to lowest): parentheses/calls, comparisons / `in`, `not`,
  `and`, `or`.
- Strings use single or double quotes (`'female'` or `"female"`). Escape
  embedded quotes or backslashes with `\`.
- Identifiers match `[A-Za-z_][A-Za-z0-9_.]*`.
- Keywords (`and`, `or`, `not`, `in`, `is_na`, `contains`, `true`, `false`) are
  case-insensitive when parsed.

## Semantics

- **Missing values (`NA` / `None` / `missing`):**
  - Comparisons with `NA` propagate `NA` (except `is_na(col)`, which returns
    `true` for `NA` or empty string `""` and `false` otherwise).
- **Skip logic:**
  - When skip logic is evaluated, final `NA` results are treated as `false`
    (the field is not relevant / skipped).
- **Dates & datetimes:**
  - ISO-8601 string literals (`'2025-01-31'`) compared against date/datetime
    columns are parsed to dates/timestamps before comparison.
- **Multi-select membership:**
  - `contains(symptoms, 'fever')` splits space-separated `select_multiple`
    tokens and checks exact token membership (returns `false` when `symptoms`
    is `NA`).

## Examples

```text
sex == 'female' and age >= 12
status in ('confirmed', 'probable')
date_discharge >= date_admission
contains(symptoms, 'fever') and not is_na(onset_date)
```

## Format Translation Mapping

| Expression syntax | ODK XPath | REDCap (planned) | `data-dict.yaml` (planned) |
| :--- | :--- | :--- | :--- |
| `sex == 'female'` | `${sex} = 'female'` | `[sex] = 'female'` | `sex == 'female'` |
| `a != b` | `${a} != ${b}` | `[a] <> [b]` | `a != b` |
| `a and b` | `${a} and ${b}` | `[a] and [b]` | `a and b` |
| `a or b` | `${a} or ${b}` | `[a] or [b]` | `a or b` |
| `not (a)` | `not(${a})` | `not([a])` | `not (a)` |
| `contains(s, 'x')` | `selected(${s}, 'x')` | `[s(x)] = '1'` | — |
| `x in ('a', 'b')` | `(${x} = 'a' or ${x} = 'b')` | `([x] = 'a' or [x] = 'b')` | `x in ('a', 'b')` |
| `is_na(x)` | `${x} = ''` | `[x] = ''` | `x is null` |

Expressions outside this grammar (e.g. ODK `regex()`, `indexed-repeat()`,
`coalesce()`) are kept unchanged in `ext$raw_relevant` / `ext$raw_constraint`
so they can be written back later. They are skipped with a warning during
simulation.
