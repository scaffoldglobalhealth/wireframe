# Test Fixtures

These two ODK XLSForm workbooks are used strictly as real-world round-trip test
fixtures for `wireframe`:

- `MSF-outbreak-intersectional-dict.xlsx` — MSF Intersectional outbreak dictionaries (used to test `sheet = "Cholera"`).
- `MSF-survey-dict.xlsx` — MSF OCA survey dictionaries (used to test `sheet = "Mortality"`).

Source: [`R4EPI/epidict`](https://github.com/R4EPI/epidict) (`inst/extdata/`,
licensed GPL-3). No R code from `epidict` is copied into `wireframe`.
Before a pure-MIT CRAN submission, confirm upstream licence compatibility or
exclude `tests/testthat/testdata/` via `.Rbuildignore`.
