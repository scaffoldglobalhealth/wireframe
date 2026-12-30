# Test Fixtures

These real-world data dictionaries are used strictly as round-trip, simulation,
and sanitisation test fixtures for `wireframe`. No upstream code is copied into
`wireframe`. GPL-3 licensed upstream fixtures (`MSF-*.xlsx`, `WHO-godata-*.json`)
are included for now to exercise real-world round-trips and may be removed or
externalised before CRAN release.

## ODK XLSForm
- `MSF-outbreak-intersectional-dict.xlsx` — MSF Intersectional outbreak dictionaries (`sheet = "Cholera"`). Source: [`R4EPI/epidict`](https://github.com/R4EPI/epidict) (`inst/extdata/MSF-outbreak-intersectional-dict.xlsx`, GPL-3).
- `MSF-survey-dict.xlsx` — MSF OCA survey dictionaries (`sheet = "Mortality"`). Source: [`R4EPI/epidict`](https://github.com/R4EPI/epidict) (`inst/extdata/MSF-survey-dict.xlsx`, GPL-3).

## WHO Go.Data
- `WHO-godata-cholera.json` — WHO Go.Data Cholera outbreak template bundle (`outbreakTemplates`, `translations`, `referenceData`). Source: [`WorldHealthOrganization/GoDataSource-API`](https://github.com/WorldHealthOrganization/GoDataSource-API) (`server/install/scripts/migrations/2.45.0/data/templates/cholera.json`, GPL-3.0).
- `WHO-godata-measles.json` — WHO Go.Data Measles / Rubella outbreak template bundle (28 case investigation questions, multilingual tokens). Source: [`WorldHealthOrganization/GoDataSource-API`](https://github.com/WorldHealthOrganization/GoDataSource-API) (`server/install/scripts/migrations/2.45.0/data/templates/measles.json`, GPL-3.0).

## DHIS2
- `MSF-outbreak-dhis2-dict.xlsx` — MSF OCA DHIS2 outbreak dictionary export (`sheet = "Cholera"` + `OptionCodes`). Source: [`R4EPI/epidict`](https://github.com/R4EPI/epidict) (`inst/extdata/MSF-outbreak-dict.xlsx`, GPL-3).
- `dhis2-pregnancy-metadata.json` — DHIS2 metadata JSON (`dataElements`, `trackedEntityAttributes`, `optionSets`, top-level `options`). Source: [`dhis2/synthetic-db-generator`](https://github.com/dhis2/synthetic-db-generator) (`examples/pregnancy/metadata.json`, BSD-3-Clause).

## `tidyverse/data-dict` (`data-dict.yaml`)
- `tidyverse-otters-datadict.yaml` — Multi-table Alaska sea otters example (5 tables, parameterized types like `number(quantity)`, named-map enums, list constraints, relationships). Source: [`tidyverse/data-dict`](https://github.com/tidyverse/data-dict) (`site/examples/otters.yaml`).

## REDCap
- `redcap-validation-types.csv` — REDCap field & text validation type showcase. Source: [`OuhscBbmc/REDCapR`](https://github.com/OuhscBbmc/REDCapR) (`inst/test-data/projects/validation-types-1/dictionary.csv`).
- `redcap-simple.csv` — Simple multi-form REDCap dictionary with identifiers and checkbox/radio fields. Source: [`OuhscBbmc/REDCapR`](https://github.com/OuhscBbmc/REDCapR) (`inst/test-data/projects/simple/dictionary.csv`).

## CDISC Define-XML
- `cdisc-pilot01-define.xml` — CDISC Pilot 01 SDTM Define-XML 1.0 (22 domains, 313 domain-level variables across `ItemGroupDef`s, 226 value-level `ValueListDef` `ItemDef`s, 68 `CodeList`s). Source: [`phuse-org/phuse-scripts`](https://github.com/phuse-org/phuse-scripts) (`data/sdtm/cdiscpilot01/define.xml`, MIT).
- `cdisc-rwdl-define21.xml` — CDISC RWD Lineage Example 1 Define-XML 2.1 (`CE` domain). Source: [`cdisc-org/DataExchange-RWD-Lineage`](https://github.com/cdisc-org/DataExchange-RWD-Lineage) (`examples/example1/data/define/define.xml`, MIT).
