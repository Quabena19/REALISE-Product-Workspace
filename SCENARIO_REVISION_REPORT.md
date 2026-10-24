# Questionnaire scenario revision — October 22, 2026

Implemented against the existing application v0.4.0 / response schema 2.4.0 workspace. New saves use schema **2.5.0**; the application release identifier remains 0.4.0. Existing local changes were retained.

**Verification passed: 92 R test blocks / 3,404 expectations; all 27 R files parsed; the Shiny application constructed successfully. No failures, errors, skips or test warnings. All three JavaScript suites and 238 independent export artifact checks also passed.**

## Delivered behavior

| Question | Numeric response | Exclusive options |
|---|---|---|
| **3.2.3 length of ART free control** | 1–20 years, step 1 | Less than 1 year; More than 20 years |
| **How frequent is follow-up required?** | Every 1–12 months, step 1 | More than 12 months |
| Number of inpatient admissions | 1–10 admissions, step 1 | 0 admissions; More than 10 |
| Number of outpatient treatment visits | 1–10 visits, step 1 | 0 visits; More than 10 |

Each question has compact Pessimistic, Realistic and Optimistic controls, with independent answers and no explanatory copy beneath those headings. Moving a slider clears its scenario's option; selecting an option clears its numeric response. Unchecking an option or using Clear response returns to unanswered. A neutral thumb position does not imply an answer. Zero is an explicit numeric answer for encounters.

Control length appears only for ART-free viral control. Its hidden draft survives outcome and product switching. Existing sustained-control elicitation moves to **3.2.4**; the existing P20/P50/P80 inputs, five follow-up times, denominators, calculations, warning behavior and measurement definitions remain unchanged. Eradication retains its existing 3.2.3 cumulative-loss block. The four new questions use independent scenarios without assigning them percentile identities or imposing ordering.

## Data and exports

- New responses use `{type, value, category}` objects. Types are numeric, category or unanswered; unused fields are null. Out-of-range codes never become numeric boundary values.
- Schema 2.4.0 percentiles and categorical eligibility restore normally. Earlier monitoring selections and encounter text retain their original values in `historical_questionnaire_responses` and the full `legacy_session`; newly introduced scenarios start unanswered. Existing older archives remain intact through repeated recovery.
- Invalid current scenario values/shapes are preserved in the source archive and restore as unanswered. Session/product identity checks also cover the new historical archive.
- Excel, consolidated CSV, normalized CSV, JSON and ZIP outputs include the new responses. Excel keeps readable question/scenario tables and the complete hidden Recorded data source ledger.
- `scenario_responses.csv` combines all active new question/scenario observations. `regimen.csv` uses long-format encounter/scenario rows plus historical prose rows. `delivery_requirements.csv` retains delivery metadata and adds follow-up scenario rows. IDs, units, response types, values, categories/labels, missing status and source/history fields distinguish records.
- Product isolation, restoration messages, autosave, partial exports, save destinations and the existing bundle architecture remain in use.

## Modified files

| Area | Files changed for this revision |
|---|---|
| Configuration and definitions | `config.R`, `R/constants.R` |
| Collection, validation and restoration | `R/helpers.R`, `R/data_model.R`, `R/recovery_helpers.R` |
| Controls, review and presentation | `R/ui_helpers.R`, `app.R`, `www/app.js`, `www/styles.css` |
| Workbook and consolidated exports | `R/excel_export_helpers.R`, `R/consolidated_export_helpers.R` |
| R regression coverage | `tests/testthat/helper-setup.R`, `test-data-model.R`, `test-validation.R`, `test-workflow.R`, `test-restoration.R`, `test-export.R`, `test-excel-export.R`, `test-consolidated-export.R`; new `test-scenario-responses.R` |
| JavaScript coverage | `tests/js/scenario-slider-binding.test.cjs`; new `tests/js/bounded-scenario-binding.test.cjs` |
| Documentation | `README.md`, `INSTRUMENT_MAPPING.md`, `CHANGELOG.md`, this report |

The existing generic JSON/CSV writers and ZIP/save pipeline automatically include the additional normalized table. Historical fixtures and unrelated application components were retained.

## Verification

- New scenario and live restoration checks: **16 test blocks / 928 assertions passed**, with no failures, errors or test warnings.
- Focused workbook, consolidated CSV, ZIP and historical compatibility checks: **136 assertions passed**.
- All three JavaScript suites passed: existing probability sliders; clinical eligibility exclusivity; new bounded scenario controls. New binding coverage includes all 12 scenario controls, every integer in each range, category/zero exclusivity, clear, restoration and malformed-object rejection.
- Browser checks confirmed compact three-column controls, the exact corrected length label, all response types, clear/exclusivity, product isolation, conditional hiding for eradication and unchanged hidden drafts when ART-free control is reselected.
- Synthetic exported files passed **238 independent artifact checks**, including CSV uniqueness and typing, JSON recovery, readxl cell values/types, hidden source reconstruction and ZIP payload consistency.
- Complete `validate_project.R` regression run: **92 blocks / 3,404 expectations passed**, all 27 R files parsed, and `app.R` constructed a Shiny application object. No failures, errors, skips or test warnings. Log: [scenario-final-validation.log](.validation/scenario-final-validation.log); per-group counts: [scenario-final-group-counts.csv](.validation/scenario-final-group-counts.csv).
- Final fresh scenario run passed all **485 assertions**, followed by additional malformed-triplet validation, workbook and normalized-CSV checks: [scenario-final-focused.log](.validation/scenario-final-focused.log).

Regression review found and corrected a partial-record workbook issue: records needing a recovery archive could omit the validation summary. Partial exports again include the explicit not-evaluated status and incomplete-record message. Malformed scenario sources and questionnaire-only archives also have targeted recovery coverage.

Synthetic evidence is in [`outputs/scenario_revision_validation/`](outputs/scenario_revision_validation/): workbook, consolidated CSV, all 16 normalized CSVs, JSON, ZIP, validation notes/checks and a browser preview. The sample has **33 unique active scenario rows: 27 numeric, 5 categories and 1 unanswered, including 2 explicit zeros**. Its validation report has **0 errors and 1 intentional missing-answer warning** for Product 1 outpatient visits / Optimistic. These are synthetic responses, with no participant data.

## Unresolved issues

None identified. Verification used synthetic records and local test destinations. The temporary browser test server was stopped after verification.
