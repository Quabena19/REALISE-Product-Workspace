# Total Duration of Treatment — October 23, 2026

Added **Total Duration of Treatment** immediately after the unchanged definition in **3.6 Regimen Characterization**, for Products 1–5. It uses the existing bounded slider component and styling. Pessimistic, Realistic and Optimistic each have an independent 1–12 month slider with 1 month steps and the two checkboxes `<1 month` and `>12 months`. No definitions or interpretations of these headings were added.

Each estimate starts unanswered. A checked boundary replaces the numeric answer and clears the other checkbox; moving the slider clears boundary selections. The existing Clear response button returns the estimate to unanswered.

## Response storage and exports

The additive optional field `regimen.treatment_duration` contains three distinct responses: `pessimistic`, `realistic` and `optimistic`. Each uses the existing typed response object:

| Recorded state | type | value | category |
| --- | --- | --- | --- |
| Below 1 month | category | null | below_1_month |
| Whole months from 1 through 12 | numeric | 1–12 | null |
| Above 12 months | category | null | above_12_months |
| Unanswered | unanswered | null | null |

The fields participate in input-state capture, session JSON, manual saves, automatic backups, JSON recovery, product review, normalized `regimen.csv` and `scenario_responses.csv`, the final consolidated CSV, and the formatted Product worksheets in Excel. CSV rows use `regimen.treatment_duration`, a separate scenario identifier, month units, response type, numeric value, category, category label and response status. Excel shows each scenario's response, unit and type. The hidden Recorded data worksheet continues to retain the complete source record.

This is an optional addition within schema 2.5.0; no version migration is required. Earlier 2.5.0 saves open with all three new responses unanswered and retain their existing answers. Recovery of older schemas continues through the established compatibility paths. Retired duration values and units are never inferred as answers to these new questions.

## Files modified for this request

| File | Change |
| --- | --- |
| `R/ui_helpers.R` | Insert the subsection using the existing slider component. |
| `R/constants.R` | Define the duration question, month range and two categories. |
| `R/helpers.R` | Read the new regimen field through the existing scenario helpers. |
| `R/data_model.R` | Collect the three responses and include duration rows in regimen exports. |
| `R/recovery_helpers.R` | Allow earlier 2.5.0 saves to omit the added field. |
| `R/excel_export_helpers.R` | Add the formatted duration scenario block before component administrations. |
| `R/consolidated_export_helpers.R` | Export typed duration scenario rows without duplicate generic rows. |
| `app.R` | Include the three estimates in product review. |
| `tests/js/bounded-scenario-binding.test.cjs` | Exercise duration sliders, checkbox transitions and independent restoration. |
| `tests/testthat/test-treatment-duration.R` | Add UI placement, independent collection, validation and save/reopen tests. |
| `tests/testthat/test-treatment-duration-export.R` | Add actual CSV/Excel readback, category/status and compatibility tests. |
| `tests/testthat/test-restoration.R` | Check server restoration messages for duration responses and blank inactive products. |
| `tests/testthat/test-workflow.R` | Cover navigation, manual save and autosave with duration responses; update the unanswered-control count. |
| `tests/testthat/test-consolidated-export.R` | Update the expected count for the added scenario rows. |
| `tests/testthat/test-export.R` | Update the normalized export row count for the added duration scenarios. |
| `TREATMENT_DURATION_REVISION_REPORT.md` | Record implementation, scope and validation. |

An ignored verification runner and results are retained under `.validation/`. Existing uncommitted work was preserved. The regimen definition, component fields, treatment-encounter sliders, production JavaScript and CSS were not changed by this request. No commit or push was made.

## Validation

- R syntax validation passed for all 29 R files found by `validate_project.R`.
- The full R suite ran 100 test blocks. One old normalized-export row-count assertion expected 33 rows; the nine added duration rows correctly increase this to 42. The expectation was updated, and the complete `test-export.R` file was rerun successfully. Final per-file results total **3,683 passing assertions**, with **0 failures, 0 errors, 0 test warnings and 0 skipped tests**.
- The two new duration test files contribute 240 passing assertions across 8 blocks. They cover exact UI placement and controls, all numeric month values and invalid domains, independent scenarios/products, every recorded state, save/reopen, old saves, final CSV readback, Excel worksheet readback, hidden source JSON and invalid-observation handling.
- Shiny server tests verified duration restoration messages, blank controls for omitted products, navigation, manual save and timed autosave/recovery.
- `app.R` constructed a `shiny.appobj` successfully after the corrected export regression rerun.
- All three existing JavaScript scripts passed: `scenario-slider-binding.test.cjs`, `eligibility-exclusivity.test.cjs` and `bounded-scenario-binding.test.cjs`. The bounded script now covers fifteen independent controls, including numeric/category overrides, both checkbox switching directions, slider clearing, unanswered initialization, clearing and restoration.
- `git diff --check` passed for the tracked implementation and regression files touched by this request.

Evidence is retained under `.validation/`: `treatment-duration-validation.log`, `treatment-duration-export-rerun.log` and `treatment-duration-effective-results.csv`. The first log retains the original row-count test failure for an accurate audit trail; the rerun log and effective results record its correction. R emitted startup locale messages before the validation runner selected the supported Windows UTF-8 locale; there were no test warnings.

**Outstanding issues:** None found. Validation used rendered UI structure, JavaScript input-binding tests, Shiny server tests and saved-file readback; it did not include a manual browser walkthrough.
