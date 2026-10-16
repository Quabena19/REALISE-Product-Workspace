# Sustained-control and interview-export handoff — 2026-10-13

The workspace now records Section 3.2.3 as conditional sustained ART-free viral-control percentages. Both scenarios use the same product's Realistic initial-success responder count from Section 3.2.2. Changing that denominator updates the question and metadata without rescaling answers. Section 3.2.2, eradication questions, product construction, navigation and the existing interaction style are preserved.

## Files changed for this handoff

| Files | Purpose |
|---|---|
| `app.R`, `R/ui_helpers.R`, `www/app.js` | Dynamic denominator text; percentage units; review of current percentages and original historical counts; consolidated CSV download. |
| `config.R`, `R/helpers.R`, `R/data_model.R`, `R/recovery_helpers.R` | Schema 2.3.0; denominator and percentage validation; explicit measurement metadata; lossless historical recovery; normalized CSV mappings. |
| `R/excel_export_helpers.R`, `R/consolidated_export_helpers.R`, `R/export_helpers.R` | Reference-style product worksheets, long-format CSV, JSON/CSV/ZIP and saved-folder integration. |
| `tests/testthat`, `tests/js`, `validate_project.R` | Denominator, missing/zero, percentage, recovery, workbook, consolidated export and existing workflow checks. |
| `README.md`, `INSTRUMENT_MAPPING.md` | Updated measurement, export and compatibility documentation. |

Earlier requested font, delivery-option and duration-field edits remain in place. Historical source records may still contain retired fields; those records remain archived rather than becoming active inputs.

## Measurement and compatibility

- New `conditional_sustained_control` values are on the 0–100 percentage scale. `80` means 80%, without automatic calculation of absolute responder counts.
- `durability_measurement` identifies the common Realistic denominator, denominator population, unit, time origin and conditional sustained-control definition. Normalized durability rows additionally identify source schema and historical status.
- Missing denominators require an initial-success response; zero denominators make the percentages undefined. Draft values remain recoverable and are explicitly flagged rather than exported as valid observations.
- Validation warns about increasing sustained-control curves and Aspirational values below Realistic. It retains original answers. Percentages outside 0–100 are invalid.
- Schemas 2.0/2.1 cumulative-loss counts and schema 2.2 sustained-control counts retain their original values and meanings. Recovery leaves the new percentage controls blank, stores the original remission assessments under `products[].historical_durability`, and retains the complete original interview under `legacy_session`.
- Historical product assessments attach only when both session code and product ID match. An archive from another session remains preserved without becoming current product observations.
- Direct historical JSON exports retain their original schema. Current normalized tables use the revised table structure with explicit historical measurement fields. Existing session/product/component join keys remain intact. Analysis must distinguish the unit, measurement definition, denominator status, source schema and historical flag.

## Delivered interview

The export uses `data/autosave/GBK-_test001_autosave.json`, source schema 2.1.0, without modifying that file. The output directory is `outputs/01a131df-3f3e-7b92-bff5-0b7f6bc6caf1/sustained-control-handoff`.

It contains one organized workbook, one consolidated CSV, an export ZIP and an `analytical` folder containing all 15 normalized CSV tables, complete JSON and the validation report. The workbook has `Section 0 & 1`, `Section 2`, `Product 1`, `Product 2`, `Product 3`, `Closing`, and a hidden `Recorded data` source archive. Product 3 and closing blanks remain unanswered.

The original interview has initial Realistic success of 30 for Product 1 and 70 for Product 2. Its durability observations remain historical cumulative-loss counts out of 100 initial responders. A separate synthetic validation dataset tests newly elicited percentages with common denominators 30 and 70; those test values do not enter the delivered interview.

## Reference discrepancies and limitations

- The original reference workbook was inspected in Microsoft Excel. Its six visible tabs and compact colored subsection tables informed the presentation.
- Product 1's manually edited reference has Realistic year-1/year-2 durability values of 80/60; the recorded source has 90/70. The export retains source values and their original loss definition. The source's year-5/year-10 values remain 60/60.
- The handoff identifies expanded Product 2 eligibility prose in the reference. The exporter retains the source's original text verbatim, without copying those expansions or adding clinical interpretations.
- Three product records are present even though only two are populated. The exporter includes the third record and marks its blanks unanswered.
- Historical durability warnings retain their cumulative-failure interpretation.
- Original interview CSV files were not present in the accessible supplied-reference or workspace directories. Source checks used the recorded workspace JSON, with normalized CSVs regenerated from it; direct comparison against those original CSV files remains unavailable.
- Computer Use was stopped by the user's physical Escape key during reference navigation. No further Excel input was issued. The updated workbook's native Microsoft Excel opening check remains incomplete; independent file import, package checks and rendered views are verified separately.

## Validation

- All eight automated test groups have passed with the final changes. The last affected export rerun passed 14 cases / 954 expectations with zero failures, errors or test warnings. The final model/recovery rerun passed 13 cases / 405 expectations, including the session/product join regression, with zero failures, errors or test warnings. Other denominator, consolidated CSV, Excel, validation and workflow groups passed in the full run.
- R syntax validation passed for 26 files. The final application startup assertion confirmed that `app.R` creates a Shiny application object. JavaScript slider checks passed, including percentage units and fractional saved-value restoration.
- Independent workbook import and rendered views passed for all six human-readable sheets. A separate new-percentage test workbook displayed common denominators of 30 and 70 correctly; it is a validation fixture and is not part of the delivered interview.
- ZIP integrity and XLSX XML checks passed. All 15 normalized CSV tables are included, and the consolidated source ledger reconstructs the original JSON exactly. The supplied historical interview produces eight longitudinal rows / 16 scenario observations, preserving all original values and loss definitions.
- Initial runs identified a historical count-unit mismatch and failures when unanswered JSON numeric fields were `null`. Both were fixed and rechecked. Reference-grouping assertions were updated to the requested workbook structure. Four deep equality assertions were adjusted to compare canonical JSON, so R arrays/`NA` and JSON arrays/`null` are compared by recorded meaning; production history was not normalized to satisfy these assertions. No automated failures remain unresolved.
- Existing Windows R startup locale warnings were present; tests themselves emitted no warnings. Native Excel opening verification and direct comparison against unavailable original interview CSV files remain the limitations described above.

Evidence logs: `.validation/percentage-final-validation-fixed.log`, `.validation/percentage-key-recovery-validation.log`, `.validation/percentage-export-final-validation.log`; workbook import/render and source-integrity evidence is under `.validation/excel-handoff`.
