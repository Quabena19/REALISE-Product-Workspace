# REALISE percentile and clinical eligibility revision report

Implementation date: October 16, 2026. Completion review: October 17, 2026, America/Chicago.

The requested local implementation is present.

Final validation: **PASS — 76 R test blocks, 2,736 expectations, zero failures, errors, skips or test warnings**, using the complete suite followed by a focused workflow rerun. All **26 R files** parsed, and `app.R` constructed a Shiny application object successfully. Both JavaScript checks passed.

The application release remains **0.4.0**. The response schema is **2.4.0**, with instrument revision **P20/P50/P80 uncertainty and categorical clinical eligibility (2026-10-16)**. The workspace directory's `v0.3.0` suffix is historical.

## Implemented behavior

- **Section 0:** Both interests-declaration responses remain directly visible. Single selection, stored codes and conditional disclosure details are preserved.
- **Section 1:** The ten requested expertise labels replace the previous active list. Applies, selected-only Primary choices and conditional Other text retain their established behavior.
- **Section 3.2.2:** Initial success captures independent P20, P50 and P80 estimates as counts out of 100 treated recipients. Unanswered responses remain distinct from explicit zero.
- **Section 3.2.3:** Each applicable outcome captures three estimates at 1, 2, 5, 10 and the newly added 20 years. ART-free control remains the percentage maintaining uninterrupted control among initial responders. Every durability percentile uses that product's P50 initial-success denominator; changing the denominator updates wording and metadata without changing entered percentages. Eradication retains cumulative-loss counts out of 100 initial responders and its existing time-origin meaning. Loss estimates use Lower/Median/Upper labels.
- **Section 3.3:** Clinical Eligibility replaces the five narrative controls with Age and Viral suppression multiselect categories, a Yes/No/Uncertain pregnancy-eligibility response and Other text. Uncertain is exclusive within each multiselect domain. Every domain starts unanswered. The pregnancy question explicitly asks whether people who are pregnant or desire pregnancy would be eligible.
- **Reporting:** Percentile order, longitudinal trends, ranges, whole-number count requirements, unsupported denominators and off-step responses use nonblocking reporting. Answers are not reordered, rescaled or filled automatically. Clear estimate, compatible fractional percentage values, inactive drafts and independent product/outcome responses are retained.
- **Workflow:** Product identifiers P1–P5, optional products, outcome gating, other questions, navigation, output destinations, autosave and timestamped local saving remain in place.

## Historical compatibility and downstream outputs

Recovery accepts schemas **1.0.0–1.4.0** and **2.0.0–2.4.0**. Historical scenarios are not inferred to be percentiles, and earlier P5/P50/P95 values are not relabeled. Old narrative eligibility is not inferred to be new categories. Historical restoration leaves newly defined responses unanswered while restoring compatible unchanged fields normally.

Complete original records, unknown fields and nested archives remain preserved under `legacy_session`. Applicable product histories retain initial-success and durability scenarios, inactive drafts, narrative eligibility, original units, source versions and measurement meanings. The product archive containers are `historical_outcome_assessments`, `historical_durability` and `historical_eligibility`. Repeated restoration preserves the original archive without adding redundant copies. Recovery rejects malformed categorical selections and foreign session/product archive links before replacing the active interview. Unsupported raw estimate types remain archived and cannot become valid observations through numeric coercion.

The first seven expertise codes and Other remain stable. Broader active constructs use new codes `drug_development` and `regulatory_affairs`. Earlier `clinical_pharmacology`, `regulatory_gene_cell` and retired `industry_product_development` selections and primary designations remain historical; no retired category is silently merged into a new category.

The readable Excel workbook, consolidated CSV, normalized CSVs, complete JSON, ZIP bundle and local interview-save pipeline carry the revised fields. The workbook's hidden Recorded data worksheet and consolidated CSV's ordered source-record ledger preserve the complete supplied JSON. Direct exports of older records use the supplied historical source for the readable workbook and consolidated CSV; they do not reinterpret earlier measurements through the new questionnaire. Direct normalized exports of older records contain original historical estimate and eligibility rows without new unanswered percentile scaffolds. An interview restored and saved as schema 2.4.0 retains its new active fields and historical observations separately.

Downstream consumers must account for these changes:

- Initial-success and durability tables add `p20`, `p50` and `p80`; `aspirational` and `realistic` remain historical scenario columns.
- Durability includes 20-year rows. Unit, denominator population/status, measurement definition, time origin/status and source/historical fields distinguish the quantities being reported.
- The consolidated CSV separates `percentile` from historical `scenario` and includes time-origin status.
- In normalized `session.csv`, `schema_version` identifies the normalized output contract, **2.4.0**. The separate `source_schema_version` identifies the original input record's schema. An older source is therefore explicitly identified even when its compatibility tables use the current output contract.
- The existing `biological_eligibility.csv` filename is retained. Current categorical responses have separate selected-category rows with codes, labels and response indices; original narrative eligibility remains separately identified.
- Unsupported or invalid responses must be interpreted through their status fields, rather than treated as valid analytical observations.

## Verification completed

| Check | Recorded result |
| --- | --- |
| JavaScript slider binding check | Passed: `node tests/js/scenario-slider-binding.test.cjs`. |
| JavaScript eligibility exclusivity check | Passed: `node tests/js/eligibility-exclusivity.test.cjs`. |
| Focused R recovery and compatibility checks | Passed, including current-schema round trips, all accepted historical schemas, original archive fidelity, exact zero/blank/fractional drafts, malformed sources and nested identity rejection. The latest focused restoration run passed 388 assertions. |
| Focused R model, validation, denominator and export checks | Passed during implementation and integration checks. These focused results do not substitute for the final complete run. |
| Browser denominator update | With synthetic coded data, changing P50 initial success from 40 to 70 changed the responder wording while an entered durability value remained 80%. |
| Browser eligibility controls | Uncertain exclusivity worked in both directions: selecting Uncertain cleared categories, and selecting a category cleared Uncertain. |
| Partial and inconsistent interview export | A workbook downloaded successfully from a partial/inconsistent synthetic interview; readback confirmed the recorded values. |
| Autosave | The synthetic session's autosave was inspected and verified. |
| Final full validation | The final result and complete test counts are recorded at the top of this report. |

The initial complete run found four assertions in one new review test reading cached output before Shiny refreshed. Adding the missing test-session refresh resolved them; the focused test and the entire workflow group then passed. All other groups passed in the complete run. The final combined results retain all 76 test blocks. Existing Windows locale startup warnings were present; the tests themselves emitted no warnings.

Verification used synthetic interview data and isolated local test destinations. No existing interview was overwritten. The local browser test server was stopped after verification. No GitHub pull, fetch, clone, synchronization, push or pull request was performed, and no test interview was written to the institutional Box folder.

Evidence is saved under `.validation/percentile-revision/`: `full-validation.log`, `test-results.csv`, `test-results.rds`, `percentile-ui.png`, the downloaded synthetic workbook and `verify-browser-artifacts.R`. The browser workbook and autosave readback check passed independently of the application export tests.

## Locally modified files

Application and data handling:

- `app.R`
- `config.R`
- `R/constants.R`
- `R/helpers.R`
- `R/data_model.R`
- `R/recovery_helpers.R`
- `R/ui_helpers.R`
- `R/excel_export_helpers.R`
- `R/consolidated_export_helpers.R`
- `www/app.js`

Verification files:

- `tests/testthat/helper-setup.R`
- `tests/testthat/test-consolidated-export.R`
- `tests/testthat/test-data-model.R`
- `tests/testthat/test-durability-denominator.R`
- `tests/testthat/test-excel-export.R`
- `tests/testthat/test-export.R`
- `tests/testthat/test-restoration.R`
- `tests/testthat/test-validation.R`
- `tests/testthat/test-workflow.R`
- `tests/js/eligibility-exclusivity.test.cjs` — added.

Documentation:

- `CHANGELOG.md`
- `INSTRUMENT_MAPPING.md`
- `README.md`
- `PERCENTILE_REVISION_REPORT.md` — this report, added.

## Verification limitations

Native operating-system file chooser interactions were not verified end to end. Local file-save checks do not establish institutional Box cloud synchronization, and cloud synchronization was not tested. No additional scientific definition or conversion of historical responses was introduced.
