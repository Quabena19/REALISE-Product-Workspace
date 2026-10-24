# Release history

## 0.5.0 — 2026-10-23

- Added **Total Duration of Treatment** directly below the Section 3.6 regimen definition, with independent Pessimistic/Realistic/Optimistic 1–12-month sliders, exclusive `<1 month` / `>12 months` checkboxes and explicit unanswered states.
- Integrated treatment duration into validation, product review, session JSON, manual save, autosave, recovery, normalized CSVs, consolidated CSV and formatted Excel exports. Earlier schema 2.5.0 saves retain their answers and initialize the added estimates as unanswered.
- Included the accumulated P20/P50/P80, clinical eligibility and scenario-specific control-length, follow-up and encounter revisions described below. Existing treatment-encounter controls and component administration fields remain intact.
- Application version is 0.5.0; response schema remains 2.5.0. Historical reports and fixtures retain their original identifiers.
- Validated 100 R test blocks with 3,683 passing assertions after correcting the expected export row count, plus all three JavaScript test scripts. See TREATMENT_DURATION_REVISION_REPORT.md for implementation and validation details.

## Local questionnaire revision — 2026-10-22 (schema 2.5.0)

- Added conditional **3.2.3 length of ART free control**, with independent Pessimistic/Realistic/Optimistic 1–20-year estimates and exclusive below/above-range categories.
- Renumbered sustained ART-free control to 3.2.4 while retaining its P20/P50/P80 questions, calculations, denominators, validation and five follow-up times.
- Replaced long-term monitoring choices with scenario-specific 1–12-month follow-up intervals and More than 12 months.
- Replaced encounter prose with scenario-specific 1–10 admission/visit counts, explicit zero and More than 10.
- Added typed numeric/category/unanswered states, recovery of hidden drafts, historical questionnaire archives, and consistent workbook/consolidated/normalized CSV/JSON/ZIP exports.
- Preserved compatible schema 2.4.0 percentiles and eligibility during restoration. Application release remains 0.4.0; schema version advances independently.
- Added targeted controls, recovery and export regression coverage; see SCENARIO_REVISION_REPORT.md.

## Local instrument revision — 2026-10-16 (schema 2.4.0)

- Replaced active Aspirational/Realistic scenarios with P20/P50/P80 for initial success and durability; added 20-year follow-up.
- Linked ART-free control's common responder denominator to P50 without rescaling answers; preserved eradication cumulative-loss measurement and nonblocking warnings.
- Corrected expertise labels and replaced narrative eligibility with categorical Clinical Eligibility plus Other text.
- Updated recovery, workbook/consolidated/normalized exports and historical archives without interpreting older scenarios as percentiles.
- Application release remains 0.4.0; save destinations, product workflow and historical fixtures are preserved. See PERCENTILE_REVISION_REPORT.md for current validation.

## 0.4.0 — 2026-10-15

This release records the current REALISE Product Workspace and the accumulated revisions since the preserved local v0.3.0 baseline.

- Revised facilitator script, expert profile, component catalogue and product assessment workflow.
- Separate Aspirational and Realistic initial-success estimates and conditional sustained ART-free viral-control percentages, using the common Realistic initial-responder denominator.
- Response schema 2.3.0 with explicit measurement metadata and recovery that preserves historical response values and meanings.
- Section-organized Excel interview workbooks, consolidated CSV exports, JSON/CSV bundles and direct saves to the configured WashU Box folder.
- Product navigation, readability, validation and restoration improvements, with R and JavaScript regression coverage.
- Package availability checks use loadable R namespaces so installed libraries are recognized consistently during startup and setup.

The application release version is 0.4.0; the response schema remains 2.3.0. Historical fixtures and earlier revision reports retain their original version identifiers. Generated interview files and local verification artifacts are excluded from Git.
