# Revised instrument mapping

The instrument is `../New approach.docx` with subsequent user revisions taking precedence. The October 16, 2026 revision introduced P20/P50/P80 uncertainty elicitation, a 20-year time point and categorical Clinical Eligibility. The October 22 revision adds independent scenarios for control length, monitoring intervals and treatment encounters. The October 23 revision adds independent total treatment-duration estimates. The existing six-subsection product workflow remains in place. Application version is 0.5.0; response schema is 2.5.0.

| Instrument | Interface / input IDs | Structured record / normalized CSV |
|---|---|---|
| Opening script and financial and/or non-financial interests declaration | Start; revised five-paragraph user script in regular paragraph text; `financial_interests`, `financial_interests_details` (stable IDs); “I have interests to disclose” / “I have no interests to disclose” | `opening`; `session.csv` |
| Working terms | Start; `WORKING_TERMS`; ART-free viral control is sustained control of plasma HIV RNA without antiretroviral therapy | Existing formal definition; product-specific threshold remains free text |
| Q1 expertise Applies and Primary | Profile; `expertise_applies`, `expertise_primary`, `expertise_other` | `expert_profile`; expertise rows and session summary |
| Q2 professional experience | Profile; `years_experience`, `regions_worked` | `expert_profile`; `session.csv` |
| A–J candidate components | Components; `COMPONENT_LIBRARY`; B is Vectored Immunotherapy, defined as gene or vector-based delivery of bNAbs; K is retired | Stable A–J codes; active component catalogue; expert additions remain L–N |
| Q4 missing components | `missing_components`: yes / no / not_sure / do_not_know | `component_review.missing_components_response`; `session.csv` |
| Q5 additions, only shown for Yes | `custom_component_name_1..3`, descriptions | `expert_added_components`; L–N IDs; product catalogue and review rows |
| Q6 removals/relabeling/refinements, standalone for every Q4 response | `refinement_component_1..3`, descriptions | `component_refinements`; review rows; recommendations do not silently remove candidates |
| Section 3 complete products | Products; clickable P1–P5 ribbon; 3 core products, optional 4/5; six subsections per product | Every active product has full assessment, identified by `product_id`; no custom label or prioritization gate |
| 3.1 Components | `product_components_{id}` | Product/component rows keyed by session/product/component |
| 3.2 Intended Outcome and Efficacy/Durability | `product_outcome_{id}`: E / R / U | `outcome_code`, `outcome_label`; selected E/R assessment only; U suppresses current estimates; retired dual-outcome input is ignored |
| Initial success | `p{id}_initial_{eradication/remission}_{p20/p50/p80}`; optional 0–100 sliders in five-unit increments | `outcome_assessments[].initial_success`; `initial_success_estimates.csv`; denominator is 100 treated recipients |
| 3.2.3 length of ART free control | `p{id}_art_free_control_length_{pessimistic/realistic/optimistic}`; conditional on R; 1–20 years, step 1; exclusive Less than 1 year / More than 20 years | Product `art_free_control_length`; typed triplet; `scenario_responses.csv` and consolidated CSV; unit `years`; hidden drafts remain in `input_state` |
| 3.2.4 Sustained ART-Free Viral Control | Stable `p{id}_sustained_remission_{1/2/5/10/20}_{p20/p50/p80}`; unchanged 0–100 percentage sliders in five-percentage-point increments; dynamic `remission_denominator_question_{id}` | `conditional_sustained_control` plus `durability_measurement`; all three percentiles use this product's P50 initial-success responder count; `estimate_type = conditional_sustained_viral_control_percentage`, unit `percentage` |
| Eradication conditional cumulative failure | `p{id}_failure_eradication_{1/2/5/10/20}_{p20/p50/p80}`; existing sliders | `outcome_assessments[].conditional_failure`; `durability_estimates.csv` with `estimate_type = cumulative_failure`; original cumulative-loss meaning with P20/P50/P80 uncertainty |
| 3.3 Clinical Eligibility | `p{id}_eligibility_{age/viral_suppression/pregnancy/other}`; age/viral multiselect, pregnancy eligibility single-select, Other text | Product `eligibility`; existing `biological_eligibility.csv` filename retained, with category codes, per-selection rows, response/source/historical status |
| 3.4 Clinical Availability | `product_availability_{id}`; existing question/dropdown; following description removed | Existing availability codes and labels |
| 3.5 Delivery Setting and Monitoring | `p{id}_minimum_setting`, `_immediate_monitoring` unchanged; `p{id}_followup_frequency_{pessimistic/realistic/optimistic}` asks How frequent is follow-up required?; 1–12 months, step 1; exclusive More than 12 months | `delivery.followup_frequency`; `delivery_requirements.csv` metadata plus scenario rows and `scenario_responses.csv`; historical monitoring codes/Other text retain original source schema |
| 3.6 Total Duration of Treatment | `p{id}_treatment_duration_{pessimistic/realistic/optimistic}`; directly below the unchanged regimen definition; 1–12 months, step 1; exclusive `<1 month` / `>12 months` | `regimen.treatment_duration`; typed numeric/category/unanswered triplet; `regimen.csv`, `scenario_responses.csv`, consolidated CSV and formatted Excel; unit `months`; earlier saves initialize unanswered |
| Component administrations and schedules | `p{id}_administrations_{code}`, `p{id}_administration_timing_{code}`; both free-text fields for every selected A–J/L–N component; Not applicable suggestions | `regimen.component_administrations` text `number` and `administration_timing`; `component_administrations.csv` linked component rows |
| Treatment encounters | `p{id}_{inpatient_admissions/outpatient_visits}_{pessimistic/realistic/optimistic}`; 1–10, step 1; explicit exclusive zero and More than 10 | Product `regimen` typed triplets; long-format `regimen.csv` and `scenario_responses.csv`; units `admissions` / `visits`; excludes post-regimen surveillance; earlier prose retains historical source/schema |
| Q9–Q11 closing remarks | `closing_uncertain`, `closing_missing`, `closing_other` | `closing`; `closing.csv` |

Earlier Expected Length of ART-Free Viral Control and Total Regimen Duration constructs remain retired and archived. The new **length of ART free control** and **Total Duration of Treatment** questions use independent new identifiers and never infer answers from those earlier duration records.

Initial success remains a whole-number count out of 100 treated people. Sustained ART-free control is a percentage among this product's P50 initial responders; all three durability percentiles share that population. Denominator changes update wording and metadata without rescaling stored percentages. P20 ≤ P50 ≤ P80 is expected. Each maintained-control percentile should not increase over time; each cumulative-loss percentile should not decrease. All consistency messages use existing nonblocking reporting and preserve entered values. Missing, zero or invalid denominators keep percentages as unsupported drafts. Slider edits use five-unit increments; compatible stored off-step values and fractional percentages remain exact.

New conditional sustained-control metadata uses population `initial_responders_under_p50_initial_success` and origin `initial_confirmation_of_viral_control`. Eradication retains cumulative losses out of 100 initial responders and provisional `initial_outcome_confirmation` metadata. Lower loss is more favorable; loss labels are Lower/Median/Upper, without reversing percentile identity. No loss-to-maintenance conversion or new failure definition is introduced.

Eligibility arrays use age codes `minors`, `adult_18_65`, `over_65`, `uncertain`; viral codes `suppressed`, `unsuppressed`, `uncertain`. In either array, Uncertain is exclusive and blank is unanswered. Pregnancy eligibility uses `yes`, `no`, `uncertain`, or blank; Other is text. CD4 and early-treatment fields are retired from active collection and retained verbatim in history. Historical narrative responses never infer new categories.

Expertise uses the requested ten labels. Stable first-seven and Other codes are retained; `drug_development` and `regulatory_affairs` identify the broadened constructs. Earlier `clinical_pharmacology`, `regulatory_gene_cell` and retired `industry_product_development` responses remain historical with their primary flags and source labels.

Q3, custom labels, assessment point, old P5/P50/P95 blocks, remission-duration fields, the historical single total-regimen-duration field and total inpatient days remain retired. Inpatient admissions and outpatient visits now use the independent scenario controls; each selected component's count/timing fields remain free text.

## Readability comments

The old CSS set term/component titles to `1rem` (16px) and descriptions to `0.9rem` (14.4px). Five increments are implemented as five 2px increments: scoped titles become `calc(1rem + 10px)` (26px), descriptions `calc(0.9rem + 10px)` (24.4px), and component code text increases by 10px. The root typography remains 16px; later section-specific increases are scoped as described below.

The earlier follow-ups removed the duplicate candidate library toggle and enlarged product typography. The current six subsections retain these scoped sizes.

The 2026-10-07 typography follow-up applies additional 2px increments to these scopes:

| Scope | Additional increase | Result |
|---|---|---|
| All of section 1, including local navigation | Four increments (+8px) | Larger expert-profile questions, controls and navigation |
| Section 2 Q4–Q6 question content | Four increments (+8px) | Larger component-review questions and controls |
| Section 3 product assessment, now subsections 3.1–3.6 | Two additional increments (+4px) | Assessment body/controls 24px; headings 26px |
| Section 4 Q9–Q11 question content | Five increments (+10px) | Larger closing questions and response fields |

Working terms and the Components catalogue retain their enlarged typography. The section 3 introduction, navigation and product ribbon keep their previous sizes. The Q4–Q6 and Q9–Q11 increases apply only to question content.

The 2026-10-12 follow-up matches Section 0 body text to Working Terms descriptions (`calc(0.9rem + 10px)`, 24.4px), scoped to the Start workspace. Existing wording and other section typography are preserved.

## Compatibility and technical scope

Schema **2.5.0** retains schema 2.4.0 `p20`, `p50`, `p80` initial-success and durability fields exactly. New question responses use named `pessimistic`, `realistic`, `optimistic` triplets of `{type, value, category}` objects. `type` is `numeric`, `category` or `unanswered`; unused fields are null. Zero is numeric only for encounters. Category codes are `less_than_1`, `more_than_20`, `more_than_12` and `more_than_10`, as applicable. New scenarios have no imposed percentile identity or ordering. Metadata for existing estimates retains unit, denominator/population/status, definition and origin.

Restore accepts schemas 1.0.0–1.4.0 and 2.0.0–2.5.0. Schema 2.4.0 percentiles and categorical eligibility restore normally; older scenarios and narrative eligibility retain their original meanings. Earlier monitoring and encounter answers remain in `historical_questionnaire_responses`; new scenario inputs start unanswered. The complete original interview remains verbatim under `legacy_session`, with existing product archives preserved. Repeated restoration avoids redundant nesting. Malformed new scenario shapes/values restore as unanswered with their source archived; malformed clinical eligibility is rejected before replacing the active interview. Foreign session/product archives are rejected.

Original schema 1.0/1.1 expert-added component codes K–M retain established remapping to L–N when declared as additions. Retired standard K is archived. Current inactive percentile/component drafts persist under `input_state` without becoming active analytical observations. A current restore retains null, deliberate zero and exact compatible off-step values.

## Interview export mapping

The workbook uses **Section 0 & 1**, **Section 2**, one **Product N** worksheet per actual product record, and **Closing**. The supplied reference governs presentation; recorded workspace values govern content. Original losses, schema 2.2 counts and older percentile responses keep their original meanings. Current percentile tables show P20/P50/P80 and five follow-up times; conditional-percentage tables identify the common P50 initial-success denominator. Historical scenario tables retain their original labels. A hidden **Recorded data** worksheet preserves the complete original JSON, including archives and inactive fields.

`REALISE_Interview_[session_code]_Consolidated.csv` supplements existing normalized CSVs and JSON. Its long-format rows identify session, section, product, subsection, question, response, percentile, scenario, follow-up, unit, denominator/population/status, response status, measurement definition, origin/status, component, response index and source schema. Longitudinal rows remain separate by product/time/percentile or historical scenario. Normalized estimate tables add p20/p50/p80 and preserve aspirational/realistic columns only for historical values. Clinical eligibility retains the legacy normalized table filename with new category/index/source fields. Historical rows are explicitly identified, and ordered `source_record` JSON chunks preserve any source fields without active questionnaire mappings. Saved folders and ZIP bundles include both human-readable workbook and consolidated companion.

New scenario CSV rows identify session, product, question, scenario, unit, response type, numeric value, category code/label, missing/recorded status, source schema and historical flag. `regimen.csv` uses one row per treatment-duration or encounter question/scenario, with separate historical prose rows. `delivery_requirements.csv` retains delivery metadata and adds follow-up scenario rows; its `record_type` distinguishes metadata, responses and history. `scenario_responses.csv` combines the five active scenario questions. The consolidated CSV adds typed response and category columns. Treatment duration uses `regimen.treatment_duration`, month units, numeric 1–12 values, `below_1_month` / `above_12_months` categories or unanswered states. Historical/current provenance distinguishes records with otherwise matching identifiers.

The application release identifier is 0.5.0, with a separate instrument revision and response schema 2.5.0. Commit `88c488c` preserves the supplied folder on `baseline-v0.3.0`. Product/session IDs, existing percentile input IDs, save destinations, timestamp collision handling, autosave interval and ZIP pipeline remain unchanged. See SCENARIO_REVISION_REPORT.md for the October 22 implementation and verification and TREATMENT_DURATION_REVISION_REPORT.md for the October 23 addition.

## Historical validation — 2026-10-12 targeted handoff

Files modified for this handoff:

- Interface and review: `app.R`, `R/ui_helpers.R`, `R/constants.R`, `www/styles.css`.
- Data, validation and compatibility: `config.R`, `R/data_model.R`, `R/helpers.R`, `R/recovery_helpers.R`, `R/export_helpers.R`.
- Tests: `tests/testthat/helper-setup.R`, `test-data-model.R`, `test-export.R`, `test-restoration.R`, `test-validation.R`, `test-workflow.R` (all under `tests/testthat`). Historical fixtures remain unchanged.
- Documentation: `README.md`, `INSTRUMENT_MAPPING.md`.

`validate_project.R` passed syntax checks for 21 R files and 48 test cases with 1,700 passed assertions, zero failures, errors or test warnings. The JavaScript scenario-slider binding check also passed. Browser inspection confirmed Section 0 opening/lead text and Working Terms descriptions are 24.4px, sustained controls retain 1/2/5/10-year follow-up and 0–100 limits, and both removed duration controls are absent. Evidence is recorded in `.validation/targeted-handoff-validation.log`.

An initial review-summary regression exposed an existing error when multiple monitoring labels were selected. A one-line `any(nonempty(value))` check restores their joined display; the final full suite passed after that correction. The restricted test environment misreported installed package permissions, so full app validation ran outside that restriction without changing package detection or startup logic. Existing Windows R startup locale warnings remained; the tests themselves emitted no warnings.
