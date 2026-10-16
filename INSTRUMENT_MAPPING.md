# Revised instrument mapping

The instrument is `../New approach.docx`, including all three embedded comments, with subsequent user revisions taking precedence. The latest revision handoff replaces percentile elicitation, remission duration, eligibility and regimen inputs and reduces product construction to six subsections. The user's follow-up specifies count and timing fields for every selected component, without drug/non-drug classification. Formatting-only spaces, empty table rows and an empty monitoring bullet do not create scientific response options.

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
| Initial success | `p{id}_initial_{eradication/remission}_{aspirational/realistic}`; optional 0–100 sliders in five-unit increments | `outcome_assessments[].initial_success`; `initial_success_estimates.csv`; denominator is 100 treated recipients |
| 3.2.3 Sustained ART-Free Viral Control | Stable `p{id}_sustained_remission_{1/2/5/10}_{aspirational/realistic}`; 0–100 percentage sliders in five-percentage-point increments; dynamic `remission_denominator_question_{id}` | `conditional_sustained_control` plus `durability_measurement`; both scenarios use this product's Realistic initial-success responder count; `estimate_type = conditional_sustained_viral_control_percentage`, unit `percentage` |
| Eradication conditional cumulative failure | `p{id}_failure_eradication_{1/2/5/10}_{aspirational/realistic}`; existing sliders | `outcome_assessments[].conditional_failure`; `durability_estimates.csv` with `estimate_type = cumulative_failure`; unchanged eradication assessment |
| 3.3 Biological Eligibility | `p{id}_eligibility_{age/viral_suppression/cd4/early_treatment/pregnancy}`; five free-text fields | Product `eligibility`; `biological_eligibility.csv` domain, raw response and status; no restriction/unable/unanswered distinguished |
| 3.4 Clinical Availability | `product_availability_{id}`; existing question/dropdown; following description removed | Existing availability codes and labels |
| 3.5 Delivery Setting and Monitoring | `p{id}_minimum_setting`, `_immediate_monitoring`, `_long_term_monitoring`; unchanged multiselect behavior and Other conditionals; “Routine HIV follow-up” retains stored code `routine` | Product `delivery` arrays; `delivery_settings.csv` setting rows; `delivery_requirements.csv` code/label summaries |
| Component administrations and schedules | `p{id}_administrations_{code}`, `p{id}_administration_timing_{code}`; both free-text fields for every selected A–J/L–N component; Not applicable suggestions | `regimen.component_administrations` text `number` and `administration_timing`; `component_administrations.csv` linked component rows |
| Treatment encounters | `p{id}_inpatient_admissions`, `_outpatient_visits`; free text | Product `regimen`; `regimen.csv`; excludes post-regimen surveillance; total inpatient days is retired |
| Q9–Q11 closing remarks | `closing_uncertain`, `closing_missing`, `closing_other` | `closing`; `closing.csv` |

Expected Length of ART-Free Viral Control and Total Regimen Duration are removed, including their controls, active validation, review entries, JSON fields and CSV columns. Historical values remain only in the archived original interview.

Initial success remains a whole-number count out of 100 treated people. Sustained ART-free control is a conditional percentage among this product's Realistic initial responders; the same denominator applies to both Aspirational and Realistic percentages. Denominator changes do not rescale stored percentages. Aspirational should be at least Realistic and neither scenario should increase over time because control must remain uninterrupted. Missing, zero and invalid denominators prevent percentages from being valid observations; recorded values remain available as drafts. Percentage values, including fractions, must be within 0–100; slider edits use five-percentage-point increments and off-step stored percentages warn without rounding. Eradication retains its existing count-based cumulative-failure checks. Unanswered remains distinct from explicit zero. No derived absolute responder counts or overall sustained-success curve are generated.

New conditional sustained-control records explicitly use `time_origin = initial_confirmation_of_viral_control` with a specified origin. Session-level historical metadata and eradication continue to retain `initial_outcome_confirmation` and `provisional` status. No reinfection/failure equivalence is introduced.

Q3, product labels, assessment point, active percentile blocks, old remission-duration fields and categorical eligibility are retired. The latest user revision also retires total inpatient days (`p{id}_inpatient_days`) from active collection, validation and current regimen JSON/CSV. Historical values remain in the original archived interview. Inpatient admissions and outpatient treatment visits remain active.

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

Schema 2.3.0 retains `conditional_sustained_control` and `sustained_remission` IDs and adds explicit `durability_measurement` metadata: Realistic initial-success denominator, population `initial_responders_under_realistic_initial_success`, denominator status (`valid`, `required`, `undefined`, `invalid`), unit `percentage`, conditional sustained-control definition and viral-confirmation origin. Normalized durability rows also identify source schema and historical status. Eradication fields remain unchanged. The removed duration fields and existing eligibility/component/count/timing fields remain as in the prior revision. Product child tables retain their session/product/component links.

Restore accepts schemas 1.0.0–1.4.0 and 2.0.0–2.3.0. Schema 2.0/2.1 cumulative losses and schema 2.2 sustained-control counts are preserved without inversion, relabeling or rescaling; new percentage inputs remain blank. Their original remission assessments and source metadata remain in `products[].historical_durability`, and complete original interviews remain verbatim under `legacy_session`, including inactive drafts, retired fields and nested archives. Initial success, eradication and other compatible fields restore unchanged. For 1.x records, percentiles are never reinterpreted as scenarios. Original schema 1.0/1.1 expert additions K–M are remapped to L–N only when declared as additions; standard Contemporary ART K is removed from active selection without shifting other codes. Earlier scalar monitoring answers restore as one selection. Current percentage and component-pattern drafts survive editing/recovery in `input_state` and remain outside active rows when their outcome or component is not selected.

## Interview export mapping

The workbook uses **Section 0 & 1**, **Section 2**, one **Product N** worksheet per actual product record, and **Closing**. The supplied reference governs presentation; recorded workspace values govern content. Original losses, schema 2.2 counts and older percentile responses keep their original meanings. New percentage tables display the common Realistic initial-success denominator, percentage headers and follow-up rows. A hidden **Recorded data** worksheet preserves the complete original JSON, including archives and inactive fields.

`REALISE_Interview_[session_code]_Consolidated.csv` supplements existing normalized CSVs and JSON. Its long-format rows identify session, section, product, subsection, question, response, scenario, follow-up, unit, denominator/population/status, response status, measurement definition, origin, component, response index and source schema. Longitudinal rows remain separate by product/time/scenario. Historical rows are explicitly identified, and ordered `source_record` JSON chunks preserve any source fields without active questionnaire mappings. Saved folders and ZIP bundles include both human-readable workbook and consolidated companion.

The application release identifier is 0.4.0, with a separate instrument revision and response schema 2.3.0. Commit `88c488c` preserves the supplied folder on `baseline-v0.3.0`; the accumulated revisions are recorded as version 0.4.0 for `main`. Product IDs, session identifiers, relevant existing input IDs, save destinations, JSON/CSV writers, timestamp collision handling, autosave interval and ZIP pipeline are preserved.

## 2026-10-12 targeted handoff validation

Files modified for this handoff:

- Interface and review: `app.R`, `R/ui_helpers.R`, `R/constants.R`, `www/styles.css`.
- Data, validation and compatibility: `config.R`, `R/data_model.R`, `R/helpers.R`, `R/recovery_helpers.R`, `R/export_helpers.R`.
- Tests: `tests/testthat/helper-setup.R`, `test-data-model.R`, `test-export.R`, `test-restoration.R`, `test-validation.R`, `test-workflow.R` (all under `tests/testthat`). Historical fixtures remain unchanged.
- Documentation: `README.md`, `INSTRUMENT_MAPPING.md`.

`validate_project.R` passed syntax checks for 21 R files and 48 test cases with 1,700 passed assertions, zero failures, errors or test warnings. The JavaScript scenario-slider binding check also passed. Browser inspection confirmed Section 0 opening/lead text and Working Terms descriptions are 24.4px, sustained controls retain 1/2/5/10-year follow-up and 0–100 limits, and both removed duration controls are absent. Evidence is recorded in `.validation/targeted-handoff-validation.log`.

An initial review-summary regression exposed an existing error when multiple monitoring labels were selected. A one-line `any(nonempty(value))` check restores their joined display; the final full suite passed after that correction. The restricted test environment misreported installed package permissions, so full app validation ran outside that restriction without changing package detection or startup logic. Existing Windows R startup locale warnings remained; the tests themselves emitted no warnings.
