# REALISE Product Workspace revision completion report

Completed 2026-10-07 against the authoritative working copy, including its existing uncommitted survey revisions.

## A. Repository state

- Branch: `survey/new-approach`.
- HEAD: `88c488ca4241b614a5276a8ad1bd7cae92114bfe`.
- Application label: **0.3.0**, unchanged.
- Response schema: **2.0.0**, previously 1.4.0.
- Changes remain **uncommitted**. No commit, push, reset or reconstruction from HEAD was performed.
- The working tree already contained substantive changes. Those working files were the starting point.

This revision changed `app.R`, `config.R`, `R/constants.R`, `R/helpers.R`, `R/data_model.R`, `R/recovery_helpers.R`, `R/ui_helpers.R`, `www/app.js`, `www/styles.css`, `README.md`, `INSTRUMENT_MAPPING.md`, and the test helper/model/export/validation/workflow files. It added this report, `tests/testthat/test-restoration.R`, `tests/js/scenario-slider-binding.test.cjs`, and a captured pre-revision schema 1.4 fixture with fixture documentation. Existing legacy 1.1 fixtures were preserved. Some of these files, including recovery/workflow files, were already untracked before this revision. `.gitignore` and the earlier `SURVEY_REVISION_REPORT.md` retain their pre-existing working-copy changes.

## B. Implemented revisions

| Area | Current behavior |
|---|---|
| Section 0 | Revised remission definition applied. Other opening wording and interests declaration preserved. |
| Section 1 | Active Q3 and its validation removed. Q1/Q2 preserved; historical Q3 remains in the original interview archive. |
| Section 2 | B is Vectored Immunotherapy with the requested definition. Contemporary ART K is retired from active catalogue/selection. A–J and expert additions L–N retain their codes. Q4–Q6 remain. |
| 3.1 Components | Existing selection of one or more components preserved. |
| 3.2 Intended Outcome and Efficacy/Durability | Independent initial-success and conditional-loss scenarios replace active percentiles. Each assessed outcome has two initial-success sliders and eight durability sliders across four time points. Remission has the separate six-category duration judgment. |
| 3.3 Biological Eligibility | Five product-specific text fields follow outcome assessment. No cross-domain inference or old checkbox conflict rules. |
| 3.4 Clinical Availability | Existing question, dropdown, options and storage preserved; additional text after the dropdown removed. |
| 3.5 Delivery Setting and Monitoring | Existing multi-select questions, options and interpretation preserved. |
| 3.6 Regimen Characterization | Duration, administration counts and treatment-encounter inputs accept text. Every selected A–J/L–N component receives count and schedule fields with a Not applicable suggestion. No drug classification or automatic calculations. |
| Product identity/navigation | P1–P5 identify products; label question, label validation and custom labels in headings/cards removed. Ribbon and Previous/Next behavior preserved; core three and optional fourth/fifth products unchanged. |
| Assessment point | Active question, dependencies, validation and analytical exports removed. Original responses archived. |
| Section 4 | Closing questions preserved. Review cards show the revised assessments, eligibility and regimen responses. |

The request to remove “Total in-person days across the regimen” did not match an existing field. The actual field is **“Total inpatient days across the regimen”** and was preserved following the user's clarification. No other treatment-encounter field was removed.

All requested implementation changes, including the subsequent all-component clarification, are implemented. Scientific definitions listed in section F remain provisional or unspecified; no invented definition was added.

## C. Final expert-facing wording

### Remission definition

**ART-free viral remission:** Sustained control of plasma HIV RNA to <200 copies/mL without antiretroviral therapy.

### Component B

**B — Vectored Immunotherapy**

Gene or vector-based delivery of broadly neutralizing antibodies (bNAbs).

### Initial cure success

**Probability of Initially Achieving the Intended Cure Outcome**

Imagine 100 eligible people receive the complete HIV cure regimen.

Of these 100 people, how many would initially achieve the intended cure outcome?

Please provide two estimates:

- **Aspirational:** The number who could achieve the outcome under optimistic but scientifically plausible conditions.
- **Realistic:** Your best estimate of the number expected to achieve the outcome under realistic conditions.

We are interested in your scientific judgment rather than certainty.

Controls are labeled **Aspirational initial eradication success / Realistic initial eradication success**, or **Aspirational initial remission success / Realistic initial remission success**, under the corresponding outcome heading. Each displays a number **out of 100 treated recipients**, or **Unanswered**. Whole-number range: 0–100. “Clear estimate” returns the response to unanswered.

### Long-term durability

**Probability of Losing the Intended Cure Outcome Over Time**

Now consider 100 people who initially achieved the intended cure outcome.

Over time, some may lose that outcome.

For each time point below, estimate how many of these 100 initial responders would have lost the intended outcome by that time.

For these estimates, follow-up time is measured from initial outcome confirmation.

Please provide:

- **Aspirational:** The number expected to lose the outcome under optimistic but scientifically plausible conditions.
- **Realistic:** Your best estimate of the number expected to lose the outcome under realistic conditions.

Each estimate should represent the total number who have lost the outcome by that time, not only those who experience failure during that particular year.

Four separate blocks: **By 1 year**, **By 2 years**, **By 5 years**, **By 10 years**. Each has **Aspirational loss of eradication / Realistic loss of eradication**, or the corresponding **loss of remission** labels. Each denominator is **100 initial responders**. The initial-confirmation time origin is explicitly marked provisional in the saved metadata and durability exports.

### Length of ART-free viral remission

**Expected Length of ART-Free Viral Remission**

Among individuals who initially achieve ART-free viral remission, what is the most plausible duration of remission?

One selection from exactly:

1. Less than 6 months
2. 6 months–1 year
3. >1 year–3 years
4. >3 years–5 years
5. >5 years
6. Unable to estimate

### Biological eligibility

Describe any relevant eligibility considerations. Write “No relevant restriction” or “Unable to judge”, or leave blank if unanswered.

- Age considerations
- Need for viral suppression
- CD4 count
- Early treatment / acute HIV infection
- Pregnancy-related restrictions / desire for childbearing

All five responses are free text. Qualifications remain as entered.

### Component-specific regimen administration

**Component-specific administrations and schedules**

For each component of the product, describe the number of planned administrations, doses, cycles, or treatment rounds and their timing, frequency or schedule.

Enter a description or choose “Not applicable” for either field where appropriate.

For every selected component:

1. **Number of administrations / doses / cycles / rounds** — free text; example placeholder “For example, 2 cycles”.
2. **Administration timing / frequency / schedule** — free text; example placeholder “For example, every 2 weeks for 6 weeks”.

Both fields offer **Not applicable** as a text suggestion. Component deselection hides the fields and preserves the drafts for reselection.

Other regimen controls remain **Total regimen duration**, optional **Unit**, **Number of inpatient admissions**, **Total inpatient days across the regimen**, and **Number of outpatient treatment visits**. Treatment encounters retain this instruction: “Do not include routine or long-term surveillance visits after completion of the treatment regimen here; these are captured under Long-term monitoring.”

## D. Response data, state and outputs

Schema **2.0.0** reflects a changed elicitation contract. Session codes, session start identifiers, product IDs and component relationships remain stable.

Each active outcome has `initial_success` with Aspirational and Realistic values, plus `conditional_failure` records for follow-up years 1, 2, 5 and 10 with both scenarios. Initial estimates refer to treated recipients; subsequent estimates refer to initial responders. Both denominators are explicitly recorded as 100 with different population labels. No sustained-success curve or other modeled estimate is calculated in the interface.

Remission duration is a separate `remission_duration_category`; “Unable to estimate” has its own valid category. Eligibility stores five named text responses. Its CSV includes raw text plus a status distinguishing unanswered, no relevant restriction, unable to judge and described responses. Regimen duration, component count/schedule and encounter values are text. Existing component-count IDs and encounter IDs are retained.

Blank sliders save as JSON `null` and blank CSV estimates; a valid zero stays zero. Every product retains inactive outcome and component drafts in `input_state`. Switching products, sections, outcomes or selected components preserves these drafts. No responses are copied between products or outcomes. Primary outcome **Unable to judge**, or blank, hides all efficacy/durability/duration questions even if the both-outcomes checkbox is checked. E/R with both checked collects both outcomes independently.

Current analytical CSVs exclude inactive estimates and retired questions. New `initial_success_estimates.csv` replaces the old probability table alongside the new `durability_estimates.csv`. Both link session, product and outcome; durability additionally includes follow-up year and provisional time origin. `outcome_definitions.csv` now contains only the remission category/label. Eligibility and component-administration exports reflect the new text fields. Active product/session tables omit custom labels, assessment point and Q3. Other linked export tables remain in use. A bundle contains **15 CSVs**, complete JSON and a validation report.

Restore accepts schemas **1.0.0–1.4.0 and 2.0.0**. Earlier records are preserved in full under `legacy_session`, including Q3, custom labels, assessment points, all old duration/eligibility/percentile responses, retired K selections and historical inactive drafts. New scenario/category/eligibility fields remain unanswered when restoring old interviews. Retained ordinary responses restore where the construct still matches; old numeric regimen entries become their textual representations. Earlier 1.0/1.1 expert-added codes are remapped to the established L–N slots only where historically required; modern L–N codes do not shift. Retired K produces a review notice and remains in the archive. Re-saving and restoring schema 2.0 retains that original archive.

Manual save, autosave, JSON download, ZIP download and recovery retain their existing architecture. Historical JSON is recoverable, but downstream scripts expecting the old percentile/Q3/label/assessment columns must select by schema and update for schema 2.0. Historical values remain in JSON rather than being presented as current analytical rows.

## E. Validation results

**37 R test cases passed** through `validate_project.R`; all retained R sources parsed and the application constructed successfully. The separate JavaScript test executes the actual input-binding source and passed. Functional browser checks used synthetic interview data and an isolated local save destination, without writing an interview to the institutional Box folder.

| Check | Result | Evidence / scope |
|---|---|---|
| R parse and Shiny construction | PASS | Full project validator. |
| Application launch and all active sections | PASS | Application served locally; all five tabs inspected in the browser. |
| P1–P5 ribbon and Previous/Next | PASS | Automated server tests and live addition/navigation through P4/P5. |
| Product isolation and section revisits | PASS | P1 values retained; P2 initially blank; automated editing/add/remove/re-add tests. |
| B name/definition, retired K, stable other codes | PASS | Rendered catalogue/selection checks and historical fixture tests. |
| Whole-number 0–100 response rules | PASS | Native range min/max/step, live keyboard selection and invalid-range/fraction validation tests. |
| Blank, deliberate zero and Clear estimate | PASS | Live slider display, downloaded JSON checks and actual JS binding test. |
| Initial success versus conditional loss | PASS | Separate rendered questions, independent data and explicit CSV denominator checks. |
| Four durability times and scenario labels | PASS | UI rendering tests and live interface. |
| Reversed initial scenarios, reversed loss scenarios, decreasing cumulative loss | PASS | Live non-destructive warnings and automated validation; no adjustment of entered values. |
| Both outcomes, U/blank gating and inactive drafts | PASS | Live independent values/U hiding, automated state/recovery/CSV exclusion tests. |
| No active labels, assessment points, Q3 or percentile questions | PASS | UI tests and browser checks. |
| Six single-select remission categories including Unable to estimate | PASS | UI/model tests and live selection. |
| Five eligibility text domains in revised position | PASS | Rendered workflow and status/raw-text tests. |
| Free-text regimen, every component's count/schedule, Not applicable | PASS | Full A–J/L–N model/UI/roundtrip tests; live descriptive regimen and component schedule. |
| Component deselect/reselect preserves values | PASS | Browser exercise and automated drafts tests. |
| Correct encounter preservation | PASS | Exact label/variable verified; inpatient days retained following clarification. No in-person field existed. |
| Manual JSON/CSV saving | PASS | Server tests and live synthetic interview save. |
| Autosave | PASS | Mock-clock server autosave test and actual timed local browser-session autosave file. |
| JSON/ZIP downloads | PASS | Browser downloads completed; actual JSON values and ZIP table contents checked. |
| New/historical JSON recovery and exact original archive | PASS | Current roundtrips and genuine captured 1.4 plus earlier schema fixtures. |
| Actual JSON upload observer / restore messages | PASS | 32 server assertions covering zero/null messages, categories/text, custom components, omitted-product clearing, state/timestamps and malformed-upload preservation. |
| Actual JS binding's receiveMessage behavior | PASS | Node test covers restored zero/null/99, clear, deliberate zero/midpoint and Shiny notifications. |
| Native browser file chooser and end-to-end selection/upload | NOT TESTED | Documented IAB filechooser flow did not produce a chooser event using either the actual input or Browse control. Upload handler and message handling were tested separately. |
| Institutional Box destination / cloud synchronization | NOT TESTED | Local isolated save checks only; actual institutional/cloud behavior not exercised. |

No unresolved automated test failures or application errors were observed. The environment emitted existing Windows locale startup and bundled datepicker deprecation warnings; the R checks used a valid Windows UTF-8 character locale.

Validation artifacts are `.validation/scenario-revision-validation.log`, `tests/js/scenario-slider-binding.test.cjs`, and synthetic saved/downloaded data. Browser screenshots are in `.validation/revision-preview/screenshots/`: `initial-success.png`, `initial-success-sliders.png`, `durability.png`, and `regimen.png`.

## F. Scientific / operational decisions still requiring clarification

1. **Initial outcome confirmation:** the criteria and timing for confirming initial eradication or remission are not operationally defined by this revision.
2. **Durability time origin:** time since initial outcome confirmation is used as the proposed working interpretation and explicitly saved as provisional. Confirm it before treating it as a finalized analytical definition.
3. **Loss after initial eradication:** no operational event definition was invented; HIV reinfection is not automatically treated as failure of eradication. Specify the event definition for analysis/interview training.
4. **Component classification:** resolved by the user's clarification. Both text fields apply to every selected component; no drug/non-drug classification exists or is needed.
5. **Encounter removal:** resolved by the user's clarification. “Total inpatient days” is preserved; the unmatched “Total in-person days” removal request is flagged above.
6. **Functional verification limits:** native browser file selection and institutional Box/cloud synchronization remain untested as stated in section E.

No commits or pushes were made.

## G. Latest revision addendum — schema 2.1.0

This addendum records the subsequent user changes. The earlier schema 2.0.0 implementation and validation results above remain the historical record for that revision.

### Revised opening — exact five paragraphs

Thank you for taking part in our study.

We seek to examine how the characteristics and implementation of plausible future HIV cure products could influence clinical outcomes and population-level HIV dynamics, alongside current and emerging antiretroviral therapy.

We are asking experts, like yourself, to define plausible future HIV cure products and characterize key areas of uncertainty, including product attributes, intended cure outcomes and probability of success.

Your best estimates will help project the long-term impacts of future HIV cure products. We do not expect certainty or consensus.

You may revise an answer, skip any question, or stop at any time. Please do not share proprietary, confidential, trade-secret, or other information that you are not authorized to disclose.

### Slider increments and treatment encounters

All initial-success and conditional-failure sliders now offer five-unit increments: **0, 5, 10, …, 100**. Unanswered, deliberate zero, independent outcomes and existing denominator/consistency rules remain distinct. Previously saved whole-number values between steps are preserved exactly and flagged with a warning; they are not rounded during restore. Intentional slider edits use five-unit steps.

**Total inpatient days across the regimen** is now removed from active questions, active validation and current regimen JSON/CSV. **Number of inpatient admissions** and **Number of outpatient treatment visits** remain unchanged. This latest instruction supersedes the earlier decision to preserve inpatient days described above.

Schema **2.1.0** preserves schema 2.0.0 scenarios, remission categories, eligibility, component responses and inactive drafts unchanged. The original 2.0.0 interview is archived verbatim under `legacy_session`, including historical `products[].regimen.inpatient_days` and any nested earlier archive. Schema 1.x recovery retains its existing archival behavior without reinterpreting old scientific responses. The application release remains 0.3.0; session/product/component identifiers and save/export architecture remain unchanged.

**Latest validation: PASS.** All **39 R test cases** passed through the full project validator, including R parsing and Shiny construction, five-person increment validation, exact schema 2.0 recovery/archive preservation and removal of active inpatient-day fields. The actual JavaScript binding test passed for blank/zero/clear states, exact off-grid restoration and deliberate editing onto five-person increments. Browser checks verified the exact opening, 21 slider ticks from 0 to 100, keyboard movement from 0 to 5 in both initial-success and durability controls, product-switch preservation, remaining encounter fields, absence of inpatient days in controls/review and actual schema 2.1 autosave values. Evidence: `.validation/polish-increments-validation.log` and `.validation/polish-preview/screenshots/` (`opening.png`, `sliders.png`, `encounters.png`). The earlier native file-picker and institutional Box/cloud verification limitations remain unchanged. No commits or pushes were made.
