# REALISE revised survey implementation report

Implemented against the supplied local v0.3.0 folder using the complete `../New approach.docx`, including all three embedded comments. Subsequent user edits replace the opening script, make Q6 standalone, revise product presentation and make minimum delivery setting a multiselect. No remote repository was fetched, cloned, pulled, or substituted.

The supplied folder had no Git metadata, branches, or tags to inspect. Local commit `88c488c` preserves its original 22 files on `baseline-v0.3.0`. Revision changes are uncommitted on `survey/new-approach` for review. No merge, push, or release tag was created. The application release identifier remains **0.3.0**; the revised response schema is **1.3.0**.

The pre-edit inspection covered the full Word XML and comment anchors, UI/server code, product/reactive structures, validation, autosave and save/export utilities, configuration, and tests. The original suite passed before modification. The implementation plan was to update survey constants; replace the global deep-assessment sequence with one reusable complete product editor; extend only the dependent record/table/validation functions; add a small compatible JSON restore adapter; and update fixtures/tests and documentation. Runtime and generic save/export utilities were preserved.

## A. Change map

| Survey requirement | Old behavior | New behavior | Files/modules changed |
|---|---|---|---|
| Opening, interests, working terms | Earlier script and terms | Revised wording and declaration; five local font increments | `R/constants.R`, `app.R`, `R/ui_helpers.R`, `www/styles.css`, `R/data_model.R` |
| Q1–Q3 expert profile | Earlier expertise options and summary fields | Revised Applies/Primary subset, experience/regions, structured component expertise | Constants, UI, data model, dependent tests |
| A–K and Q4–Q6 component review | Earlier A–J catalogue; custom K–M | Exact revised A–K; custom L–N available in products; Yes→Q5; Q6 standalone; uncertainty responses distinct | Constants, UI/server, data model, recovery adapter, tests |
| Complete Products 1–5 | Construct up to five, prioritize up to three, then global assessment sections | Complete Product 1, then 2, then 3; optional 4/5; clickable persistent ribbon; sixth rejected | `app.R`, `R/ui_helpers.R`, `www/app.js`, `www/styles.css`, `config.R`, data model/tests |
| Product outcomes and burden | Richer legacy outcome/conditions/monitoring questions | Revised outcome, remission duration, assessment point, availability, delivery/monitoring, eligibility, regimen/encounters, selected-component administration counts | Constants, reusable product UI, data model/validation, tests |
| Product uncertainty | Estimates within prioritized deep assessments | Every product's applicable P5/P50/P95; optional separate eradication/remission triplets; product definition carried forward | UI/server, data model/validation, tests |
| Q9–Q11 | Earlier closing presentation | Exact revised multiline closing questions | `app.R`, tests; existing closing schema retained |
| Persistence/export compatibility | Existing autosave and JSON/CSV/ZIP writers; no restore UI/migration helper | Revised structured records and relational tables; JSON restore with original legacy record archived | `R/data_model.R`, new `R/recovery_helpers.R`, `app.R`, fixtures/tests |

## B. Implementation summary

- A single reusable product editor supplies the full sequence for every created product. Three core products are always available; optional products are capped at five. Earlier answers survive navigation and revision. The sticky ribbon retains the current product, and moving to a product scrolls to its first question.
- Follow-up edits use the user's exact six-paragraph opening, make Q6 independent, remove the duplicate component-library toggle in Products, add headers 3.1–3.9 and increase Products-only text by two 2px increments (+4px). Minimum delivery-setting definitions precede a spacious checkbox list; multiple selections persist and export separately.
- Exact revised scientific wording/options replace the earlier instrument. No blank monitoring option, new outcome category, slider, or drag-and-drop interaction was introduced.
- Component administration rows follow each product's own selected components. Treatment encounters explicitly exclude surveillance after completing the regimen.
- Validation flags percentile range/order problems, Primary selections outside Applies, and contradictory eligibility selections. It does not reorder or silently correct scientific responses. A notification explains a Primary selection removed when its Applies selection is deselected.
- The requested typography changes are scoped to the working-terms and candidate-component presentations: five **2px increments = +10px**. Titles change from **16px to 26px** (`1rem` → `calc(1rem + 10px)`); descriptions from **14.4px to 24.4px** (`0.9rem` → `calc(0.9rem + 10px)`); component-code text also gains 10px. Unrelated text sizes are unchanged. Both presentations were visually inspected in the browser.
- Runtime configuration, installation/launch scripts, save destinations, Box-path/environment override behavior, session identifiers, 30-second autosave setting, timestamp collision handling, and generic JSON/CSV/ZIP writers are preserved. The supplied baseline had no checksum or revision-handling mechanism to modify.

## C. Schema impact

**New JSON fields:** instrument revision and financial-interest declaration/details; structured component catalogue; per-product separate-outcome flag, delivery requirements and Other specifications, biological eligibility/Other/notes, regimen duration, component administration records, inpatient admissions/days, and outpatient treatment visits. `input_state` retains inactive conditional drafts for recovery. `legacy_session` archives the original record when recovering an earlier schema.

**Modified JSON fields:** revised expertise choices and structured component-specific expertise; standard catalogue extended through K and custom codes shifted to L–N; product assessment now applies to every product. Minimum delivery setting is now an array, including when one setting is selected; schema 1.2.0 scalar values restore as one selection. Existing `deep_dive.outcome_definition` and `deep_dive.probability_estimates` containers are retained to limit dependency changes. Remission duration accepts the instrument's free/numeric duration or Lifelong. Closing field names are unchanged.

| CSV impact | Tables |
|---|---|
| New | `expertise_areas`, `component_expertise`, `component_catalogue`, `product_components`, `delivery_requirements`, `delivery_settings`, `biological_eligibility`, `regimen`, `component_administrations` |
| Modified | `session`, `component_review`, `products`, `outcome_definitions`, `probability_estimates` |
| Existing schema retained | `closing` |
| Retired from revised exports | `conditions`, `remission_duration_estimates`, `rebound_and_disengagement`, `monitoring_domains`, `monitoring_schedule` |

All **15** active tables include `session_code`. Product-child tables carry `product_id` and `product_label`; component rows additionally carry stable component codes/names. Probability rows carry outcome and product assessment value/unit. `delivery_settings` stores one row per selected setting with its code/label, while `delivery_requirements` retains one product row and readable code/label summaries. Existing collapsed summary columns remain where useful, alongside new normalized selections.

**Retired active UI fields:** product prioritization, income/geographic setting, old open condition probes, plasma HIV RNA threshold, eradication criterion, remission-duration percentiles, rebound/disengagement assumptions, and legacy monitoring domains/schedules.

**Legacy-only preservation:** those retired responses, obsolete expertise/outcome values, and original custom-component codes remain verbatim inside `legacy_session`; they are not newly solicited. Schema 1.0.0/1.1.0 recovery remaps declared expert additions K–M to L–N, retaining the source codes in the archive. An old combined outcome becomes the revised uncertain primary option with separate estimates and an explicit review notice. Missing revised judgments remain blank. Recovery clears omitted products/review slots before restoring a smaller interview, preventing dormant answers from another interview from returning.

## D. Executed validation

The original baseline validation passed: 15 R files parsed and 39 assertions passed. The initial revised validation passed 28 test cases and 665 assertions. The follow-up validation passed: **18 R files parsed; 36 test cases; 743 successful assertions** (272 data-model, 332 export, 46 validation, 93 workflow). There were no test failures, test warnings, or skipped tests. The inherited Windows `LC_*=C.UTF-8` environment produced startup locale warnings; verification used the installed Windows UTF-8 locale without changing application runtime code. Subsequent width/inline-spacing polish received focused syntax/render checks and browser layout inspection.

| # | Required test | Result | Executed evidence |
|---|---|---|---|
| 1 | App parses and launches | PASS | Final `validate_project.R`; actual localhost Shiny launch and browser use |
| 2 | Section 1 values persist | PASS | Model/JSON/CSV round trips; browser profile saved and restored |
| 3 | Section 2 additions/review persist | PASS | Structured round trips; custom L and Q6 recommendation in live saved record |
| 4 | Exactly three products can be completed | PASS | Three-product ready validation and server save; browser completed core set before adding optional products |
| 5 | Product 4 can be added | PASS | Server test and actual Add Product interaction |
| 6 | Product 5 can be added | PASS | Server test and actual Add Product interaction |
| 7 | Product 6 cannot be added | PASS | Server event at five leaves count five; Add Product absent in browser at cap |
| 8 | Independent product values | PASS | Distinct five-product fixtures and live product values |
| 9 | Switching preserves responses | PASS | Server switching/revision assertions; browser revisited earlier products |
| 10 | Correct component administration rows | PASS | Selected-component row tests; live five-product export contains nine linked administration rows |
| 11 | Remission conditionals | PASS | Conditional wiring/record tests; browser remission duration hidden for eradication, visible for remission/either |
| 12 | Other fields | PASS | Conditional wiring/validation tests; live delivery/eligibility Other specifications persisted |
| 13 | Percentile range validation | PASS | Automated range tests; browser entered 101 and showed explicit feedback |
| 14 | Percentile order validation | PASS | Automated order tests; browser entered P5=70/P50=50 and showed explicit feedback; values were not reordered |
| 15 | Autosave and restore preserve new fields | PASS | Autosave writer/round-trip tests and live autosave restore; five-product JSON restored in browser, including closing answers |
| 16 | JSON preserves all new fields | PASS | Complete round-trip assertions and live saved record audit |
| 17 | Normalized relational linkage | PASS | Session/product/component/outcome linkage assertions and live export audit |
| 18 | Existing save/export behavior | PASS | Timestamped saves, collision handling, destination override/no fallback, autosave, JSON/CSV/ZIP tests; actual save and browser ZIP download |
| 19 | Closing remarks persist | PASS | Server save/JSON/CSV assertions; all three closing answers in final live save and browser restore |
| 20 | Both requested tables visibly larger | PASS | Browser screenshots and computed title/body sizes 26px/24.4px |
| 21 | Removed legacy fields not visible | PASS | Rendered UI absence assertions and facilitator browser walkthrough |

**Initial schema 1.2.0 full facilitator walkthrough: PASS.** Opening → Profile → Components → complete Product 1 → complete Product 2 → complete Product 3 → add/complete Product 4 → add/complete Product 5 → Closing → validation/save/export. That live record has five products, nine administration rows, six outcome triplets, populated Q9–Q11, and validation **ready / 0 errors / 0 warnings**. Its initial bundle contains 14 CSVs, JSON, and the validation report (16 files).

**Live institutional Box synchronization: NOT TESTED.** The actual browser save used the existing `REALISE_INTERVIEW_DIR` override pointing to an isolated local validation directory. Box destination selection/failure behavior was tested; institution account/synchronization was not exercised. Precise autosave timer timing and legacy-file upload through the browser were not separately tested; the configured interval, actual autosave artifact, and legacy adapter round trips were verified.

Evidence retained in ignored `.validation/`: `baseline-validation.log`, `final-validation.log`, `final-live-export.log`, the final live saved folder `walkthrough/saves/QA-SURVEY-WALKTHROUGH_20261005_002220`, and `walkthrough/final-bundle.zip`. Screenshots are `walkthrough/working-terms.jpg`, `components.jpg`, `product-assessment.jpg`, `final-validation.jpg`, and `closing-restored.jpg`. All interview responses in these artifacts are synthetic QA data.

**Follow-up checks: PASS.** The running browser verified all six opening paragraphs; a later requested formatting edit removes the bold emphasis while preserving the exact wording (focused rendered-text check passed); Q5 visible only for Yes while Q6 stays visible for Yes/No/Not sure/I don't know; the duplicate product library is absent; numbered headers 3.1–3.9 are present; product body/controls are 20px and headers 22px, while profile controls remain 16px and catalogue titles/descriptions remain 26px/24.4px. All four delivery definitions precede the choices. The final checkbox group spans approximately 1134px at the tested desktop viewport, with two spacious columns and both selections visible. Schema 1.2.0 single-setting recovery was exercised in the browser; schema 1.3.0 array recovery was exercised by automated round trips. A stale validation-browser connection after restart was replaced with a fresh tab for final layout verification.

Follow-up live save `walkthrough/saves/QA-SURVEY-WALKTHROUGH_20261005_014434` contains five products, both Product 1 delivery settings, six normalized delivery-setting rows, populated closing remarks, 15 CSV files plus JSON/report (17 files), and validation ready with zero errors/warnings. Save and review show both setting labels without truncating the responses. Follow-up suite log: `.validation/followup-validation.log`; final layout screenshot: `.validation/walkthrough/followup-delivery-final.jpg`.

## E. Changed files

| File | Change | Purpose |
|---|---|---|
| `.gitignore` | Modified | Exclude local validation library and evidence artifacts |
| `INSTRUMENT_MAPPING.md` | Modified | Exact revised field mapping, font changes and compatibility scope |
| `R/constants.R` | Modified | Revised scripts, definitions, catalogue and response options |
| `R/data_model.R` | Modified | Product/profile/review records, validation and normalized tables |
| `R/ui_helpers.R` | Modified | Reusable complete product editor, question helpers and summaries |
| `R/recovery_helpers.R` | Added | Minimal revised/legacy JSON recovery adapter |
| `README.md` | Modified | Revised workflow, output tables and recovery instructions |
| `SURVEY_REVISION_REPORT.md` | Added | Change map, schema impact, executed validation and remaining issues |
| `app.R` | Modified | Revised navigation, conditional questions, product state and restore integration |
| `config.R` | Modified | Response schema/instrument revision; retire maximum-prioritized-products setting |
| `tests/testthat/helper-setup.R` | Modified | Structured revised synthetic interview fixtures |
| `tests/testthat/test-data-model.R` | Modified | New fields, product independence and table relationships |
| `tests/testthat/test-export.R` | Modified | Save/ZIP/autosave/recovery and legacy compatibility assertions |
| `tests/testthat/test-validation.R` | Modified | Revised completeness, logical coherence and percentile rules |
| `tests/testthat/test-workflow.R` | Added | Shiny UI/server navigation, cap, switching and complete save workflow |
| `tests/fixtures/legacy-session.R` | Added | Original-input and original-record compatibility fixture |
| `tests/fixtures/legacy-session.json` | Added | Original schema JSON, including custom-code collision and retired responses |
| `tests/fixtures/README.md` | Added | Fixture provenance and expected recovery behavior |
| `www/app.js` | Modified | Scroll to product start after product navigation |
| `www/styles.css` | Modified | Scoped readability increases, product presentation and sticky compact ribbon |

No project files were deleted. `R/helpers.R`, `R/export_helpers.R`, `install_packages.R`, `run_app.R`, `validate_project.R`, and `tests/testthat.R` are unchanged from the preserved baseline. Local validation dependencies/scripts/results are ignored artifacts, separate from the 20 changed project files above.

## F. Remaining issues

**Blockers:** none identified in the implemented workflow or executed checks.

**Non-blocking limitations:** live institutional Box synchronization was not tested. Earlier records require facilitator review because the revised instrument adds questions and changes options. The existing three-slot expert-addition/review mechanism is retained. At narrower browser widths the product ribbon uses its existing horizontal scrolling behavior so all five products remain available.

**Optional future improvements:** test the institution's synchronized Box folder during deployment verification; expand expert component/review entry capacity if study operations require more than the existing three entries. No unrelated runtime/sustainability refactoring is included.

## G. Scope and provenance

The revised survey governs scientific content; the preserved local application governs technical infrastructure. The authoritative Word file was read without modification (SHA-256 `B1C5A56C673EE154C0C91A4D78317A01F6478F965CB4BE3D3E71D2D679A5AFA3`). The two font comments and the complete-product/minimum-three/maximum-five comment are implemented. Detailed input/record mapping is in `INSTRUMENT_MAPPING.md`.

## H. Interests and monitoring follow-up (2026-10-05)

Section 0 now displays “Declaration of financial and/or non-financial interests”, with “I have interests to disclose” and “I have no interests to disclose”. The details label and validation prompts cover both types of interest. Existing declaration input IDs and export column names remain compatible with saved interviews.

In section 3.6, immediate post-administration monitoring and long-term monitoring use checkbox groups spanning the available width. The immediate-monitoring title occupies one line at the tested desktop viewport. Other details appear whenever Other is included among the selected choices.

Schema 1.4.0 stores both monitoring fields as arrays, including empty and single-choice responses. CSV delivery summaries contain every selected code and label. Earlier schema 1.2.0/1.3.0 single-choice monitoring responses restore as one selected checkbox. Regression coverage includes multiple-choice persistence, JSON and CSV exports, older scalar recovery, product navigation and Other details.

Browser checks verified the exact declaration wording, two simultaneous selections in each monitoring group, and Other fields appearing within combinations. The layout screenshot is `.validation/walkthrough/monitoring-updates.jpg`.

**Validation: PASS.** `validate_project.R` passed R syntax, data-model, export, validation and Shiny workflow checks, and confirmed `app.R` creates a Shiny application. The complete run is retained in `.validation/interests-monitoring-validation.log`.

## I. Section typography follow-up (2026-10-07)

Additional font increments use the established 2px step. Section 1 receives four increments (+8px) throughout its content and local navigation. Section 2 questions Q4–Q6 receive four increments (+8px), scoped to question content. Product subsections 3.1–3.9 receive two more increments (+4px), bringing assessment body/controls to 24px and headings to 26px. Section 4 questions Q9–Q11 receive five increments (+10px), scoped to question content.

Working terms, the Components catalogue, and the section 3 introduction, navigation and product ribbon retain their previous sizes. These presentation edits do not change response fields, schema or exports.

**Verification: PASS.** The full `validate_project.R` run passed; its log is `.validation/font-increase-validation.log`. At the tested 1257px desktop viewport, browser computed-font checks confirmed section 1 and Q4–Q6 labels/options/inputs increase from 16px to 24px, product assessment text from 20px to 24px, all 45 product subsection headings from 22px to 26px, and Q9–Q11 labels/inputs from 16px to 26px. Section 1 Q1–Q3 headings are 32px, the Q5 heading is 26px and profile navigation buttons are 22px. Controls remain readable without clipping, and the immediate-monitoring title stays on one line.

Browser checks also confirmed that catalogue and working-term titles/descriptions remain 26px/24.4px; the product header remains 24.8px, introduction 20px, navigation 18px and ribbon 14.4px. Screenshots are retained in `.validation/font-preview/`: `section-1.jpg`, `section-2-Q4-Q5.jpg`, `section-2-Q6.jpg`, `section-3.jpg` and `section-4.jpg`. Earlier validation results above remain the historical record for their respective revisions.
