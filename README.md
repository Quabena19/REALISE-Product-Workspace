# REALISE Product Workspace 0.5.0

Version 0.5.0 includes the New approach survey and subsequent facilitator revisions (response schema 2.5.0), built from the preserved local v0.3.0 baseline. It includes P20/P50/P80 assessments, categorical clinical eligibility, scenario-specific control length, follow-up frequency and encounter counts, and the October 23 Total Duration of Treatment addition. See [CHANGELOG.md](CHANGELOG.md), [SCENARIO_REVISION_REPORT.md](SCENARIO_REVISION_REPORT.md) and [TREATMENT_DURATION_REVISION_REPORT.md](TREATMENT_DURATION_REVISION_REPORT.md). Earlier revision reports retain their original version identifiers.

This is a facilitator-operated R Shiny application for the REALISE expert elicitation interview. The facilitator runs the application locally, shares the application window, enters the expert's judgments, and asks the expert to verify each visible product and estimate.

## What the application implements

- The revised five-paragraph opening script, financial and/or non-financial interests declaration and working terms
- Structured expertise Applies/Primary and professional experience; Q3 is retired from the active questionnaire
- Candidate components A–J, three expert-added components L–N, and component review recommendations; B is Vectored Immunotherapy and K is retired
- Three core products and optional Products 4 and 5, each receiving a complete assessment
- Persistent clickable product navigation and independent product responses
- Six product subsections covering components, outcome and efficacy/durability, clinical eligibility, clinical availability, delivery/monitoring and regimen characterization
- Independent P20/P50/P80 initial-success and durability estimates at 1, 2, 5, 10 and 20 years; sustained ART-free control and eradication cumulative loss keep their distinct meanings
- Clinical eligibility: multiselect age and viral suppression, single-select pregnancy eligibility, and Other text
- Independent Pessimistic/Realistic/Optimistic control length, follow-up frequency, total treatment duration and inpatient/outpatient encounter estimates, with explicit categorical and unanswered states
- Separate administration count and timing/frequency/schedule fields for every selected component, with “Not applicable” suggestions
- Q9–Q11 closing remarks, product review, validation report, one section-organized Excel workbook per interview, direct WashU Box save, automatic JSON backup and structured exports
- Restore of revised or legacy session JSON, with the original legacy record preserved for compatibility

## Requirements

- R 4.2 or later
- A current web browser
- Internet access once to install packages; the interview application itself runs locally

Required R packages are `shiny`, `jsonlite`, `zip`, and `openxlsx`. `testthat` and `readxl` are used for validation, including independent workbook readback. Workbook generation uses the application's R runtime and does not require Microsoft Excel or Node.js to be installed.

## Install

Open R or RStudio, set the working directory to this folder, and run:

```r
source("install_packages.R")
```

## Validate before first use

From a clean R session in the project directory, run:

```r
source("validate_project.R")
```

This parses every R file, confirms required package functions, executes the unit and export tests, and verifies that `app.R` creates a Shiny application object.

With Node.js available, also check the scenario slider's unanswered/zero and restoration behavior:

```sh
node tests/js/scenario-slider-binding.test.cjs
node tests/js/eligibility-exclusivity.test.cjs
node tests/js/bounded-scenario-binding.test.cjs
```

## Run

Either run:

```r
shiny::runApp(".", launch.browser = TRUE)
```

or, from a command line opened in this folder:

```text
Rscript run_app.R
```

The application binds only to `127.0.0.1`, so it is available on the facilitator's computer rather than exposed to the network.

## Recommended interview workflow

1. Enter a coded session identifier, then read the opening script and financial and/or non-financial interests declaration.
2. Share the browser window and turn on **Screen-share mode** to hide facilitator-only prompts.
3. Complete Expert Profile and Component Review. Q5 appears for Yes; Q6 is a standalone question available for every Q4 response.
4. Complete Product 1 through subsections 3.1–3.6, then Product 2, then Product 3. Products retain their P1–P5 identifiers. Use the persistent ribbon to return to an earlier product.
5. After Product 3, optionally add Product 4 and then Product 5. Every added product receives the same complete assessment.
6. Elicit P20 (Pessimistic), P50 (Realistic/median) and P80 (Optimistic) initial success out of 100 treated recipients. For ART-free viral control, elicit the same percentiles for percentages maintaining uninterrupted control at 1, 2, 5, 10 and 20 years among this product's P50 initial responders. All three percentiles use that same denominator; changing it does not rescale answers. Eradication retains cumulative loss out of 100 initial responders, labeled Lower/Median/Upper loss. Review nonblocking warnings with the expert; answers are never adjusted automatically.
7. Complete Q9–Q11, review validation, and select **Download interview Excel workbook** for the primary readable export. Use **Save interview files to WashU Box** to retain the workbook with the complete JSON, CSV files and validation report, or download the bundle.
8. To recover an interview, use the JSON restore control on Start with an autosave or session.json file. Legacy recoveries require review of fields that do not map directly to the revised instrument.

## Data outputs

The primary **Download interview Excel workbook** button exports the current session, including partially completed interviews, as `REALISE_Interview_[session_code].xlsx`. The filename sanitizes the coded session identifier and uses `session` when it is blank. No validation gate prevents export; warnings remain available for review.

The workbook follows the supplied `GBK- test001.xlsx` presentation reference while using recorded workspace responses as its data source. **Section 0 & 1** combines session information and expert profile; **Section 2** distinguishes the predefined component catalogue from expert additions, review recommendations and responses. One **Product N** sheet is generated for each product record actually present, including partial products, with no extra product sheets. **Closing** retains final questions and distinguishes missing comments from recorded responses. Product responses are matched by session code and product identifier. P20, P50 and P80 estimates appear alongside each other, with five follow-up times as rows. Sustained-control tables display percentage units and the common P50 initial-responder denominator. Historical scenario assessments retain their original labels and units. Unanswered estimates stay distinct from zero, No and Not applicable. Free-text responses are retained in full with wrapping. Manual differences in the reference workbook are not copied into recorded responses.

A hidden **Recorded data** worksheet preserves the complete supplied session as ordered JSON chunks, including inactive drafts, retired or unknown fields and archived `legacy_session` records. The readable sheets use the supplied record's original values and meanings. This archival sheet preserves data that has no active questionnaire field without mixing it into another product's responses.

The **Save interview files to WashU Box** button creates a separate timestamped directory for each save under:

```text
C:\Users\fasci\Box\HIV Cure Research Preferences Study\REALISE_R01_Funded\Expert_Elicitation\Interview_files
```

For example, session `EXP-001` saved at 14:35:20 UTC is written to a folder named `EXP-001_20260917_143520`. Each interview folder contains:

- `session.json`: complete nested session record
- `REALISE_Interview_[session_code].xlsx`: consolidated, section-organized interview workbook
- `REALISE_Interview_[session_code]_Consolidated.csv`: long-format companion with section, product, question, scenario, follow-up, unit, denominator and response-status identifiers; source-record JSON chunks preserve inactive, unknown and archived fields
- `session.csv`: interview and expert-profile metadata
- `expertise_areas.csv`: selected expertise and Primary flags
- `component_review.csv`
- `component_catalogue.csv`: active standard A–J and expert-added L–N components
- `products.csv`
- `product_components.csv`: session/product/component relationships
- `outcome_definitions.csv`: product-specific viral load threshold
- `delivery_requirements.csv`: delivery metadata and scenario-specific follow-up intervals, identified by question/scenario; earlier monitoring responses remain historical
- `delivery_settings.csv`: one row per selected delivery setting, linked to its session/product
- `biological_eligibility.csv`: legacy filename retained; current clinical eligibility has separate category rows, codes, labels, response status and source/historical metadata; original narrative eligibility remains separately identified
- `regimen.csv`: one row per treatment-duration or inpatient/outpatient question and scenario, with separate numeric values, categories and unanswered status; earlier prose remains historical text
- `scenario_responses.csv`: all active new scenario responses, with session/product/question/scenario identifiers, units, typed values, category labels and response status
- `component_administrations.csv`: component-linked free-text counts and administration timing
- `initial_success_estimates.csv`: outcome-specific P20/P50/P80 counts out of 100 treated recipients, with separate historical scenario columns and source/status fields
- `durability_estimates.csv`: conditional sustained-control percentiles with their P50 initial-success denominator; eradication retains cumulative-failure counts out of 100 initial responders. Measurement metadata, source schema and historical flags distinguish older recorded counts from new percentages.
- `closing.csv`
- `validation_report.txt`

While a coded session is active, the application updates data/autosave/<session_code>_autosave.json approximately every 30 seconds. Use the Start JSON restore control to recover a revised or legacy record; the source file is not overwritten.

If the app is moved to another computer or the Box synchronization location changes, set the output folder before launching the app:

```r
Sys.setenv(
  REALISE_INTERVIEW_DIR = "D:/replacement/path/to/Interview_files"
)
```

The environment setting overrides the default path without requiring changes to the application code. The app will not silently fall back to another final-save location if the configured Box parent folder is unavailable. The browser download buttons remain available as a manual fallback.

The **Download consolidated interview CSV** button provides the long-format companion. The **Download CSV and JSON bundle** button includes the workbook, consolidated CSV, complete JSON, existing normalized CSVs and validation report in a ZIP archive. Historical JSON records retain their original schema and values when exported directly; generating a readable export does not migrate or reinterpret the supplied record.

## Data protection

- Store the project on an institution-approved, encrypted computer or drive.
- Use coded expert identifiers and keep any re-identification key outside this application.
- Do not enter proprietary, confidential, trade-secret, or unauthorized information.
- The application does not record audio. Manage consent and audio recording through the approved interview platform and study procedures.
- If deployed to a server later, complete institutional security, access-control, retention, and backup review before collecting data.

## Revised instrument and compatibility

`../New approach.docx`, its embedded comments and subsequent user revisions govern the survey. The October 16, 2026 handoff intentionally replaces active Aspirational/Realistic scenarios with P20/P50/P80 and replaces narrative eligibility with categorical Clinical Eligibility. [INSTRUMENT_MAPPING.md](INSTRUMENT_MAPPING.md) records current mappings; [PERCENTILE_REVISION_REPORT.md](PERCENTILE_REVISION_REPORT.md) records this implementation and validation. Earlier revision reports describe earlier instrument contracts.

Each active product retains six subsections: 3.1 Components; 3.2 Intended Outcome and Efficacy/Durability; 3.3 Clinical Eligibility; 3.4 Clinical Availability; 3.5 Delivery Setting and Monitoring; 3.6 Regimen Characterization. Products use P1–P5. Outcome choices remain Eradication of HIV, ART-free viral control and Unable to judge / uncertain. Only the selected assessable outcome contributes current estimate rows; inactive drafts remain available for editing. Unable to judge suppresses outcome assessments.

Initial success is a whole-number count out of 100 treated recipients. ART-free control durability is a conditional percentage among this product's P50 initial responders, measured from initial confirmation of viral control. All three percentiles use this common population. A value of 80 means 80%; changing P50 does not rescale answers. Missing, zero or invalid denominators retain entered percentages as unsupported drafts, never valid observations. Eradication remains cumulative loss out of 100 initial responders with its existing provisional time-origin metadata. No absolute responder counts or overall sustained-success curve are derived.

P20 ≤ P50 ≤ P80 is expected for every quantity. Maintained-control percentiles should not increase over time; cumulative-loss percentiles should not decrease. Existing reporting warns without changing answers or blocking entry, navigation, saving or export. Slider edits use increments of five. Compatible off-step saved values remain exact; stored fractional percentages are not rounded. Unanswered and deliberate zero remain distinct.

Clinical eligibility records Age (Minors, 18–65, >65, Uncertain), Viral suppression (Suppressed, Unsuppressed, Uncertain), Pregnancy/desire for pregnancy (Yes/No/Uncertain eligibility), and Other text. Age and viral suppression allow multiple eligible categories; Uncertain is exclusive. Blank remains distinct from Uncertain or No. Original CD4 and early-treatment questions are retired from active collection. Their text and all older eligibility judgments remain archived without conversion into new categories or Other text.

The ten expertise options retain Applies/Primary/Other behavior. Drug development and Regulatory affairs use new codes `drug_development` and `regulatory_affairs`; earlier narrower codes and retired `industry_product_development` remain historical and are not silently merged. The first seven expertise codes and Other remain stable.

Schema **2.5.0** retains schema 2.4.0 percentiles under `initial_success` and `conditional_sustained_control` / `conditional_failure`, using `p20`, `p50`, `p80` keys. Durability metadata identifies the unit, common P50 denominator/population/status, definition and origin. Five follow-up times remain 1, 2, 5, 10 and 20 years; their input IDs and elicitation method are unchanged.

Section **3.2.3 length of ART free control** appears only for ART-free viral control: each scenario accepts a whole-number 1–20-year estimate, Less than 1 year, or More than 20 years. Existing sustained-control questions move to **3.2.4**. Section 3.5 asks **How frequent is follow-up required?**, with 1–12 months or More than 12 months. Section 3.6 adds **Total Duration of Treatment** directly below the regimen definition, with whole-number 1–12-month estimates and exclusive `<1 month` / `>12 months` checkboxes. It also captures inpatient admissions and outpatient treatment visits separately, each with 1–10, an explicit zero option, or More than 10. These controls use independent Pessimistic/Realistic/Optimistic scenarios, without assigning percentile identities or imposing numeric ordering.

Each new response is an object with `type`, `value` and `category`: numeric values (including explicit zero for encounters), categorical codes (`less_than_1`, `more_than_20`, `more_than_12`, `more_than_10`, `below_1_month`, `above_12_months`), or unanswered. Inactive fields are null. Category responses never become numeric boundaries. A neutral slider position records no answer; Clear response restores unanswered. Selecting a category or zero clears the numeric selection; moving the slider clears those options. Product `input_state` retains hidden control-length drafts, outside active analytical observations. Earlier schema 2.5.0 saves that omit treatment duration restore its three estimates as unanswered.

Restore supports schemas 1.0.0–1.4.0 and 2.0.0–2.5.0. Schema 2.4.0 percentiles and categorical eligibility restore normally. Earlier monitoring selections and encounter prose remain under `historical_questionnaire_responses` and the complete original `legacy_session`; new scenario questions start unanswered. Older Aspirational/Realistic values are never converted into percentiles; older P5/P50/P95 records are not relabeled. Product-level `historical_outcome_assessments`, `historical_durability` and `historical_eligibility` retain their established meanings. Repeated recovery retains existing archives without needless nesting. Unsupported scenario objects restore as unanswered with their original record preserved for review. Retired K and earlier expert-added component remapping retain their established behavior.

Current normalized estimate tables add `p20`, `p50`, `p80` and source/status fields while retaining `aspirational` / `realistic` columns for historical rows. The consolidated CSV has separate `percentile` and `time_origin_status` fields; `scenario` identifies original scenarios. Consumers must distinguish source schema, historical flag, unit, denominator status, measurement definition and follow-up origin/status. Inactive drafts remain outside current analytical observations. The hidden **Recorded data** worksheet and consolidated source ledger retain the complete supplied source, including unknown and archived fields.

The declaration radio options remain directly visible with conditional disclosure details. Delivery setting and immediate monitoring multiselects, component administration count/timing text, output destinations and existing elicitation typography remain unchanged. New scenario controls have compact styling. Q3, custom labels, assessment point, old remission-duration fields, the historical single total-regimen-duration field and total inpatient days remain retired. The new control-length and treatment-duration questions have their own identifiers; historical answers are not inferred as responses to either question. No new scientific eradication-failure definition is introduced.

The supplied folder had no Git metadata. A local baseline commit preserves the original v0.3.0 files; version 0.5.0 records the accumulated revisions for the `main` branch. Box destination logic and timestamped save behavior are preserved. The workbook uses `openxlsx` alongside the existing R dependencies; JSON and CSV serialization remain available, and saved folders and ZIP bundles include the workbook. Generated interview outputs, autosaves and local validation artifacts are excluded from Git.

## Items that can be configured later without redesigning the app

- REALISE or Washington University branding
- Direct write-back to REDCap or another approved database
- Hosted multi-user deployment
- A facilitator console on a second screen
- A generated respondent-confirmation report

## Project structure

```text
REALISE_Product_Workspace/
  app.R
  config.R
  INSTRUMENT_MAPPING.md
  install_packages.R
  run_app.R
  validate_project.R
  R/
    constants.R
    data_model.R
    export_helpers.R
    excel_export_helpers.R
    consolidated_export_helpers.R
    recovery_helpers.R
    helpers.R
    ui_helpers.R
  www/
    app.js
    styles.css
  tests/testthat/
```
