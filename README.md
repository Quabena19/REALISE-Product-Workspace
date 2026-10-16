# REALISE Product Workspace 0.4.0

Version 0.4.0 includes the New approach survey and subsequent facilitator revisions (response schema 2.3.0), built from the preserved local v0.3.0 baseline. See [CHANGELOG.md](CHANGELOG.md) for the release record. Earlier revision reports retain the versions and branch names that applied when they were written.

This is a facilitator-operated R Shiny application for the REALISE expert elicitation interview. The facilitator runs the application locally, shares the application window, enters the expert's judgments, and asks the expert to verify each visible product and estimate.

## What the application implements

- The revised five-paragraph opening script, financial and/or non-financial interests declaration and working terms
- Structured expertise Applies/Primary and professional experience; Q3 is retired from the active questionnaire
- Candidate components A–J, three expert-added components L–N, and component review recommendations; B is Vectored Immunotherapy and K is retired
- Three core products and optional Products 4 and 5, each receiving a complete assessment
- Persistent clickable product navigation and independent product responses
- Six product subsections covering components, outcome and efficacy/durability, biological eligibility, clinical availability, delivery/monitoring and regimen characterization
- Independent Aspirational/Realistic initial-success estimates, sustained ART-free viral control, and eradication cumulative-failure estimates
- Five eligibility text domains and free-text regimen responses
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
6. Elicit initial success out of 100 treated recipients. For ART-free viral control, elicit percentages maintaining uninterrupted control at 1, 2, 5 and 10 years among the initial responders represented by this product's Realistic initial-success estimate. Both durability scenarios use that same denominator. Changing the denominator does not rescale percentages. Eradication assessments retain cumulative outcome loss. Review validation messages with the expert; responses are never adjusted automatically.
7. Complete Q9–Q11, review validation, and select **Download interview Excel workbook** for the primary readable export. Use **Save interview files to WashU Box** to retain the workbook with the complete JSON, CSV files and validation report, or download the bundle.
8. To recover an interview, use the JSON restore control on Start with an autosave or session.json file. Legacy recoveries require review of fields that do not map directly to the revised instrument.

## Data outputs

The primary **Download interview Excel workbook** button exports the current session, including partially completed interviews, as `REALISE_Interview_[session_code].xlsx`. The filename sanitizes the coded session identifier and uses `session` when it is blank. No validation gate prevents export; warnings remain available for review.

The workbook follows the supplied `GBK- test001.xlsx` presentation reference while using recorded workspace responses as its data source. **Section 0 & 1** combines session information and expert profile; **Section 2** distinguishes the predefined component catalogue from expert additions, review recommendations and responses. One **Product N** sheet is generated for each product record actually present, including partial products, with no extra product sheets. **Closing** retains final questions and distinguishes missing comments from recorded responses. Product responses are matched by session code and product identifier. Aspirational and Realistic estimates appear alongside each other, with follow-up times as rows. New sustained-control tables display percentage units and the common Realistic initial-responder denominator. Unanswered estimates stay distinct from zero, No and Not applicable. Free-text responses are retained in full with wrapping. Manual differences in the reference workbook are not copied into recorded responses.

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
- `delivery_requirements.csv`
- `delivery_settings.csv`: one row per selected delivery setting, linked to its session/product
- `biological_eligibility.csv`: five product-specific text domains and response status
- `regimen.csv`: inpatient admissions and outpatient treatment visits; total regimen duration and total inpatient days are retired
- `component_administrations.csv`: component-linked free-text counts and administration timing
- `initial_success_estimates.csv`: outcome-specific Aspirational/Realistic estimates out of 100 treated recipients
- `durability_estimates.csv`: new conditional sustained-control percentages with their Realistic initial-success denominator; eradication retains cumulative-failure counts out of 100 initial responders. Measurement metadata, source schema and historical flags distinguish older recorded counts from new percentages.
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

`../New approach.docx`, including its three embedded comments, and subsequent user revisions govern the survey. The latest revisions replace percentile elicitation with separate initial-success and conditional-durability scenarios. [INSTRUMENT_MAPPING.md](INSTRUMENT_MAPPING.md) records the current field mapping; [REVISION_COMPLETION_REPORT.md](REVISION_COMPLETION_REPORT.md) contains the final wording, schema changes, executed validation and unresolved scientific definitions. [SURVEY_REVISION_REPORT.md](SURVEY_REVISION_REPORT.md) preserves the earlier change map and validation record.

Each active product follows six subsections: 3.1 Components; 3.2 Intended Outcome and Efficacy/Durability; 3.3 Biological Eligibility; 3.4 Clinical Availability; 3.5 Delivery Setting and Monitoring; 3.6 Regimen Characterization. Products use P1–P5 rather than custom labels. The primary outcome choices remain Eradication of HIV, ART-free viral control and Unable to judge / uncertain. Only the selected assessable outcome contributes current response rows; inactive current drafts remain available for editing. Unable to judge suppresses outcome assessments.

Initial success asks how many of 100 treated recipients achieve the outcome. ART-free control durability asks what percentage of this product's Realistic initial responders maintain uninterrupted control at 1, 2, 5 and 10 years from initial confirmation of viral control. Both scenarios use that same denominator; a value of 80 means 80%, without conversion to 0.80 or an absolute count. Sliders use five-unit increments, and saved fractional percentages remain exact with an off-step warning. Missing, zero or invalid responder denominators make entered percentages unsupported observations; values remain recorded as drafts and are never exported with valid status. Aspirational percentages should be at least Realistic and neither scenario should increase over time. Eradication retains its count-based failure behavior, whole-number validation and provisional follow-up metadata. Consistency concerns produce messages without changing judgments. No overall sustained-success curve or derived responder counts are calculated.

The expected length of ART-free viral control and total regimen duration questions are removed from active collection, validation, review and current JSON/CSV exports. Eligibility collects text for age, viral suppression, CD4 count, early treatment/acute infection and pregnancy/childbearing. “No relevant restriction”, “Unable to judge” and unanswered remain distinguishable. Every selected component has separate count and timing/frequency/schedule text fields; “Not applicable” is available without requiring drug/non-drug classification or automatic calculations.

The declaration continues to cover financial and/or non-financial interests, with “I have interests to disclose” and “I have no interests to disclose”. Minimum delivery setting and both monitoring questions retain their checkbox behavior, JSON arrays and CSV summaries; Other details appear whenever Other is selected. The label “Routine HIV follow-up” retains stored value `routine`. Section 0 body text now matches Working Terms descriptions at 24.4px. Other readability increases remain scoped: profile and Q4–Q6 ordinary controls are 24px, product assessment body/controls 24px and headings 26px, and Q9–Q11 controls 26px. Working terms and catalogue typography retain their earlier sizes.

Q3, custom product labels, assessment point, percentile estimates, remission-duration inputs and categorical eligibility are retired from active collection and current analytical tables. Restore supports schemas 1.0.0–1.4.0 and 2.0.0–2.3.0. Earlier 1.x records remain verbatim under `legacy_session`, without converting percentiles into scenarios; new constructs remain unanswered for review. Retired K selections remain archived; historical custom additions retain L–N or are remapped from the original K–M codes when appropriate. Inactive current drafts survive editing/recovery but are excluded from current analytical responses.

Schema 2.3.0 retains `conditional_sustained_control` and stable `sustained_remission` input IDs while adding explicit `durability_measurement` metadata: Realistic initial-success denominator, denominator status and population, percentage unit, viral-control confirmation origin and conditional sustained-control definition. Normalized durability rows use `conditional_sustained_viral_control_percentage` for new percentages, `cumulative_failure` for original losses, and `sustained_viral_control_count` for historical schema 2.2 counts. Schema 2.0/2.1 losses and schema 2.2 counts are not inverted, rescaled or populated into the new percentage inputs. Original remission assessments remain under `products[].historical_durability`, with their source schema and meanings; the complete original interview remains under `legacy_session`. Initial success, eradication, eligibility and other compatible responses restore unchanged. CSV consumers must use unit, measurement definition, denominator status, source schema and historical flags rather than interpreting all numbers as the same measurement.

Workbook and consolidated CSV exports preserve historical measurement meanings. Original cumulative-failure counts, schema 2.2 sustained-control counts and older P5/P50/P95 percentiles retain their values and labels. Restoring an older session leaves the newly defined percentage responses unanswered and retains historical durability separately. The hidden **Recorded data** worksheet and consolidated CSV source-record ledger preserve the complete supplied source, including its archive, without mixing responses across sessions or products.

The supplied folder had no Git metadata. A local baseline commit preserves the original v0.3.0 files; version 0.4.0 records the accumulated revisions for the `main` branch. Box destination logic and timestamped save behavior are preserved. The workbook uses `openxlsx` alongside the existing R dependencies; JSON and CSV serialization remain available, and saved folders and ZIP bundles include the workbook. Generated interview outputs, autosaves and local validation artifacts are excluded from Git.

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
