# REALISE Product Workspace

Version 0.3.0

This is a facilitator-operated R Shiny application for the REALISE expert elicitation interview. The facilitator runs the application locally, shares the application window, enters the expert's judgments, and asks the expert to verify each visible product and estimate.

## What the application implements

- Expert profile and component-specific expertise
- Review of candidate HIV cure components A-J
- Up to three expert-added components and three component-refinement recommendations
- Construction of one to five candidate cure products
- Selection of no more than three products for detailed assessment
- Automatic carry-forward of product identifiers, labels, components, intended outcomes, availability, and setting
- Product-specific eligibility, delivery, infrastructure, and outcome-definition fields
- Free-text plasma HIV RNA threshold criteria for remission success
- Read-only carry-forward of each product's Section 4 outcome definition into Section 5
- Conditional eradication and ART-free viral remission pathways
- P5, P50, and P95 probability estimates with range and ordering validation
- Remission-duration estimates with weeks, months, years, permanent or lifelong, and unable-to-judge options
- Product-specific rebound, disengagement, and monitoring schedules
- Closing assessment, product review, validation report, direct WashU Box save, automatic JSON backup, and structured exports

## Requirements

- R 4.2 or later
- A current web browser
- Internet access once to install packages; the interview application itself runs locally

Required R packages are `shiny`, `jsonlite`, and `zip`. `testthat` is used for validation.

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

1. Use a coded session identifier, not the expert's name.
2. Share only the browser window containing the application.
3. Turn on **Screen-share mode** to hide facilitator-only prompts.
4. Ask the question orally and allow the expert to finish before entering or refining the response.
5. Keep the persistent product ribbon visible and read each completed product back for confirmation.
6. Select no more than three products for the detailed sections.
7. Enter P5, P50, and P95 as exact values. If the order is incoherent, ask the expert to review the entries; do not reorder them automatically.
8. At the end, review all validation messages and select **Save JSON and CSV files to WashU Box**. Confirm that the displayed saved path is inside the intended Box folder.

## Data outputs

The **Save JSON and CSV files to WashU Box** button creates a separate timestamped directory for each save under:

```text
C:\Users\fasci\Box\HIV Cure Research Preferences Study\REALISE_R01_Funded\Expert_Elicitation\Interview_files
```

For example, session `EXP-001` saved at 14:35:20 UTC is written to a folder named `EXP-001_20260917_143520`. Each interview folder contains:

- `session.json`: complete nested session record
- `session.csv`: interview and expert-profile metadata
- `component_review.csv`
- `products.csv`
- `conditions.csv`
- `outcome_definitions.csv`
- `probability_estimates.csv`
- `remission_duration_estimates.csv`
- `rebound_and_disengagement.csv`
- `monitoring_domains.csv`
- `monitoring_schedule.csv`
- `closing.csv`
- `validation_report.txt`

While a coded session is active, the application also updates `data/autosave/<session_code>_autosave.json` approximately every 30 seconds. Version 0.3.0 does not yet restore an autosave through the interface; the JSON preserves the record for recovery or programmatic restoration.

If the app is moved to another computer or the Box synchronization location changes, set the output folder before launching the app:

```r
Sys.setenv(
  REALISE_INTERVIEW_DIR = "D:/replacement/path/to/Interview_files"
)
```

The environment setting overrides the default path without requiring changes to the application code. The app will not silently fall back to another final-save location if the configured Box parent folder is unavailable. The browser download buttons remain available as a manual fallback.

The **Download CSV and JSON bundle** button produces the same files in a ZIP archive.

## Data protection

- Store the project on an institution-approved, encrypted computer or drive.
- Use coded expert identifiers and keep any re-identification key outside this application.
- Do not enter proprietary, confidential, trade-secret, or unauthorized information.
- The application does not record audio. Manage consent and audio recording through the approved interview platform and study procedures.
- If deployed to a server later, complete institutional security, access-control, retention, and backup review before collecting data.

## Instrument decisions represented in Version 0.3.0

- The first three products are selected for detailed assessment by default, but the facilitator may change the selection. The application enforces a maximum of three.
- Condition judgments use an open response first and structured prompts second.
- The operational outcome section includes an explicit assessment point because the probability question refers to an assessment point; investigators should confirm the common or product-specific time-point rule during the pilot.
- Section 5 displays the applicable assessment point and operational outcome definition entered in Section 4 as a read-only product-specific summary; revisions remain centralized in Section 4.
- Probability judgments use numeric entry rather than sliders to preserve exact values and reduce visual anchoring.
- Monitoring is split into tests, frequency, care setting, and escalation or stopping rules to preserve the information requested in the facilitator instruction.
- Missing scientific judgments remain blank or are marked unable to judge. The application never imputes, estimates, or silently corrects them.

## Items that can be configured later without redesigning the app

- REALISE or Washington University branding
- Direct write-back to REDCap or another approved database
- Hosted multi-user deployment
- A facilitator console on a second screen
- Recovery of a saved JSON session through the interface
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
    helpers.R
    ui_helpers.R
  www/
    app.js
    styles.css
  tests/testthat/
```
