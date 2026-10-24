project_root <- Sys.getenv("REALISE_PROJECT_ROOT", unset = "")
if (!nzchar(project_root)) {
  stop("REALISE_PROJECT_ROOT is not set. Run tests through tests/testthat.R.", call. = FALSE)
}

# Windows does not recognize the Unix C.UTF-8 locale inherited by some shells.
# Keep Unicode questionnaire wording intact during application/render assertions.
if (.Platform$OS.type == "windows") {
  Sys.setlocale("LC_CTYPE", "English_United States.utf8")
}

for (source_file in c("config.R", "R/constants.R", "R/helpers.R", "R/data_model.R",
                      "R/export_helpers.R", "R/excel_export_helpers.R", "R/consolidated_export_helpers.R", "R/recovery_helpers.R")) {
  source(file.path(project_root, source_file), local = FALSE)
}

make_legacy_mock_input <- function() {
  dget(file.path(project_root, "tests", "fixtures", "legacy-session.R"))$input_values
}

legacy_session_fixture <- function() {
  dget(file.path(project_root, "tests", "fixtures", "legacy-session.R"))$session
}

previous_revised_session_fixture <- function() {
  dget(file.path(project_root, "tests", "fixtures", "schema-1.4-session.R"))$session
}

previous_scenario_session_fixture <- function() {
  dget(file.path(project_root, "tests", "fixtures", "schema-2.0-session.R"))$session
}

previous_sustained_count_session_fixture <- function() {
  # Reconstruct the historical 2.2 count contract from the immutable 2.0 source.
  # This fixture represents past stored counts; current recovery never inverts them.
  data <- previous_scenario_session_fixture()
  data$metadata$schema_version <- "2.2.0"
  for (id in seq_along(data$products)) {
    product <- data$products[[id]]
    product$estimate_both <- NULL
    product$remission_duration_category <- NULL
    product$regimen$duration_value <- NULL
    product$regimen$duration_unit <- NULL
    product$regimen$inpatient_days <- NULL
    product$input_state[[paste0("p", id, "_remission_duration_category")]] <- NULL
    assessments <- product$outcome_assessments
    product$outcome_assessments <- assessments[vapply(assessments, function(item) item$outcome %in%
      assessed_outcomes_for_code(product$outcome_code), logical(1))]
    for (index in seq_along(product$outcome_assessments)) {
      assessment <- product$outcome_assessments[[index]]
      if (identical(assessment$outcome, "remission")) {
        assessment$conditional_sustained_control <- lapply(assessment$conditional_failure, function(row) {
          row$aspirational <- 100 - safe_number(row$aspirational)
          row$realistic <- 100 - safe_number(row$realistic)
          row
        })
        assessment$conditional_failure <- NULL
        assessment$validation <- list(status = "valid", message = "Historical sustained-control count assessment.")
      }
      product$outcome_assessments[[index]] <- assessment
    }
    for (name in grep("_failure_remission_", names(product$input_state), value = TRUE)) {
      product$input_state[[sub("_failure_remission_", "_sustained_remission_", name, fixed = TRUE)]] <- 100 - safe_number(product$input_state[[name]])
      product$input_state[[name]] <- NULL
    }
    data$products[[id]] <- product
  }
  data
}

previous_percentage_session_fixture <- function() {
  # Reconstruct schema 2.3's original scenario/percentage contract without using
  # current collection helpers or modifying the immutable historical fixtures.
  data <- previous_sustained_count_session_fixture()
  data$metadata$schema_version <- "2.3.0"
  data$metadata$instrument_revision <- "Conditional sustained-control percentages and consolidated interview export (2026-10-13)"
  for (index in seq_along(data$products)) {
    product <- data$products[[index]]
    for (assessment_index in seq_along(product$outcome_assessments)) {
      item <- product$outcome_assessments[[assessment_index]]
      if (identical(item$outcome, "remission")) item$durability_measurement <- list(
        denominator = item$initial_success$realistic, denominator_status = "valid",
        denominator_population = "initial_responders_under_realistic_initial_success", unit = "percentage",
        time_origin = "initial_confirmation_of_viral_control", measurement_definition = "conditional_sustained_art_free_viral_control")
      product$outcome_assessments[[assessment_index]] <- item
    }
    data$products[[index]] <- product
  }
  data
}

make_mock_input <- function(n_products = 3L) {
  input <- list(
    session_code = "EXP-TEST-001",
    interview_date = as.Date("2026-10-04"),
    facilitator_initials = "IK",
    financial_interests = "has",
    financial_interests_details = "Declared consultancy relevant to a candidate component",
    expertise_applies = c(unname(EXPERTISE_AREAS[1:2]), "other"),
    expertise_primary = unname(EXPERTISE_AREAS[1:2]),
    expertise_other = "Other relevant expertise specification",
    years_experience = 12,
    regions_worked = "Sub-Saharan Africa; North America",
    missing_components = "yes",
    custom_component_name_1 = "Expert-added component",
    custom_component_description_1 = "Brief scientific description supplied by the expert",
    refinement_component_1 = "A",
    refinement_description_1 = "Expert-proposed refinement preserved separately",
    closing_uncertain = "The delivery judgment may change with new evidence.\nThe efficacy judgment is uncertain.",
    closing_missing = "An important assumption supplied by the expert.",
    closing_other = "Independent product assessments were verified before closing."
  )

  for (product_id in seq_len(n_products)) {
    prefix <- paste0("p", product_id, "_")
    components <- switch(as.character(product_id),
      `1` = c("A", "F"), `2` = c("G", "L"), `3` = c("F", "J"),
      `4` = c("B", "C"), `5` = c("D", "E", "H", "I"), "A"
    )
    input[[paste0("product_components_", product_id)]] <- components
    input[[paste0("product_outcome_", product_id)]] <- if (product_id == 2L) "E" else "R"
    input[[paste0("product_availability_", product_id)]] <- "11-20"
    input[[paste0(prefix, "viral_load_threshold")]] <- paste("Below", product_id * 50, "copies/mL; product", product_id)
    input[[paste0(prefix, "minimum_setting")]] <- unname(MINIMUM_SETTING_CHOICES[
      if (product_id == 1L) c(1L, 2L) else 2L
    ])
    input[[paste0(prefix, "immediate_monitoring")]] <- if (product_id == 1L) c("overnight", "other") else "other"
    input[[paste0(prefix, "immediate_monitoring_other")]] <- paste("Immediate observation for product", product_id)
    input[[paste0(prefix, "long_term_monitoring")]] <- if (product_id == 1L) c("enhanced", "other") else "other"
    input[[paste0(prefix, "long_term_monitoring_other")]] <- paste("Long-term follow-up for product", product_id)
    input[[paste0(prefix, "eligibility_age")]] <- if (product_id == 1L) c("adult_18_65", "over_65") else "adult_18_65"
    input[[paste0(prefix, "eligibility_viral_suppression")]] <- if (product_id == 1L) c("suppressed", "unsuppressed") else "suppressed"
    input[[paste0(prefix, "eligibility_pregnancy")]] <- "no"
    input[[paste0(prefix, "eligibility_other")]] <- paste("Other eligibility for product", product_id)
    input[[paste0(prefix, "inpatient_admissions")]] <- paste(product_id, "planned; another if clinically required")
    input[[paste0(prefix, "outpatient_visits")]] <- paste(product_id * 4, "plus visits as needed")
    for (question in names(SCENARIO_RESPONSE_QUESTIONS)) for (scenario in SCENARIO_RESPONSE_KEYS) {
      input[[paste0(prefix, question, "_", scenario)]] <- list(type = "numeric",
        value = product_id + match(scenario, SCENARIO_RESPONSE_KEYS) - 1L, category = NULL)
    }
    for (component_code in components) {
      input[[paste0(prefix, "administrations_", component_code)]] <- paste(product_id * 10 + match(component_code, components), "cycles")
      input[[paste0(prefix, "administration_timing_", component_code)]] <- paste("Every", product_id + match(component_code, components), "weeks for 6 weeks")
    }
    for (outcome in c("eradication", "remission")) {
      input[[paste0(prefix, "initial_", outcome, "_p20")]] <- 20 + product_id * 5
      input[[paste0(prefix, "initial_", outcome, "_p50")]] <- 35 + product_id * 5
      input[[paste0(prefix, "initial_", outcome, "_p80")]] <- 75 + product_id * 5
      for (year in DURABILITY_YEARS) {
        failure <- product_id * 5 + (match(year, DURABILITY_YEARS) - 1L) * 5
        measure <- if (outcome == "remission") "sustained_" else "failure_"
        for (percentile in ESTIMATE_PERCENTILES) {
          offset <- match(percentile, ESTIMATE_PERCENTILES) - 1L
          input[[paste0(prefix, measure, outcome, "_", year, "_", percentile)]] <-
            if (outcome == "remission") 80 - failure + offset * 10 else failure + offset * 5
        }
      }
    }
  }
  input
}

make_session <- function(n_products = 3L, input = make_mock_input(n_products)) {
  assemble_session_data(input, n_products, "2026-10-04T12:00:00Z", APP_CONFIG)
}

load_test_app <- function() {
  previous_directory <- getwd()
  setwd(project_root)
  on.exit(setwd(previous_directory), add = TRUE)
  environment <- new.env(parent = globalenv())
  result <- source(file.path(project_root, "app.R"), local = environment)
  list(environment = environment, app = result$value)
}

excel_test_json_source <- function(data) {
  jsonlite::fromJSON(jsonlite::toJSON(data, auto_unbox = TRUE, pretty = FALSE,
    na = "null", null = "null", digits = NA), simplifyVector = FALSE)
}

with_temporary_directory <- function(code) {
  directory <- tempfile(pattern = "realise_validation_")
  dir.create(directory)
  on.exit(unlink(directory, recursive = TRUE, force = TRUE), add = TRUE)
  code(directory)
}
