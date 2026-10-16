# The consolidated companion maps the supplied source record, without recovery,
# inversion, rescaling, or current-schema normalization of historical responses.
session_consolidated_filename <- function(data) {
  paste0("REALISE_Interview_", safe_file_stem(data$metadata$session_code), "_Consolidated.csv")
}

consolidated_response_value <- function(value) {
  if (is.null(value) || !length(value) || (length(value) == 1L && is.na(value))) return(NA_character_)
  if (is.numeric(value) && length(value) == 1L && is.finite(value))
    return(as.character(jsonlite::toJSON(value, auto_unbox = TRUE, digits = NA)))
  if (is.list(value) || length(value) > 1L)
    return(as.character(jsonlite::toJSON(value, auto_unbox = TRUE, na = "null", null = "null", digits = NA)))
  as.character(value)
}

session_to_consolidated_rows <- function(data) {
  # Reuse the direct-source guards; this does not invoke workbook serialization.
  interview_workbook_sections(data)
  columns <- c("session_code", "section", "product_id", "subsection", "question_or_field_id", "response_value",
    "followup_years", "scenario", "response_unit", "denominator", "denominator_population", "denominator_status",
    "response_status", "measurement_definition", "time_origin", "outcome", "component_code", "response_index",
    "record_type", "source_schema_version")
  schema <- data$metadata$schema_version %||% NA_character_
  session_code <- data$metadata$session_code %||% NA_character_
  rows <- list()
  add <- function(section, subsection, field, value, product_id = NA, followup_years = NA, scenario = NA,
                  unit = NA, denominator = NA, population = NA, denominator_status = NA, status = NULL,
                  definition = NA, time_origin = NA, outcome = NA, component = NA, index = 1L,
                  record_type = "response", source_schema = schema) {
    if (is.null(status)) status <- if (is_unanswered_estimate(value)) "unanswered" else
      if (is.character(value) && identical(value, "Not applicable")) "not_applicable" else "recorded"
    rows[[length(rows) + 1L]] <<- list(session_code = consolidated_response_value(session_code),
      section = as.character(section), product_id = consolidated_response_value(product_id), subsection = as.character(subsection),
      question_or_field_id = as.character(field), response_value = consolidated_response_value(value),
      followup_years = consolidated_response_value(followup_years), scenario = consolidated_response_value(scenario),
      response_unit = consolidated_response_value(unit), denominator = consolidated_response_value(denominator),
      denominator_population = consolidated_response_value(population), denominator_status = consolidated_response_value(denominator_status),
      response_status = as.character(status), measurement_definition = consolidated_response_value(definition),
      time_origin = consolidated_response_value(time_origin), outcome = consolidated_response_value(outcome),
      component_code = consolidated_response_value(component), response_index = as.integer(index),
      record_type = record_type, source_schema_version = consolidated_response_value(source_schema))
  }
  add_values <- function(section, subsection, field, value, product_id = NA, unit = NA,
                         component = NA, index = NULL, record_type = "response", source_schema = schema) {
    values <- if (is.null(value) || !length(value)) list(NULL) else if (is.list(value)) value else as.list(value)
    for (position in seq_along(values)) add(section, subsection, field, values[[position]], product_id,
      unit = unit, component = component, index = index %||% position, record_type = record_type, source_schema = source_schema)
  }
  for (field in names(data$metadata %||% list())) add_values("0", "Interview session", paste0("metadata.", field),
    data$metadata[[field]], record_type = "metadata")
  for (field in names(data$opening %||% list())) add_values("0", "Interview setup", paste0("opening.", field), data$opening[[field]])
  for (field in names(data$expert_profile %||% list())) add_values("1", "Expert profile", paste0("expert_profile.", field),
    data$expert_profile[[field]], unit = if (field == "years_cure_related_experience") "years" else NA)
  for (index in seq_along(data$component_catalogue %||% list())) {
    item <- data$component_catalogue[[index]]
    for (field in names(item)) add_values("2", "Component catalogue", paste0("component_catalogue.", field), item[[field]],
      component = item$code, index = index, record_type = "catalogue")
  }
  review <- data$component_review %||% list()
  add_values("2", "Q4", "missing_components_response", review$missing_components_response)
  for (index in seq_along(review$expert_added_components %||% list())) {
    item <- review$expert_added_components[[index]]
    for (field in names(item)) add_values("2", "Q5", paste0("expert_added_components.", field), item[[field]],
      component = item$code, index = index)
  }
  for (index in seq_along(review$component_refinements %||% list())) {
    item <- review$component_refinements[[index]]
    for (field in names(item)) add_values("2", "Q6", paste0("component_refinements.", field), item[[field]],
      component = item$component, index = index)
  }
  estimate_status <- function(value, recorded_validation = list()) {
    if (is_unanswered_estimate(value)) return("unanswered")
    number <- safe_number(value)
    if (!is.finite(number) || number < 0 || number > 100) return("invalid")
    if (identical(recorded_validation$status, "invalid")) "invalid" else
      if (identical(recorded_validation$status, "warnings")) "warnings" else "valid"
  }
  add_assessment <- function(assessment, product_id, index, source_schema, historical = FALSE, time_origin = NULL) {
    type <- if (historical) "historical_response" else "response"
    if (!historical && "initial_success" %in% names(assessment)) for (scenario in c("aspirational", "realistic")) {
      value <- assessment$initial_success[[scenario]]
      add("3", "3.2.2", "initial_success", value, product_id, scenario = scenario, unit = "count",
        denominator = 100, population = "treated_recipients", denominator_status = "valid",
        status = estimate_status(value, assessment$validation$initial %||% list()),
        definition = "initial_outcome_achievement", outcome = assessment$outcome, index = index,
        record_type = type, source_schema = source_schema)
    }
    for (field in intersect(c("conditional_failure", "conditional_sustained_control"), names(assessment))) {
      context <- interview_durability_context(assessment, field, source_schema, time_origin)
      for (row in assessment[[field]] %||% list()) for (scenario in c("aspirational", "realistic")) {
        add("3", "3.2.3", field, row[[scenario]], product_id, followup_years = row$followup_years,
          scenario = scenario, unit = context$unit, denominator = context$denominator,
          population = context$denominator_population, denominator_status = context$denominator_status,
          status = interview_durability_response_status(row[[scenario]], context, assessment),
          definition = context$measurement_definition, time_origin = context$time_origin,
          outcome = assessment$outcome, index = index, record_type = type, source_schema = source_schema)
      }
    }
  }
  for (product in data$products %||% list()) {
    id <- product$product_id
    for (field in intersect(c("product_id", "short_label", "outcome_code", "outcome_label", "availability_code", "availability_label", "prioritized"), names(product)))
      add_values("3", "3.1", field, product[[field]], product_id = id)
    components <- as.list(unlist(product$component_codes, use.names = FALSE))
    if (!length(components)) add("3", "3.1", "component_codes", NULL, id)
    for (index in seq_along(components)) add("3", "3.1", "component_codes", components[[index]], id,
      component = components[[index]], index = index)
    if ("viral_load_threshold" %in% names(product)) add("3", "3.2.1", "viral_load_threshold", product$viral_load_threshold, id,
      unit = "copies/mL", outcome = product$outcome_code)
    for (index in seq_along(product$outcome_assessments %||% list())) add_assessment(product$outcome_assessments[[index]], id, index, schema,
      time_origin = data$metadata$durability_time_origin)
    historical <- product$historical_durability %||% list()
    for (index in seq_along(historical$outcome_assessments %||% list())) add_assessment(historical$outcome_assessments[[index]], id, index,
      historical$source_schema_version, historical = TRUE,
      time_origin = historical$time_origin %||% data$metadata$durability_time_origin)
    if ("remission_duration_category" %in% names(product)) add("3", "3.2", "remission_duration_category",
      product$remission_duration_category, id, record_type = "historical_response")
    eligibility <- product$eligibility %||% list()
    for (field in union(names(ELIGIBILITY_DOMAIN_LABELS), names(eligibility))) add_values("3", "3.4", paste0("eligibility.", field), eligibility[[field]], product_id = id)
    for (field in intersect(c("biological_eligibility", "biological_eligibility_other", "biological_eligibility_notes"), names(product)))
      add_values("3", "3.4", field, product[[field]], product_id = id, record_type = "historical_response")
    delivery <- product$delivery %||% list()
    for (field in names(delivery)) add_values("3", "3.5", paste0("delivery.", field), delivery[[field]], product_id = id)
    for (field in intersect(c("setting_code", "setting_label"), names(product))) add_values("3", "3.5", field, product[[field]], product_id = id)
    regimen <- product$regimen %||% list()
    for (field in setdiff(names(regimen), "component_administrations")) add_values("3", "3.6", paste0("regimen.", field), regimen[[field]], product_id = id,
      record_type = if (field %in% c("duration_value", "duration_unit", "inpatient_days")) "historical_response" else "response")
    for (index in seq_along(regimen$component_administrations %||% list())) {
      item <- regimen$component_administrations[[index]]
      for (field in setdiff(names(item), "component_code")) add_values("3", "3.6", paste0("component_administrations.", field),
        item[[field]], product_id = id, component = item$component_code, index = index)
    }
    deep <- product$deep_dive %||% list()
    for (field in names(deep$outcome_definition %||% list())) add_values("3", "3.2", paste0("legacy_outcome_definition.", field),
      deep$outcome_definition[[field]], product_id = id, record_type = "historical_response")
    for (index in seq_along(deep$probability_estimates %||% list())) {
      item <- deep$probability_estimates[[index]]
      for (percentile in c("p5", "p50", "p95")) add("3", "3.2", "legacy_probability_estimate", item[[paste0(percentile, "_percent")]], id,
        scenario = percentile, unit = "percentage", status = estimate_status(item[[paste0(percentile, "_percent")]], list(status = item$validation_status)),
        definition = "legacy_outcome_probability_percentile", outcome = item$outcome, index = index, record_type = "historical_response")
    }
    for (percentile in names(deep$remission_duration_estimates %||% list())) {
      item <- deep$remission_duration_estimates[[percentile]]
      for (field in names(item)) add("3", "3.2", paste0("legacy_remission_duration.", field), item[[field]], id,
        scenario = percentile, unit = item$unit, definition = "legacy_remission_duration_percentile", record_type = "historical_response")
    }
    for (field in names(deep$conditions %||% list())) add_values("3", "3.4", paste0("legacy_conditions.", field), deep$conditions[[field]],
      product_id = id, record_type = "historical_response")
    for (index in seq_along(deep$monitoring_schedule %||% list())) {
      item <- deep$monitoring_schedule[[index]]
      for (field in names(item)) add_values("3", "3.5", paste0("legacy_monitoring_schedule.", field), item[[field]],
        product_id = id, index = index, record_type = "historical_response")
    }
  }
  closing <- data$closing %||% list()
  for (field in union(c("most_uncertain_or_changeable_judgments", "missing_characteristics_or_model_inputs", "additional_comments_or_revisions"), names(closing)))
    add_values("Closing", "Final questions", field, closing[[field]])
  source <- interview_workbook_record_chunks(data)
  for (index in seq_len(nrow(source))) add("Recorded data", "Original session JSON", "source_json_chunk", source$JSON[[index]],
    unit = "json", status = "preserved", index = source$Chunk[[index]], record_type = "source_record")
  bind_rows_base(rows, columns)
}

write_session_consolidated_csv <- function(data, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(session_to_consolidated_rows(data), file = path, row.names = FALSE, na = "", fileEncoding = "UTF-8")
  invisible(normalizePath(path, winslash = "/", mustWork = TRUE))
}
