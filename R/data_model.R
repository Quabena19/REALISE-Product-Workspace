collect_custom_components <- function(input, maximum = 3L) {
  components <- vector("list", maximum)
  keep <- logical(maximum)
  for (index in seq_len(maximum)) {
    name <- clean_text(get_input(input, paste0("custom_component_name_", index), ""))[1]
    description <- clean_text(get_input(input, paste0("custom_component_description_", index), ""))[1]
    keep[[index]] <- nzchar(name) || nzchar(description)
    components[[index]] <- list(code = LETTERS[11L + index], component = name,
                                scope = description, source = "expert_added")
  }
  components[keep]
}

collect_component_refinements <- function(input, maximum = 3L) {
  refinements <- vector("list", maximum)
  keep <- logical(maximum)
  for (index in seq_len(maximum)) {
    component <- clean_text(get_input(input, paste0("refinement_component_", index), ""))[1]
    description <- clean_text(get_input(input, paste0("refinement_description_", index), ""))[1]
    keep[[index]] <- nzchar(component) || nzchar(description)
    refinements[[index]] <- list(component = component, recommendation = description)
  }
  refinements[keep]
}

component_catalogue <- function(input) {
  standard <- lapply(seq_len(nrow(COMPONENT_LIBRARY)), function(index) list(
    code = COMPONENT_LIBRARY$code[[index]], component = COMPONENT_LIBRARY$component[[index]],
    scope = COMPONENT_LIBRARY$scope[[index]], source = "standard"
  ))
  c(standard, collect_custom_components(input))
}

assessed_outcomes_for_code <- function(outcome_code) {
  code <- clean_text(outcome_code)[1]
  if (!code %in% c("E", "R")) return(character(0))
  switch(code, E = "eradication", R = "remission")
}

outcome_draft_input_ids <- function(product_id) {
  prefix <- paste0("p", product_id, "_")
  unlist(lapply(c("eradication", "remission"), function(outcome) c(
    paste0(prefix, "initial_", outcome, "_", c("aspirational", "realistic")),
    unlist(lapply(c(1L, 2L, 5L, 10L), function(year) paste0(
      prefix, if (outcome == "remission") "sustained_" else "failure_", outcome, "_", year, "_", c("aspirational", "realistic")
    )), use.names = FALSE)
  )), use.names = FALSE)
}

collect_outcome_assessment <- function(input, product_id, outcome) {
  prefix <- paste0("p", product_id, "_")
  initial <- setNames(lapply(c("aspirational", "realistic"), function(scenario) {
    safe_number(get_input(input, paste0(prefix, "initial_", outcome, "_", scenario), NA_real_))
  }), c("aspirational", "realistic"))
  durability_stem <- if (outcome == "remission") "sustained_" else "failure_"
  durability <- lapply(c(1L, 2L, 5L, 10L), function(year) list(
    followup_years = year,
    aspirational = safe_number(get_input(input, paste0(prefix, durability_stem, outcome, "_", year, "_aspirational"), NA_real_)),
    realistic = safe_number(get_input(input, paste0(prefix, durability_stem, outcome, "_", year, "_realistic"), NA_real_))
  ))
  result <- list(outcome = outcome, initial_success = initial)
  result[[if (outcome == "remission") "conditional_sustained_control" else "conditional_failure"]] <- durability
  if (outcome == "remission") result$durability_measurement <- sustained_control_measurement(initial$realistic)
  result$validation <- validate_outcome_assessment(initial, durability, outcome)
  result
}

collect_product <- function(input, product_id, catalogue = component_catalogue(input)) {
  prefix <- paste0("p", product_id, "_")
  text <- function(field) clean_text(get_input(input, paste0(prefix, field), ""))[1]
  outcome <- clean_text(get_input(input, paste0("product_outcome_", product_id), ""))[1]
  components <- as.character(get_input(input, paste0("product_components_", product_id), character(0)))
  components <- components[components != "K"]
  catalogue_codes <- vapply(catalogue, function(item) item$code, character(1))
  administrations <- lapply(components, function(code) {
    index <- match(code, catalogue_codes)
    list(component_code = code, component_name = if (is.na(index)) code else catalogue[[index]]$component,
         number = text(paste0("administrations_", code)),
         administration_timing = text(paste0("administration_timing_", code)))
  })
  availability <- clean_text(get_input(input, paste0("product_availability_", product_id), ""))[1]
  # Retain inactive conditional answers for editing/recovery, outside active estimate rows.
  numeric_ids <- outcome_draft_input_ids(product_id)
  text_ids <- c(paste0(prefix, "administrations_", LETTERS[1:14]),
                paste0(prefix, "administration_timing_", LETTERS[1:14]),
                paste0(prefix, "viral_load_threshold"))
  input_state <- c(setNames(lapply(numeric_ids, function(id) safe_number(get_input(input, id, NA_real_))), numeric_ids),
                   setNames(lapply(text_ids, function(id) clean_text(get_input(input, id, ""))[1]), text_ids))
  outcomes <- assessed_outcomes_for_code(outcome)
  eligibility_domains <- names(ELIGIBILITY_DOMAIN_LABELS)
  list(
    product_id = product_id,
    component_codes = components, outcome_code = outcome,
    outcome_label = choice_label(outcome, OUTCOME_CHOICES),
    availability_code = availability, availability_label = choice_label(availability, AVAILABILITY_CHOICES),
    # AsIs keeps multiselect responses as arrays even when one option is selected.
    delivery = list(minimum_setting = I(as.character(get_input(input, paste0(prefix, "minimum_setting"), character(0)))),
                    immediate_monitoring = I(as.character(get_input(input, paste0(prefix, "immediate_monitoring"), character(0)))),
                    immediate_monitoring_other = text("immediate_monitoring_other"),
                    long_term_monitoring = I(as.character(get_input(input, paste0(prefix, "long_term_monitoring"), character(0)))),
                    long_term_monitoring_other = text("long_term_monitoring_other")),
    eligibility = setNames(lapply(eligibility_domains, function(domain) text(paste0("eligibility_", domain))), eligibility_domains),
    viral_load_threshold = if (outcome == "R") text("viral_load_threshold") else "",
    regimen = list(component_administrations = administrations,
                   inpatient_admissions = text("inpatient_admissions"),
                   outpatient_visits = text("outpatient_visits")),
    outcome_assessments = lapply(outcomes, function(item) collect_outcome_assessment(input, product_id, item)),
    input_state = input_state
  )
}

historical_durability_for_product <- function(data, product_id) {
  if (is.null(data)) return(NULL)
  matches <- which(vapply(data$products %||% list(), function(product) {
    identical(safe_number(product$product_id), as.numeric(product_id))
  }, logical(1)))
  if (!length(matches)) return(NULL)
  product <- data$products[[matches[[1]]]]
  schema <- clean_text(data$metadata$schema_version)[1]
  if (schema %in% c("2.0.0", "2.1.0", "2.2.0")) {
    assessments <- Filter(function(assessment) identical(assessment$outcome, "remission"), product$outcome_assessments %||% list())
    if (length(assessments)) return(list(source_schema_version = schema, session_code = data$metadata$session_code,
      outcome_assessments = assessments,
      time_origin = data$metadata$durability_time_origin %||% "initial_outcome_confirmation",
      time_origin_status = data$metadata$durability_time_origin_status %||% "provisional"))
  }
  product$historical_durability
}

assemble_session_data <- function(input, n_products, started_at, config = APP_CONFIG, legacy_session = NULL) {
  n_products <- max(config$minimum_product_target, min(as.integer(n_products), config$maximum_product_count))
  catalogue <- component_catalogue(input)
  result <- list(
    metadata = list(schema_version = config$schema_version, app_version = config$app_version,
                    instrument_revision = config$instrument_revision %||% "New approach",
                    session_code = clean_text(get_input(input, "session_code", ""))[1],
                    interview_date = as.character(get_input(input, "interview_date", Sys.Date()))[1],
                    facilitator_initials = clean_text(get_input(input, "facilitator_initials", ""))[1],
                    session_started_at_utc = started_at, last_updated_at_utc = format_utc(), product_count = n_products,
                    durability_time_origin = "initial_outcome_confirmation", durability_time_origin_status = "provisional"),
    opening = list(financial_interests = clean_text(get_input(input, "financial_interests", ""))[1],
                   financial_interests_details = clean_text(get_input(input, "financial_interests_details", ""))[1]),
    expert_profile = list(
      expertise_areas = as.character(get_input(input, "expertise_applies", character(0))),
      primary_expertise_areas = as.character(get_input(input, "expertise_primary", character(0))),
      other_expertise = clean_text(get_input(input, "expertise_other", ""))[1],
      years_cure_related_experience = safe_number(get_input(input, "years_experience", NA_real_)),
      countries_or_regions = clean_text(get_input(input, "regions_worked", ""))[1]
    ),
    component_review = list(missing_components_response = clean_text(get_input(input, "missing_components", ""))[1],
                            expert_added_components = collect_custom_components(input),
                            component_refinements = collect_component_refinements(input)),
    component_catalogue = catalogue,
    products = lapply(seq_len(n_products), function(id) collect_product(input, id, catalogue)),
    closing = list(most_uncertain_or_changeable_judgments = clean_text(get_input(input, "closing_uncertain", ""))[1],
                   missing_characteristics_or_model_inputs = clean_text(get_input(input, "closing_missing", ""))[1],
                   additional_comments_or_revisions = clean_text(get_input(input, "closing_other", ""))[1])
  )
  if (!is.null(legacy_session)) {
    result$legacy_session <- legacy_session
    if (identical(clean_text(legacy_session$metadata$session_code)[1], result$metadata$session_code)) {
      for (index in seq_along(result$products)) {
        historical <- historical_durability_for_product(legacy_session, result$products[[index]]$product_id)
        if (!is.null(historical)) result$products[[index]]$historical_durability <- historical
      }
    }
  }
  result
}

validate_session_data <- function(data, config = APP_CONFIG) {
  if (exists("as_revised_session_data", mode = "function") && requires_session_archive(data)) data <- as_revised_session_data(data, config)
  errors <- character(0)
  warnings <- character(0)
  if (!nonempty(data$metadata$session_code)) errors <- c(errors, "Enter a coded session identifier before saving or exporting.")
  profile <- data$expert_profile
  applies <- profile$expertise_areas
  if (!length(applies)) warnings <- c(warnings, "No area of expertise has been selected.")
  if (!length(profile$primary_expertise_areas)) warnings <- c(warnings, "No primary area of expertise has been selected.")
  if (length(setdiff(profile$primary_expertise_areas, applies))) errors <- c(errors, "Every primary expertise area must also be selected under areas that apply.")
  experience <- safe_number(profile$years_cure_related_experience)
  if (!is.na(experience) && (!is.finite(experience) || experience < 0)) errors <- c(errors, "Years of experience cannot be negative or non-finite.")
  if ("other" %in% applies && !nonempty(profile$other_expertise)) warnings <- c(warnings, "Specify the other relevant expertise.")
  response <- data$component_review$missing_components_response
  if (!response %in% c("yes", "no", "not_sure", "do_not_know")) warnings <- c(warnings, "The missing-components question has not been answered.")
  if (identical(response, "yes") && !length(data$component_review$expert_added_components)) warnings <- c(warnings, "Describe the missing component(s) in Q5.")
  for (item in data$component_review$expert_added_components) if (!nonempty(item$component)) warnings <- c(warnings, paste0("Added component ", item$code, ": name is missing."))
  if (!clean_text(data$opening$financial_interests)[1] %in% c("has", "no")) warnings <- c(warnings, "The financial and/or non-financial interests declaration has not been recorded.")
  if (!is.null(data$opening) && identical(data$opening$financial_interests, "has") && !nonempty(data$opening$financial_interests_details)) warnings <- c(warnings, "Describe the declared financial and/or non-financial interests.")
  count <- length(data$products)
  if (count < config$minimum_product_target) errors <- c(errors, paste0("At least ", config$minimum_product_target, " products must remain available."))
  if (count > config$maximum_product_count) errors <- c(errors, paste0("No more than ", config$maximum_product_count, " products may be created."))
  ids <- vapply(data$products, function(item) as.character(item$product_id), character(1))
  if (anyDuplicated(ids)) errors <- c(errors, "Product identifiers must be unique.")
  catalogue_codes <- vapply(data$component_catalogue %||% list(), function(item) item$code, character(1))
  for (product in data$products) {
    prefix <- paste0("Product ", product$product_id, ": ")
    if (!length(product$component_codes)) errors <- c(errors, paste0(prefix, "select at least one component."))
    if (anyDuplicated(product$component_codes)) errors <- c(errors, paste0(prefix, "a component has been selected more than once."))
    if (length(setdiff(product$component_codes, catalogue_codes))) errors <- c(errors, paste0(prefix, "a selected component is not present in the reviewed catalogue."))
    if (!product$outcome_code %in% unname(OUTCOME_CHOICES)) warnings <- c(warnings, paste0(prefix, "intended outcome is missing."))
    if (identical(product$outcome_code, "U")) warnings <- c(warnings, paste0(prefix, "intended outcome is recorded as unable to judge / uncertain."))
    if (!product$availability_code %in% unname(AVAILABILITY_CHOICES)) warnings <- c(warnings, paste0(prefix, "clinical availability judgment is missing."))
    outcomes <- assessed_outcomes_for_code(product$outcome_code)
    delivery <- product$delivery
    minimum_settings <- as.character(delivery$minimum_setting)
    if (!length(minimum_settings)) warnings <- c(warnings, paste0(prefix, "minimum setting is missing."))
    if (length(setdiff(minimum_settings, unname(MINIMUM_SETTING_CHOICES)))) errors <- c(errors, paste0(prefix, "minimum setting response is not a revised survey option."))
    if (anyDuplicated(minimum_settings)) errors <- c(errors, paste0(prefix, "a minimum delivery setting has been selected more than once."))
    delivery_choices <- list(immediate_monitoring = IMMEDIATE_MONITORING_CHOICES,
                             long_term_monitoring = LONG_TERM_MONITORING_CHOICES)
    for (field in c("immediate_monitoring", "long_term_monitoring")) {
      selected <- as.character(unlist(delivery[[field]], use.names = FALSE))
      if (!length(selected) || !any(nzchar(clean_text(selected)))) warnings <- c(warnings, paste0(prefix, gsub("_", " ", field), " is missing."))
      else if (length(setdiff(selected, unname(delivery_choices[[field]])))) errors <- c(errors, paste0(prefix, gsub("_", " ", field), " response is not a revised survey option."))
      if (anyDuplicated(selected)) errors <- c(errors, paste0(prefix, "a ", gsub("_", " ", field), " option has been selected more than once."))
      if ("other" %in% selected && !nonempty(delivery[[paste0(field, "_other")]])) warnings <- c(warnings, paste0(prefix, "specify the other ", gsub("_", " ", field), "."))
    }
    for (domain in names(ELIGIBILITY_DOMAIN_LABELS)) {
      if (!nonempty(product$eligibility[[domain]])) warnings <- c(warnings, paste0(prefix, ELIGIBILITY_DOMAIN_LABELS[[domain]], " is unanswered."))
    }
    regimen <- product$regimen
    counts <- c(lapply(regimen$component_administrations, function(item) list(label = paste0("administrations for ", item$component_code), value = item$number)),
                lapply(c("inpatient_admissions", "outpatient_visits"), function(field) list(label = gsub("_", " ", field), value = regimen[[field]])))
    for (item in counts) {
      if (!nonempty(item$value)) warnings <- c(warnings, paste0(prefix, item$label, " is missing."))
    }
    for (outcome in outcomes) {
      matches <- which(vapply(product$outcome_assessments, function(item) identical(item$outcome, outcome), logical(1)))
      assessment <- if (length(matches)) product$outcome_assessments[[matches[[1]]]] else list()
      validation <- validate_outcome_assessment(assessment$initial_success %||% list(), assessment_durability(assessment), outcome)
      if (length(validation$errors)) errors <- c(errors, paste0(prefix, outcome, ": ", validation$errors))
      if (length(validation$warnings)) warnings <- c(warnings, paste0(prefix, outcome, ": ", validation$warnings))
    }
  }
  errors <- unique(errors)
  warnings <- unique(warnings)
  list(status = if (length(errors)) "errors" else if (length(warnings)) "warnings" else "ready",
       errors = errors, warnings = warnings, error_count = length(errors), warning_count = length(warnings))
}

session_to_tables <- function(data) {
  source_schema <- clean_text(data$metadata$schema_version)[1]
  historical_source <- source_schema %in% c("2.0.0", "2.1.0", "2.2.0")
  if (exists("as_revised_session_data", mode = "function") && requires_session_archive(data)) data <- as_revised_session_data(data)
  session_code <- data$metadata$session_code
  profile <- data$expert_profile
  session_table <- data.frame(
    schema_version = data$metadata$schema_version, app_version = data$metadata$app_version,
    instrument_revision = data$metadata$instrument_revision %||% "New approach",
    session_code = session_code, interview_date = data$metadata$interview_date,
    facilitator_initials = data$metadata$facilitator_initials,
    session_started_at_utc = data$metadata$session_started_at_utc,
    last_updated_at_utc = data$metadata$last_updated_at_utc,
    durability_time_origin = data$metadata$durability_time_origin %||% "initial_outcome_confirmation",
    durability_time_origin_status = data$metadata$durability_time_origin_status %||% "provisional",
    product_count = length(data$products),
    financial_interests = data$opening$financial_interests,
    financial_interests_details = data$opening$financial_interests_details,
    expertise_areas = collapse_values(profile$expertise_areas),
    primary_expertise_areas = collapse_values(profile$primary_expertise_areas),
    other_expertise = profile$other_expertise,
    years_cure_related_experience = safe_number(profile$years_cure_related_experience),
    countries_or_regions = profile$countries_or_regions,
    missing_components_response = data$component_review$missing_components_response,
    stringsAsFactors = FALSE
  )
  expertise_rows <- lapply(profile$expertise_areas, function(code) list(
    session_code = session_code, expertise_code = code, expertise_label = choice_label(code, EXPERTISE_AREAS),
    primary = code %in% profile$primary_expertise_areas,
    other_specification = if (code == "other") profile$other_expertise else ""
  ))
  review_rows <- c(lapply(data$component_review$expert_added_components, function(item) list(
    session_code = session_code, record_type = "expert_added", component_code_or_name = item$code,
    component_label = item$component, description_or_recommendation = item$scope
  )), lapply(data$component_review$component_refinements, function(item) list(
    session_code = session_code, record_type = "refinement", component_code_or_name = item$component,
    component_label = item$component, description_or_recommendation = item$recommendation
  )))
  catalogue <- data$component_catalogue
  catalogue_rows <- lapply(catalogue, function(item) list(
    session_code = session_code, component_code = item$code,
    component_name = item$component, scope = item$scope, source = item$source
  ))
  catalogue_codes <- vapply(catalogue, function(item) item$code, character(1))
  product_rows <- component_rows <- definition_rows <- delivery_rows <- delivery_setting_rows <- eligibility_rows <- list()
  regimen_rows <- administration_rows <- initial_rows <- durability_rows <- list()
  for (product in data$products) {
    key <- list(session_code = session_code, product_id = product$product_id)
    product_rows[[length(product_rows) + 1L]] <- list(
      session_code = session_code, product_id = product$product_id,
      component_codes = collapse_values(product$component_codes), outcome_code = product$outcome_code,
      outcome_label = choice_label(product$outcome_code, OUTCOME_CHOICES),
      availability_code = product$availability_code, availability_label = product$availability_label
    )
    for (code in product$component_codes) {
      index <- match(code, catalogue_codes)
      component_rows[[length(component_rows) + 1L]] <- c(key, list(
        component_code = code, component_name = if (is.na(index)) code else catalogue[[index]]$component
      ))
    }
    definition_rows[[length(definition_rows) + 1L]] <- c(key, list(
      viral_load_threshold = clean_text(product$viral_load_threshold)[1]
    ))
    delivery <- product$delivery
    minimum_settings <- as.character(unlist(delivery$minimum_setting, use.names = FALSE))
    minimum_setting_labels <- vapply(minimum_settings, choice_label, character(1), choices = MINIMUM_SETTING_CHOICES)
    for (index in seq_along(minimum_settings)) {
      delivery_setting_rows[[length(delivery_setting_rows) + 1L]] <- c(key, list(
        setting_code = minimum_settings[[index]], setting_label = minimum_setting_labels[[index]]
      ))
    }
    delivery$minimum_setting <- collapse_values(minimum_settings)
    monitoring_labels <- list()
    for (field in c("immediate_monitoring", "long_term_monitoring")) {
      choices <- if (field == "immediate_monitoring") IMMEDIATE_MONITORING_CHOICES else LONG_TERM_MONITORING_CHOICES
      selected <- as.character(unlist(delivery[[field]], use.names = FALSE))
      monitoring_labels[[paste0(field, "_label")]] <- collapse_values(vapply(selected, choice_label, character(1), choices = choices))
      delivery[[field]] <- collapse_values(selected)
    }
    delivery_rows[[length(delivery_rows) + 1L]] <- c(key, delivery, list(
      minimum_setting_label = collapse_values(minimum_setting_labels)
    ), monitoring_labels)
    for (domain in names(ELIGIBILITY_DOMAIN_LABELS)) eligibility_rows[[length(eligibility_rows) + 1L]] <- c(key, list(
      domain_code = domain, domain_label = ELIGIBILITY_DOMAIN_LABELS[[domain]],
      response_text = clean_text(product$eligibility[[domain]])[1],
      response_status = eligibility_response_status(product$eligibility[[domain]])
    ))
    regimen_rows[[length(regimen_rows) + 1L]] <- c(key, product$regimen[c(
      "inpatient_admissions", "outpatient_visits"
    )])
    for (item in product$regimen$component_administrations) administration_rows[[length(administration_rows) + 1L]] <- c(key, item)
    active_outcomes <- assessed_outcomes_for_code(product$outcome_code)
    for (assessment in product$outcome_assessments) {
      if (!assessment$outcome %in% active_outcomes) next
      initial_validation <- validate_initial_success(assessment$initial_success)
      initial_rows[[length(initial_rows) + 1L]] <- c(key, list(
        outcome = assessment$outcome, denominator = 100L, denominator_population = "treated_recipients",
        aspirational = safe_number(assessment$initial_success$aspirational), realistic = safe_number(assessment$initial_success$realistic),
        validation_status = initial_validation$status, validation_message = initial_validation$message
      ))
      durability <- assessment_durability(assessment)
      sustained <- identical(assessment$outcome, "remission")
      if (sustained && historical_source) next
      measurement <- if (sustained) sustained_control_measurement(assessment$initial_success$realistic) else list(
        denominator = 100L, denominator_status = "valid", denominator_population = "initial_responders",
        unit = "number_of_individuals", measurement_definition = "cumulative_failure_of_intended_cure_outcome",
        time_origin = data$metadata$durability_time_origin %||% "initial_outcome_confirmation")
      durability_validation <- if (sustained) validate_sustained_control(durability, measurement$denominator) else validate_conditional_failure(durability)
      for (row in durability) durability_rows[[length(durability_rows) + 1L]] <- c(key, list(
        outcome = assessment$outcome, followup_years = row$followup_years,
        estimate_type = if (sustained) "conditional_sustained_viral_control_percentage" else "cumulative_failure",
        denominator = measurement$denominator, denominator_population = measurement$denominator_population,
        time_origin = measurement$time_origin,
        time_origin_status = if (sustained) "specified" else data$metadata$durability_time_origin_status %||% "provisional",
        unit = measurement$unit, measurement_definition = measurement$measurement_definition,
        denominator_status = measurement$denominator_status,
        source_schema_version = if (sustained) APP_CONFIG$schema_version else source_schema,
        is_historical = FALSE,
        aspirational = safe_number(row$aspirational), realistic = safe_number(row$realistic),
        validation_status = durability_validation$status, validation_message = durability_validation$message
      ))
    }
    historical <- product$historical_durability
    for (assessment in historical$outcome_assessments %||% list()) {
      for (field in intersect(c("conditional_failure", "conditional_sustained_control"), names(assessment))) {
        failure <- identical(field, "conditional_failure")
        validation <- if (failure) assessment$validation$failure else assessment$validation$sustained_control
        for (row in assessment[[field]]) durability_rows[[length(durability_rows) + 1L]] <- c(key, list(
          outcome = assessment$outcome, followup_years = row$followup_years,
          estimate_type = if (failure) "cumulative_failure" else "sustained_viral_control_count",
          denominator = 100L, denominator_population = "initial_responders",
          time_origin = historical$time_origin %||% "initial_outcome_confirmation",
          time_origin_status = historical$time_origin_status %||% "provisional",
          unit = "number_of_individuals",
          measurement_definition = if (failure) "cumulative_failure_of_intended_cure_outcome" else "sustained_art_free_viral_control_count",
          denominator_status = "valid", source_schema_version = historical$source_schema_version,
          is_historical = TRUE,
          aspirational = safe_number(row$aspirational), realistic = safe_number(row$realistic),
          validation_status = validation$status %||% "not_evaluated",
          validation_message = validation$message %||% "Original historical measurements retained without reinterpretation."
        ))
      }
    }
  }
  key_columns <- c("session_code", "product_id")
  list(
    session = session_table,
    expertise_areas = bind_rows_base(expertise_rows, c("session_code", "expertise_code", "expertise_label", "primary", "other_specification")),
    component_review = bind_rows_base(review_rows, c("session_code", "record_type", "component_code_or_name", "component_label", "description_or_recommendation")),
    component_catalogue = bind_rows_base(catalogue_rows, c("session_code", "component_code", "component_name", "scope", "source")),
    products = bind_rows_base(product_rows, c("session_code", "product_id", "component_codes", "outcome_code",
      "outcome_label", "availability_code", "availability_label")),
    product_components = bind_rows_base(component_rows, c(key_columns, "component_code", "component_name")),
    outcome_definitions = bind_rows_base(definition_rows, c(key_columns, "viral_load_threshold")),
    delivery_requirements = bind_rows_base(delivery_rows, c(key_columns, "minimum_setting", "minimum_setting_label",
      "immediate_monitoring", "immediate_monitoring_label", "immediate_monitoring_other",
      "long_term_monitoring", "long_term_monitoring_label", "long_term_monitoring_other")),
    delivery_settings = bind_rows_base(delivery_setting_rows, c(key_columns, "setting_code", "setting_label")),
    biological_eligibility = bind_rows_base(eligibility_rows, c(key_columns, "domain_code", "domain_label", "response_text", "response_status")),
    regimen = bind_rows_base(regimen_rows, c(key_columns, "inpatient_admissions", "outpatient_visits")),
    component_administrations = bind_rows_base(administration_rows, c(key_columns, "component_code", "component_name", "number", "administration_timing")),
    initial_success_estimates = bind_rows_base(initial_rows, c(key_columns, "outcome", "denominator", "denominator_population", "aspirational", "realistic", "validation_status", "validation_message")),
    durability_estimates = bind_rows_base(durability_rows, c(key_columns, "outcome", "followup_years", "estimate_type", "denominator", "denominator_population", "time_origin", "time_origin_status", "aspirational", "realistic", "validation_status", "validation_message", "unit", "measurement_definition", "denominator_status", "source_schema_version", "is_historical")),
    closing = data.frame(session_code = session_code, data$closing, stringsAsFactors = FALSE)
  )
}
