# Restore compatible responses without inferring percentiles or categorical
# eligibility from earlier questions. Complete historical records stay exact.
is_legacy_session <- function(data) {
  !clean_text(data$metadata$schema_version)[1] %in% c("2.0.0", "2.1.0", "2.2.0", "2.3.0", "2.4.0", "2.5.0")
}

is_percentile_session <- function(data) {
  is_percentile_schema(data$metadata$schema_version)
}

# Invalid numeric values remain recoverable as drafts. A malformed JSON shape or
# nonnumeric source additionally needs its complete source record preserved.
has_unrestorable_estimate_source <- function(data) {
  malformed <- function(value) {
    !is.null(value) && length(value) > 0L &&
      (length(value) != 1L || !is.numeric(value) || is.list(value))
  }
  for (product in data$products %||% list()) {
    ids <- outcome_draft_input_ids(product$product_id)
    for (id in intersect(names(product$input_state), ids)) {
      if (malformed(product$input_state[[id]])) return(TRUE)
    }
    for (assessment in product$outcome_assessments %||% list()) {
      for (percentile in c("p20", "p50", "p80")) {
        if (malformed(assessment$initial_success[[percentile]])) return(TRUE)
        for (field in c("conditional_failure", "conditional_sustained_control")) {
          for (row in assessment[[field]] %||% list()) if (malformed(row[[percentile]])) return(TRUE)
        }
      }
    }
  }
  FALSE
}

requires_session_archive <- function(data) {
  !identical(clean_text(data$metadata$schema_version)[1], APP_CONFIG$schema_version) ||
    any(vapply(data$products, function(product) isTRUE(product$estimate_both), logical(1))) ||
    length(setdiff(c(restore_vector(data$expert_profile$expertise_areas),
                     restore_vector(data$expert_profile$primary_expertise_areas)), unname(EXPERTISE_AREAS))) > 0L ||
    (is_percentile_session(data) && has_unrestorable_estimate_source(data)) ||
    (is_scenario_response_schema(data$metadata$schema_version) && has_unrestorable_scenario_source(data))
}

has_unrestorable_scenario_source <- function(data) {
  for (product in data$products %||% list()) {
    for (question in names(SCENARIO_RESPONSE_QUESTIONS)) {
      triplet <- product_scenario_responses(product, question)
      # Treatment duration is an additive field; earlier 2.5 saves omit it.
      required <- question != "treatment_duration" &&
        (question != "art_free_control_length" || identical(product$outcome_code, "R"))
      if ((required || !is.null(triplet)) && !is_scenario_triplet(triplet)) return(TRUE)
      if (is.list(triplet)) for (scenario in SCENARIO_RESPONSE_KEYS)
        if (length(validate_scenario_response(triplet[[scenario]], question))) return(TRUE)
      for (scenario in SCENARIO_RESPONSE_KEYS) {
        id <- paste0("p", product$product_id, "_", question, "_", scenario)
        if (length(validate_scenario_response(product$input_state[[id]], question))) return(TRUE)
      }
    }
  }
  FALSE
}

restore_vector <- function(value) {
  if (is.null(value)) character(0) else as.character(unlist(value, use.names = FALSE))
}

restore_numeric_estimate <- function(value) {
  # Do not turn a Boolean, numeric-looking string or array into an observation.
  # Its original representation is retained in the complete source archive.
  if (!is.numeric(value) || length(value) != 1L || is.list(value)) return(NA_real_)
  safe_number(value)
}

session_to_input_values <- function(data) {
  legacy <- is_legacy_session(data)
  percentile_schema <- is_percentile_session(data)
  legacy_component_codes <- clean_text(data$metadata$schema_version)[1] %in% c("1.0.0", "1.1.0")
  profile <- data$expert_profile
  metadata <- data$metadata
  review <- data$component_review
  values <- list(
    session_code = clean_text(metadata$session_code)[1],
    interview_date = clean_text(metadata$interview_date)[1],
    facilitator_initials = clean_text(metadata$facilitator_initials)[1],
    financial_interests = clean_text(data$opening$financial_interests)[1],
    financial_interests_details = clean_text(data$opening$financial_interests_details)[1],
    expertise_applies = intersect(restore_vector(profile$expertise_areas), unname(EXPERTISE_AREAS)),
    expertise_primary = intersect(restore_vector(profile$primary_expertise_areas),
      intersect(restore_vector(profile$expertise_areas), unname(EXPERTISE_AREAS))),
    expertise_other = clean_text(profile$other_expertise)[1],
    years_experience = safe_number(profile$years_cure_related_experience),
    regions_worked = clean_text(profile$countries_or_regions)[1],
    missing_components = clean_text(review$missing_components_response)[1],
    closing_uncertain = clean_text(data$closing$most_uncertain_or_changeable_judgments)[1],
    closing_missing = clean_text(data$closing$missing_characteristics_or_model_inputs)[1],
    closing_other = clean_text(data$closing$additional_comments_or_revisions)[1]
  )
  # Populate blanks as well, so restoring over an existing interview clears it.
  for (index in seq_len(3L)) {
    for (stem in c("custom_component_name_", "custom_component_description_",
                   "refinement_component_", "refinement_description_")) {
      values[[paste0(stem, index)]] <- ""
    }
  }
  remap <- character(0)
  added <- review$expert_added_components %||% list()
  for (index in seq_along(added)) {
    item <- added[[index]]
    slot <- if (legacy_component_codes) index else match(clean_text(item$code)[1], LETTERS[12:14])
    if (is.na(slot) || slot < 1L || slot > 3L) next
    values[[paste0("custom_component_name_", slot)]] <- clean_text(item$component)[1]
    values[[paste0("custom_component_description_", slot)]] <- clean_text(item$scope)[1]
    if (legacy_component_codes) remap[clean_text(item$code)[1]] <- LETTERS[11L + slot]
  }
  refinements <- review$component_refinements %||% list()
  for (index in seq_len(min(3L, length(refinements)))) {
    item <- refinements[[index]]
    component <- clean_text(item$component)[1]
    if (legacy_component_codes && component %in% names(remap)) component <- unname(remap[component])
    values[[paste0("refinement_component_", index)]] <- component
    values[[paste0("refinement_description_", index)]] <- clean_text(item$recommendation)[1]
  }
  # Clear every pre-instantiated workspace, including optional or new core products.
  # This prevents answers from the previously open interview entering a later Add Product.
  products <- data$products
  existing_ids <- vapply(products, function(item) as.integer(item$product_id), integer(1))
  for (id in setdiff(seq_len(APP_CONFIG$maximum_product_count), existing_ids)) {
    products[[length(products) + 1L]] <- collect_product(list(), id)
  }
  for (product in products) {
    id <- as.integer(product$product_id)
    prefix <- paste0("p", id, "_")
    components <- restore_vector(product$component_codes)
    if (legacy_component_codes && length(remap)) {
      matches <- match(components, names(remap))
      components[!is.na(matches)] <- unname(remap[matches[!is.na(matches)]])
    }
    values[[paste0("product_components_", id)]] <- components[components != "K"]
    outcome <- clean_text(product$outcome_code)[1]
    values[[paste0("product_outcome_", id)]] <- if (legacy && outcome == "B") "U" else outcome
    values[[paste0("product_availability_", id)]] <- clean_text(product$availability_code)[1]
    values[[paste0(prefix, "viral_load_threshold")]] <- clean_text(product$viral_load_threshold)[1]
    values[[paste0(prefix, "minimum_setting")]] <- restore_vector(product$delivery$minimum_setting)
    for (field in "immediate_monitoring") {
      values[[paste0(prefix, field)]] <- restore_vector(product$delivery[[field]])
    }
    for (field in "immediate_monitoring_other") {
      values[[paste0(prefix, field)]] <- clean_text(product$delivery[[field]])[1]
    }
    for (domain in c("age", "viral_suppression")) {
      values[[paste0(prefix, "eligibility_", domain)]] <- if (percentile_schema) restore_vector(product$eligibility[[domain]]) else character(0)
    }
    for (domain in c("pregnancy", "other")) {
      values[[paste0(prefix, "eligibility_", domain)]] <- if (percentile_schema) clean_text(product$eligibility[[domain]])[1] else ""
    }
    for (question in names(SCENARIO_RESPONSE_QUESTIONS)) {
      triplet <- if (is_scenario_response_schema(metadata$schema_version)) product_scenario_responses(product, question) else NULL
      for (scenario in SCENARIO_RESPONSE_KEYS) {
        response <- if (is_scenario_triplet(triplet)) triplet[[scenario]] %||% unanswered_scenario_response() else unanswered_scenario_response()
        values[[paste0(prefix, question, "_", scenario)]] <- if (length(validate_scenario_response(response, question)))
          unanswered_scenario_response() else response
      }
    }
    for (code in LETTERS[1:14]) {
      values[[paste0(prefix, "administrations_", code)]] <- ""
      values[[paste0(prefix, "administration_timing_", code)]] <- ""
    }
    for (name in outcome_draft_input_ids(id)) values[[name]] <- NA_real_
    for (item in product$regimen$component_administrations %||% list()) {
      code <- clean_text(item$component_code)[1]
      if (legacy_component_codes && code %in% names(remap)) code <- unname(remap[code])
      values[[paste0(prefix, "administrations_", code)]] <- clean_text(item$number)[1]
      values[[paste0(prefix, "administration_timing_", code)]] <- clean_text(item$administration_timing)[1]
    }
    if (percentile_schema) for (item in product$outcome_assessments %||% list()) {
      if (!clean_text(item$outcome)[1] %in% c("eradication", "remission")) next
      sustained <- identical(item$outcome, "remission")
      rows <- if (sustained) item$conditional_sustained_control else item$conditional_failure
      durability_stem <- if (sustained) "sustained_" else "failure_"
      for (percentile in c("p20", "p50", "p80")) {
        values[[paste0(prefix, "initial_", item$outcome, "_", percentile)]] <- restore_numeric_estimate(item$initial_success[[percentile]])
        for (row in rows %||% list()) {
          year <- safe_number(row$followup_years)
          if (!year %in% DURABILITY_YEARS) next
          value <- restore_numeric_estimate(row[[percentile]])
          values[[paste0(prefix, durability_stem, item$outcome, "_", year, "_", percentile)]] <- value
        }
      }
    }
    # Saved drafts override inactive blanks only; active values are the same inputs.
    for (name in names(product$input_state %||% list())) {
      if (name %in% scenario_response_input_ids(id) && is_scenario_response_schema(metadata$schema_version)) {
        question <- sub(paste0("^", prefix), "", name)
        question <- sub("_(pessimistic|realistic|optimistic)$", "", question)
        response <- product$input_state[[name]]
        # Active observations take precedence; drafts restore hidden length only.
        if (question == "art_free_control_length" && !identical(outcome, "R") &&
            !length(validate_scenario_response(response, question))) values[[name]] <- response
        next
      }
      numeric_draft <- name %in% outcome_draft_input_ids(id)
      if (startsWith(name, prefix) && (numeric_draft ||
          grepl("_(administrations_[A-N]|administration_timing_[A-N]|viral_load_threshold)$", name))) {
        value <- product$input_state[[name]]
        if (!percentile_schema && numeric_draft) next
        restored_name <- name
        if (legacy_component_codes && grepl("_administrations_[A-N]$", name)) {
          code <- sub(".*_administrations_", "", name)
          if (code %in% names(remap)) restored_name <- paste0(prefix, "administrations_", unname(remap[code]))
        }
        restored_value <- if (numeric_draft) restore_numeric_estimate(value) else clean_text(value)[1]
        values[[restored_name]] <- restored_value
      }
    }
  }
  values
}

as_revised_session_data <- function(data, config = APP_CONFIG) {
  if (!requires_session_archive(data)) return(data)
  revised <- assemble_session_data(
    session_to_input_values(data), length(data$products),
    data$metadata$session_started_at_utc %||% format_utc(), config, legacy_session = data
  )
  revised$metadata$last_updated_at_utc <- data$metadata$last_updated_at_utc %||% revised$metadata$last_updated_at_utc
  revised
}

validate_restored_clinical_eligibility <- function(data) {
  allowed <- list(age = c("minors", "adult_18_65", "over_65", "uncertain"),
                  viral_suppression = c("suppressed", "unsuppressed", "uncertain"))
  for (product in data$products) {
    eligibility <- product$eligibility %||% list()
    fail <- function(domain) stop("Product ", product$product_id, " has invalid clinical eligibility for ", domain,
      ". The interview was not restored; review the source JSON without changing the active session.", call. = FALSE)
    if (!is.list(eligibility)) fail("the eligibility object")
    for (domain in names(allowed)) {
      response <- eligibility[[domain]]
      # JSON multiselect arrays are lists when simplifyVector = FALSE.
      if (!is.null(response) && length(response) &&
          (!all(vapply(as.list(response), function(value) is.character(value) && length(value) == 1L && !is.na(value), logical(1))))) fail(domain)
      selected <- restore_vector(response)
      if (any(!selected %in% allowed[[domain]]) || anyDuplicated(selected) ||
          ("uncertain" %in% selected && length(selected) > 1L)) fail(domain)
    }
    pregnancy <- eligibility$pregnancy
    if (!is.null(pregnancy) && length(pregnancy) &&
        (!is.character(pregnancy) || length(pregnancy) != 1L || is.na(pregnancy) ||
          !pregnancy %in% c("", "yes", "no", "uncertain"))) fail("pregnancy/desire for pregnancy")
    other <- eligibility$other
    if (!is.null(other) && length(other) &&
        (!is.character(other) || length(other) != 1L || is.na(other))) fail("Other")
  }
  invisible(TRUE)
}

read_session_for_restore <- function(path) {
  data <- jsonlite::read_json(path, simplifyVector = FALSE)
  if (!is.list(data) || !is.list(data$metadata) || !is.list(data$products) ||
      is.null(data$expert_profile) || is.null(data$component_review) || is.null(data$closing)) {
    stop("The file is not a REALISE session record.", call. = FALSE)
  }
  schema <- clean_text(data$metadata$schema_version)[1]
  if (!schema %in% c("1.0.0", "1.1.0", "1.2.0", "1.3.0", "1.4.0", "2.0.0", "2.1.0", "2.2.0", "2.3.0", "2.4.0", "2.5.0")) stop("This session schema is not supported for recovery: ", schema, call. = FALSE)
  count <- length(data$products)
  ids <- vapply(data$products, function(product) safe_number(product$product_id), numeric(1))
  if (count < 1L || count > APP_CONFIG$maximum_product_count ||
      anyNA(ids) || any(ids != seq_len(count))) {
    stop("The session has invalid product identifiers or a product count outside the supported range.", call. = FALSE)
  }
  # Reject mixed product histories before the server replaces any active inputs.
  # The shared guard also protects readable and normalized exports.
  assert_session_archive_identity(data)
  if (is_percentile_session(data)) validate_restored_clinical_eligibility(data)
  legacy <- is_legacy_session(data)
  notes <- character(0)
  if (!is_scenario_response_schema(schema)) notes <- c(notes,
    "Earlier long-term monitoring selections and encounter text remain in historical responses and the original session archive. New scenario-specific control length, follow-up and encounter responses start unanswered.")
  if (is_scenario_response_schema(schema) && has_unrestorable_scenario_source(data)) notes <- c(notes,
    "Invalid scenario responses remain in the complete source archive. Unsupported controls restore as unanswered; no invalid value is converted into a valid response.")
  if (!is_percentile_session(data)) notes <- c(notes,
    "The complete original interview and nested archives are retained verbatim under legacy_session. Historical initial-success and durability scenarios, percentiles and eligibility text retain their original values and meanings. New P20/P50/P80 and categorical eligibility questions remain unanswered until newly elicited; other compatible responses are restored normally.")
  if (legacy) {
    notes <- c(notes, "The original interview, including retired fields, is retained verbatim under legacy_session. Complete the current initial-success, durability and eligibility questions; historical judgments have not been reinterpreted.")
    if (any(vapply(data$products, function(item) identical(clean_text(item$outcome_code)[1], "B"), logical(1)))) {
      notes <- c(notes, "An old 'Either outcome' response was restored as 'Unable to judge / uncertain'; confirm the revised primary intended outcome before answering the new estimates.")
    }
    if (schema %in% c("1.0.0", "1.1.0") && length(data$component_review$expert_added_components)) notes <- c(notes, "Legacy expert-added component codes were remapped to the existing L through N slots; the original codes remain in the source record.")
    if (!schema %in% c("1.0.0", "1.1.0") && any(vapply(data$products, function(item) "K" %in% restore_vector(item$component_codes), logical(1)))) {
      notes <- c(notes, "Contemporary ART (K) is retired from the active catalogue. Its original selections and responses remain archived; review products that included K.")
    }
  }
  retired_expertise <- setdiff(c(restore_vector(data$expert_profile$expertise_areas),
                                restore_vector(data$expert_profile$primary_expertise_areas)), unname(EXPERTISE_AREAS))
  if (length(retired_expertise)) notes <- c(notes, paste0(
    "Retired or changed expertise codes and their original primary designations remain in the source record: ",
    paste(unique(retired_expertise), collapse = ", "),
    ". Review the revised expertise choices; no retired selection was merged into Drug development, Regulatory affairs or Other."))
  if (is_percentile_session(data) && has_unrestorable_estimate_source(data)) notes <- c(notes,
    "Malformed estimate values remain in the complete source archive. Values unsupported by numeric controls remain unanswered and are not treated as valid observations.")
  if (count < APP_CONFIG$minimum_product_target) notes <- c(notes, "The core three-product workspace has been restored; complete the additional core products.")
  list(
    input_values = session_to_input_values(data),
    n_products = max(APP_CONFIG$minimum_product_target, count),
    started_at = clean_text(data$metadata$session_started_at_utc %||% format_utc())[1],
    # Pass a current snapshot as archive context so richer per-product archives
    # are retained. Assembly unwraps its legacy_session without adding nesting.
    legacy_session = if (requires_session_archive(data) || !is.null(data$legacy_session) ||
      any(vapply(data$products, function(product) !is.null(product$historical_durability) ||
        !is.null(product$historical_outcome_assessments) || !is.null(product$historical_eligibility) ||
        !is.null(product$historical_questionnaire_responses), logical(1)))) data else NULL,
    notes = notes
  )
}
