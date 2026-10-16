# Restore editable responses without converting earlier remission counts/losses
# into the newly elicited conditional percentages. Historical records stay exact.
is_legacy_session <- function(data) {
  !clean_text(data$metadata$schema_version)[1] %in% c("2.0.0", "2.1.0", "2.2.0", "2.3.0")
}

requires_session_archive <- function(data) {
  !identical(clean_text(data$metadata$schema_version)[1], APP_CONFIG$schema_version) ||
    any(vapply(data$products, function(product) isTRUE(product$estimate_both), logical(1)))
}

restore_vector <- function(value) {
  if (is.null(value)) character(0) else as.character(unlist(value, use.names = FALSE))
}

session_to_input_values <- function(data) {
  legacy <- is_legacy_session(data)
  percentage_schema <- identical(clean_text(data$metadata$schema_version)[1], "2.3.0")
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
    expertise_applies = restore_vector(profile$expertise_areas),
    expertise_primary = restore_vector(profile$primary_expertise_areas),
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
    for (field in c("immediate_monitoring", "long_term_monitoring")) {
      values[[paste0(prefix, field)]] <- restore_vector(product$delivery[[field]])
    }
    for (field in c("immediate_monitoring_other", "long_term_monitoring_other")) {
      values[[paste0(prefix, field)]] <- clean_text(product$delivery[[field]])[1]
    }
    for (domain in names(ELIGIBILITY_DOMAIN_LABELS)) {
      values[[paste0(prefix, "eligibility_", domain)]] <- if (legacy) "" else clean_text(product$eligibility[[domain]])[1]
    }
    for (field in c("inpatient_admissions", "outpatient_visits")) {
      values[[paste0(prefix, field)]] <- clean_text(product$regimen[[field]])[1]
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
    if (!legacy) for (item in product$outcome_assessments %||% list()) {
      sustained <- identical(item$outcome, "remission")
      rows <- if (sustained) {
        if (percentage_schema) item$conditional_sustained_control else list()
      } else item$conditional_failure
      durability_stem <- if (sustained) "sustained_" else "failure_"
      for (scenario in c("aspirational", "realistic")) {
        values[[paste0(prefix, "initial_", item$outcome, "_", scenario)]] <- safe_number(item$initial_success[[scenario]])
        for (row in rows %||% list()) {
          value <- safe_number(row[[scenario]])
          values[[paste0(prefix, durability_stem, item$outcome, "_", row$followup_years, "_", scenario)]] <- value
        }
      }
    }
    # Saved drafts override inactive blanks only; active values are the same inputs.
    for (name in names(product$input_state %||% list())) {
      numeric_draft <- name %in% outcome_draft_input_ids(id)
      if (startsWith(name, prefix) && (numeric_draft ||
          grepl("_(administrations_[A-N]|administration_timing_[A-N]|viral_load_threshold)$", name))) {
        value <- product$input_state[[name]]
        if (legacy && numeric_draft) next
        if (!percentage_schema && grepl("_sustained_remission_", name, fixed = TRUE)) next
        restored_name <- name
        if (legacy_component_codes && grepl("_administrations_[A-N]$", name)) {
          code <- sub(".*_administrations_", "", name)
          if (code %in% names(remap)) restored_name <- paste0(prefix, "administrations_", unname(remap[code]))
        }
        restored_value <- if (numeric_draft) safe_number(value) else clean_text(value)[1]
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

read_session_for_restore <- function(path) {
  data <- jsonlite::read_json(path, simplifyVector = FALSE)
  if (!is.list(data) || !is.list(data$metadata) || !is.list(data$products) ||
      is.null(data$expert_profile) || is.null(data$component_review) || is.null(data$closing)) {
    stop("The file is not a REALISE session record.", call. = FALSE)
  }
  schema <- clean_text(data$metadata$schema_version)[1]
  if (!schema %in% c("1.0.0", "1.1.0", "1.2.0", "1.3.0", "1.4.0", "2.0.0", "2.1.0", "2.2.0", "2.3.0")) stop("This session schema is not supported for recovery: ", schema, call. = FALSE)
  count <- length(data$products)
  ids <- vapply(data$products, function(product) safe_number(product$product_id), numeric(1))
  if (count < 1L || count > APP_CONFIG$maximum_product_count ||
      anyNA(ids) || any(ids != seq_len(count))) {
    stop("The session has invalid product identifiers or a product count outside the supported range.", call. = FALSE)
  }
  legacy <- is_legacy_session(data)
  notes <- character(0)
  if (legacy) {
    notes <- c(notes, "The original interview, including retired fields, is retained verbatim under legacy_session. Complete the current initial-success, durability and eligibility questions; historical judgments have not been reinterpreted.")
    if (any(vapply(data$products, function(item) identical(clean_text(item$outcome_code)[1], "B"), logical(1)))) {
      notes <- c(notes, "An old 'Either outcome' response was restored as 'Unable to judge / uncertain'; confirm the revised primary intended outcome before answering the new estimates.")
    }
    if (schema %in% c("1.0.0", "1.1.0") && length(data$component_review$expert_added_components)) notes <- c(notes, "Legacy expert-added component codes were remapped to the existing L through N slots; the original codes remain in the source record.")
    if (!schema %in% c("1.0.0", "1.1.0") && any(vapply(data$products, function(item) "K" %in% restore_vector(item$component_codes), logical(1)))) {
      notes <- c(notes, "Contemporary ART (K) is retired from the active catalogue. Its original selections and responses remain archived; review products that included K.")
    }
    if (length(setdiff(restore_vector(data$expert_profile$expertise_areas), unname(EXPERTISE_AREAS)))) notes <- c(notes, "Legacy expertise selections outside the revised options remain in the source record; review the revised expertise selections.")
  }
  if (schema %in% c("2.0.0", "2.1.0", "2.2.0")) notes <- c(notes, "Historical ART-free durability counts and cumulative-loss estimates retain their original values and measurement definitions. They are available as historical records; the revised conditional-percentage questions remain unanswered until newly elicited. Initial-success, eradication and other current responses are restored unchanged. The original interview and retired fields are retained verbatim under legacy_session.")
  if (count < APP_CONFIG$minimum_product_target) notes <- c(notes, "The core three-product workspace has been restored; complete the additional core products.")
  list(
    input_values = session_to_input_values(data),
    n_products = max(APP_CONFIG$minimum_product_target, count),
    started_at = clean_text(data$metadata$session_started_at_utc %||% format_utc())[1],
    legacy_session = if (requires_session_archive(data)) data else data$legacy_session %||%
      if (any(vapply(data$products, function(product) !is.null(product$historical_durability), logical(1)))) data else NULL,
    notes = notes
  )
}
