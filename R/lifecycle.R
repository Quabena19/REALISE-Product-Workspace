new_session_identity <- function() {
  list(session_uuid = uuid::UUIDgenerate(use.time = FALSE), save_revision = 0L,
       record_status = "draft", parent_save_id = "", save_id = "",
       session_started_at_utc = format_utc(), revision_reason = "")
}

valid_uuid <- function(x) {
  length(x) == 1L && !is.na(x) && grepl(
    "^[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}$", x)
}

machine_directory <- function() {
  override <- Sys.getenv("REALISE_LOCAL_DIR", "")
  if (nzchar(override)) return(path.expand(override))
  tools::R_user_dir("REALISE-Product-Workspace", which = "data")
}

read_machine_config <- function() {
  path <- file.path(machine_directory(), "machine.json")
  if (!file.exists(path)) return(list(interview_directory = "", facilitator_id = ""))
  tryCatch(jsonlite::read_json(path, simplifyVector = FALSE), error = function(e) {
    warning("Local settings could not be read; re-enter the Box folder and facilitator ID.")
    list(interview_directory = "", facilitator_id = "")
  })
}

save_machine_config <- function(directory, facilitator) {
  directory <- gsub("\\\\", "/", clean_text(directory)[1])
  if (!nzchar(directory) || !grepl("^(/|[A-Za-z]:/|//)", directory))
    stop("Enter the absolute path to this computer's Interview_files folder.", call. = FALSE)
  ensure_interview_directory(directory)
  if (!grepl("^[A-Za-z0-9_-]{1,40}$", facilitator))
    stop("Use an assigned facilitator ID containing letters, numbers, hyphens or underscores.", call. = FALSE)
  dir.create(machine_directory(), recursive = TRUE, showWarnings = FALSE)
  # Settings contain no interview responses. Replace only this app-owned settings file.
  write_session_json(list(interview_directory = directory, facilitator_id = facilitator),
                     file.path(machine_directory(), "machine.json"))
  invisible(read_machine_config())
}

input_specs <- function(config = APP_CONFIG) {
  specs <- list()
  add <- function(ids, type = "text", default = "") {
    for (id in ids) specs[[id]] <<- list(type = type, default = default)
  }
  add(c("session_code", "facilitator_initials", "expertise_other", "regions_worked",
        "other_component_expertise", "closing_uncertain", "closing_missing", "closing_other"))
  add("interview_date", "date", as.character(Sys.Date()))
  add(c("expertise_applies", "expertise_primary", "component_expertise"), "group", character())
  add("years_experience", "numeric", NA_real_)
  add("missing_components", "radio")
  for (i in 1:3) add(paste0(c("custom_component_name_", "custom_component_description_",
                            "refinement_component_", "refinement_description_"), i))
  for (i in seq_len(config$maximum_product_count)) {
    add(paste0("product_label_", i))
    add(paste0("product_components_", i), "group", character())
    add(paste0("product_", c("outcome_", "availability_", "setting_"), i), "select")
    add(paste0("product_priority_", i), "checkbox", i <= config$default_product_count)
    p <- paste0("p", i, "_")
    add(paste0(p, "condition_", unname(CONDITION_FIELDS)))
    add(paste0(p, c("assessment_point_value", "remission_success_duration_value")), "numeric", NA_real_)
    add(paste0(p, c("assessment_point_unit", "remission_success_duration_unit")), "select", "months")
    add(paste0(p, "remission_success_type"), "radio")
    add(paste0(p, c("remission_threshold", "eradication_criterion", "rebound_pattern", "monitoring_stops", "monitoring_other")))
    add(paste0(p, "monitoring_domains"), "group", character())
    for (outcome in c("eradication", "remission"))
      add(paste0(p, "prob_", outcome, "_", PERCENTILES), "numeric", NA_real_)
    for (q in PERCENTILES) {
      add(paste0(p, "duration_", q, "_type"), "select")
      add(paste0(p, "duration_", q, "_value"), "numeric", NA_real_)
      add(paste0(p, "duration_", q, "_unit"), "select", "months")
    }
    for (period in MONITORING_PERIODS$key)
      add(paste0(p, "mon_", period, "_", c("tests", "frequency", "setting", "triggers")))
  }
  specs
}

normalize_input <- function(value, spec) {
  value <- unlist(value, use.names = FALSE)
  if (is.null(value) || length(value) == 0L) return(spec$default)
  if (identical(spec$type, "select") && identical(spec$default, "months") && identical(value, "")) return("months")
  switch(spec$type,
    numeric = safe_number(value), checkbox = isTRUE(as.logical(value)[1L]),
    group = as.character(value), as.character(value)[1L])
}

capture_inputs <- function(input) {
  specs <- input_specs()
  result <- lapply(names(specs), function(id) normalize_input(input[[id]], specs[[id]]))
  stats::setNames(result, names(specs))
}

# Supports v0.3 exports, which had no input snapshot. No missing scientific value is inferred.
canonical_to_inputs <- function(data) {
  values <- lapply(input_specs(), function(spec) spec$default)
  put <- function(id, value) values[id] <<- list(value)
  m <- data$metadata; p <- data$expert_profile; c <- data$component_review
  put("session_code", m$session_code); put("interview_date", m$interview_date)
  put("facilitator_initials", m$facilitator_id %||% m$facilitator_initials)
  mapping <- c(expertise_applies = "expertise_areas", expertise_primary = "primary_expertise_areas",
               expertise_other = "other_expertise", years_experience = "years_cure_related_experience",
               regions_worked = "countries_or_regions", component_expertise = "component_expertise",
               other_component_expertise = "other_component_expertise")
  for (id in names(mapping)) put(id, p[[mapping[[id]]]])
  put("missing_components", c$missing_components_response)
  for (item in c$expert_added_components) {
    i <- match(item$code, LETTERS[11:13])
    if (is.na(i)) stop("Unrecognized custom component in the file.", call. = FALSE)
    put(paste0("custom_component_name_", i), item$component)
    put(paste0("custom_component_description_", i), item$scope)
  }
  for (i in seq_along(c$component_refinements)) {
    put(paste0("refinement_component_", i), c$component_refinements[[i]]$component)
    put(paste0("refinement_description_", i), c$component_refinements[[i]]$recommendation)
  }
  for (product in data$products) {
    i <- product$product_id; prefix <- paste0("p", i, "_")
    mp <- c(label = "short_label", components = "component_codes", outcome = "outcome_code",
            availability = "availability_code", setting = "setting_code", priority = "prioritized")
    for (id in names(mp)) put(paste0("product_", id, "_", i), product[[mp[[id]]]])
    dd <- product$deep_dive
    if (is.null(dd)) next
    for (field in names(dd$conditions)) put(paste0(prefix, "condition_", field), dd$conditions[[field]])
    definition <- dd$outcome_definition
    mp <- c(assessment_point_value = "assessment_point_value", assessment_point_unit = "assessment_point_unit",
            remission_success_type = "remission_success_type", remission_success_duration_value = "remission_success_duration_value",
            remission_success_duration_unit = "remission_success_duration_unit", remission_threshold = "remission_hiv_rna_threshold_text",
            eradication_criterion = "eradication_observable_criterion")
    for (id in names(mp)) put(paste0(prefix, id), definition[[mp[[id]]]])
    for (e in dd$probability_estimates)
      for (q in PERCENTILES) put(paste0(prefix, "prob_", e$outcome, "_", q), e[[paste0(q, "_percent")]])
    for (q in names(dd$remission_duration_estimates))
      for (field in c("type", "value", "unit"))
        put(paste0(prefix, "duration_", q, "_", field), dd$remission_duration_estimates[[q]][[field]])
    for (id in c("monitoring_domains", "monitoring_other")) put(paste0(prefix, id), dd[[id]])
    put(paste0(prefix, "rebound_pattern"), dd$expected_rebound_pattern)
    put(paste0(prefix, "monitoring_stops"), dd$assumptions_after_monitoring_stops)
    for (row in dd$monitoring_schedule) {
      mp <- c(tests = "monitoring_tests", frequency = "frequency", setting = "care_setting", triggers = "triggers_or_stopping_rule")
      for (id in names(mp)) put(paste0(prefix, "mon_", row$period_key, "_", id), row[[mp[[id]]]])
    }
  }
  put("closing_uncertain", data$closing$most_uncertain_or_changeable_judgments)
  put("closing_missing", data$closing$missing_characteristics_or_model_inputs)
  put("closing_other", data$closing$additional_comments_or_revisions)
  capture_inputs(values)
}

read_interview <- function(path, config = APP_CONFIG) {
  if (file.info(path)$size > 10 * 1024^2) stop("Interview JSON exceeds the 10 MB limit.", call. = FALSE)
  data <- jsonlite::read_json(path, simplifyVector = FALSE)
  required <- c("metadata", "expert_profile", "component_review", "products", "closing")
  if (!is.list(data) || !all(required %in% names(data))) stop("Not a REALISE interview JSON file.", call. = FALSE)
  schema <- data$metadata$schema_version
  if (length(schema) != 1L || !schema %in% c("1.1.0", config$schema_version))
    stop("Unsupported schema version. Use the matching app or contact the study owner.", call. = FALSE)
  ids <- vapply(data$products, function(x) as.integer(x$product_id %||% NA), integer(1))
  if (length(ids) < 1L || length(ids) > config$maximum_product_count ||
      !identical(ids, seq_along(ids))) stop("Product IDs are missing, duplicated or out of order.", call. = FALSE)
  legacy <- identical(schema, "1.1.0")
  if (!legacy && !valid_uuid(data$metadata$session_uuid)) stop("Invalid session UUID.", call. = FALSE)
  if (!legacy && !setequal(names(data$workspace$inputs), names(input_specs())))
    stop("Incomplete or incompatible recovery input snapshot.", call. = FALSE)
  values <- if (is.list(data$workspace$inputs)) capture_inputs(data$workspace$inputs) else canonical_to_inputs(data)
  values$session_code <- clean_text(values$session_code)[1]
  if (!identical(values$session_code, data$metadata$session_code)) stop("Input snapshot does not match session code.", call. = FALSE)
  if (!grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", values$interview_date) || is.na(as.Date(values$interview_date)))
    stop("Invalid interview date in the file.", call. = FALSE)
  allowed <- list(expertise_applies = unname(EXPERTISE_AREAS), expertise_primary = unname(EXPERTISE_AREAS),
                  component_expertise = unname(COMPONENT_EXPERTISE_AREAS),
                  missing_components = c("", "yes", "no", "not_sure", "do_not_know"))
  for (i in seq_len(config$maximum_product_count)) {
    allowed[[paste0("product_outcome_", i)]] <- c("", unname(OUTCOME_CHOICES))
    allowed[[paste0("product_availability_", i)]] <- c("", unname(AVAILABILITY_CHOICES))
    allowed[[paste0("product_setting_", i)]] <- c("", unname(SETTING_CHOICES))
    allowed[[paste0("product_components_", i)]] <- LETTERS[1:13]
    allowed[[paste0("p", i, "_monitoring_domains")]] <- unname(MONITORING_DOMAINS)
  }
  for (id in names(values)) {
    if (grepl("_unit$", id)) allowed[[id]] <- unname(DURATION_UNITS)
    if (grepl("_type$", id)) allowed[[id]] <- c("", "numeric", "permanent", "unable")
  }
  for (id in names(allowed)) if (length(setdiff(values[[id]], allowed[[id]])))
    stop("Unrecognized response in field ", id, ". Contact the study owner; no values were changed.", call. = FALSE)
  identity <- new_session_identity()
  if (!legacy) {
    identity$session_uuid <- data$metadata$session_uuid
    identity$save_revision <- as.integer(data$metadata$save_revision %||% 0L)
    identity$parent_save_id <- if (nonempty(data$metadata$save_id)) data$metadata$save_id else data$metadata$parent_save_id %||% ""
  }
  identity$session_started_at_utc <- data$metadata$session_started_at_utc
  identity$source_app_version <- data$metadata$app_version
  identity$source_schema_version <- schema
  identity$source_instrument_version <- data$metadata$instrument_version %||% "not recorded in v0.3"
  identity$assigned_session_code <- data$metadata$session_code
  # The current operator must identify themselves before resaving a resumed interview.
  list(data = data, inputs = values, identity = identity, n_products = length(ids),
       legacy = legacy, was_final = identical(data$metadata$record_status, "final"))
}

prepare_revision <- function(data, status = "draft", note = "", acknowledged = FALSE) {
  if (!valid_uuid(data$metadata$session_uuid)) stop("A valid session UUID is required.", call. = FALSE)
  if (!grepl("^[A-Za-z0-9_-]{1,60}$", data$metadata$session_code))
    stop("Use a session code of 1-60 letters, numbers, hyphens or underscores.", call. = FALSE)
  if (!nonempty(data$metadata$facilitator_id)) stop("Enter your assigned facilitator ID.", call. = FALSE)
  assigned <- data$metadata$assigned_session_code %||% ""
  if (nzchar(assigned) && assigned != data$metadata$session_code)
    stop("The session code is already assigned. Start a new interview for a different expert.", call. = FALSE)
  if (!status %in% c("draft", "final")) stop("Invalid record status.", call. = FALSE)
  v <- validate_session_data(data)
  if (identical(status, "final")) {
    if (v$error_count > 0L) stop("Resolve validation errors or save a draft.", call. = FALSE)
    if (!isTRUE(acknowledged)) stop("Confirm that the expert's responses and validation review are complete.", call. = FALSE)
    if (v$warning_count > 0L && !nonempty(note))
      stop("Document why the remaining warnings or missing answers are acceptable.", call. = FALSE)
  }
  data$metadata$save_revision <- as.integer(data$metadata$save_revision %||% 0L) + 1L
  data$metadata$parent_save_id <- if (nonempty(data$metadata$save_id)) data$metadata$save_id else data$metadata$parent_save_id %||% ""
  data$metadata$assigned_session_code <- data$metadata$session_code
  data$metadata$save_id <- uuid::UUIDgenerate(use.time = FALSE)
  data$metadata$record_status <- status
  data$metadata$saved_at_utc <- format_utc()
  data$metadata$finalization_note <- clean_text(note)[1]
  data$validation <- v
  data
}
