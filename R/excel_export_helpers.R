# Human-readable workbook views use the supplied record directly. In particular,
# legacy cumulative losses are never passed through the current-schema migration.
interview_workbook_filename <- function(data) {
  paste0("REALISE_Interview_", safe_file_stem(data$metadata$session_code), ".xlsx")
}

interview_workbook_value <- function(value) {
  if (is.null(value) || !length(value)) return("Unanswered")
  if (is.list(value)) return(paste(vapply(value, function(item) as.character(interview_workbook_value(item)), character(1)), collapse = "\n"))
  if (length(value) > 1L) return(paste(vapply(as.list(value), function(item) as.character(interview_workbook_value(item)), character(1)), collapse = "\n"))
  if (is.na(value) || identical(value, "")) return("Unanswered")
  if (is.numeric(value) && !is.finite(value)) return(as.character(value))
  value
}

interview_workbook_choice <- function(value, choices) {
  if (is.null(value) || !length(value)) return("Unanswered")
  labels <- vapply(as.list(unlist(value, use.names = FALSE)), function(item) {
    if (is.na(item) || identical(item, "")) return("Unanswered")
    index <- match(as.character(item), unname(choices))
    if (is.na(index)) as.character(item) else names(choices)[[index]]
  }, character(1))
  paste(labels, collapse = "\n")
}

interview_workbook_has_response <- function(value) {
  if (is.null(value) || !length(value)) return(FALSE)
  if (is.list(value)) return(any(vapply(value, interview_workbook_has_response, logical(1))))
  any(!is.na(value) & as.character(value) != "")
}

interview_workbook_block <- function(title, columns, rows, note = NULL, supplemental = FALSE) {
  empty <- !length(rows)
  if (empty) rows <- list(c(list("Unanswered"), rep(list(""), length(columns) - 1L)))
  list(title = title, columns = columns, rows = rows, note = note, supplemental = supplemental, empty = empty)
}

interview_workbook_answers <- function(title, fields, note = NULL, supplemental = FALSE) {
  interview_workbook_block(title, c("Question", "Expert response"),
    lapply(fields, function(field) list(field[[1]], interview_workbook_value(field[[2]]))), note, supplemental)
}

interview_workbook_validation_rows <- function(validation, context) {
  if (is.null(validation) || !length(validation)) return(list())
  rows <- list()
  for (name in c("status", "message", "validation_status", "validation_message", "errors", "warnings")) {
    for (value in as.list(unlist(validation[[name]], use.names = FALSE))) {
      if (interview_workbook_has_response(value)) rows[[length(rows) + 1L]] <- list(
        paste(context, switch(name, status = "status", message = "message", validation_status = "status",
                              validation_message = "message", errors = "error", warnings = "warning")),
        interview_workbook_value(value))
    }
  }
  rows
}

interview_durability_context <- function(assessment, field, source_schema, time_origin = NULL) {
  recorded <- assessment$durability_measurement %||% list()
  percentage <- identical(field, "conditional_sustained_control") &&
    (identical(recorded$unit, "percentage") || identical(source_schema, "2.3.0"))
  if (percentage) {
    initial <- assessment$initial_success$realistic
    denominator <- if (exists("sustained_control_denominator", mode = "function")) {
      sustained_control_denominator(initial)
    } else {
      value <- safe_number(initial)
      status <- if (is_unanswered_estimate(initial)) "required" else
        if (!is.finite(value) || value < 0 || value > 100 || value != floor(value)) "invalid" else
          if (value == 0) "undefined" else "valid"
      list(value = value, status = status)
    }
    return(list(denominator = denominator$value, denominator_status = denominator$status,
      denominator_population = "initial_responders_under_realistic_initial_success", unit = "percentage",
      measurement_definition = "conditional_sustained_art_free_viral_control",
      time_origin = "initial_confirmation_of_viral_control"))
  }
  list(denominator = 100, denominator_status = "valid", denominator_population = "initial_responders",
    unit = "number_of_individuals", measurement_definition = if (identical(field, "conditional_failure"))
      "cumulative_failure_of_intended_cure_outcome" else "sustained_art_free_viral_control_count",
    time_origin = recorded$time_origin %||% time_origin %||% "initial_outcome_confirmation")
}

interview_durability_response_status <- function(value, context, assessment) {
  if (is_unanswered_estimate(value)) return("unanswered")
  number <- safe_number(value)
  if (!is.finite(number) || number < 0 || number > 100) return("invalid")
  if (!identical(context$denominator_status, "valid")) return(switch(context$denominator_status,
    required = "denominator_required", undefined = "undefined", invalid = "invalid_denominator", "invalid_denominator"))
  validation <- if (identical(context$unit, "percentage")) list(sustained_control =
    validate_sustained_control(assessment$conditional_sustained_control %||% list(), context$denominator)) else
      assessment$validation %||% list()
  status <- if (identical(context$measurement_definition, "cumulative_failure_of_intended_cure_outcome"))
    validation$failure$status else validation$sustained_control$status
  status <- status %||% validation$status
  if (length(status) == 1L && status %in% c("invalid", "warnings", "incomplete")) status else "valid"
}

interview_workbook_durability_block <- function(assessment, field, source_schema, historical = FALSE, time_origin = NULL) {
  context <- interview_durability_context(assessment, field, source_schema, time_origin)
  percentage <- identical(context$unit, "percentage")
  sustained <- identical(field, "conditional_sustained_control")
  title <- if (percentage) "3.2.3 Probability of Sustained ART-Free Viral Control Over Time" else
    if (sustained) "3.2.3 Sustained ART-Free Viral Control Over Time (historical counts)" else
      "3.2.3 Probability of Losing the Intended Cure Outcome Over Time"
  if (historical) title <- paste0("Historical durability from schema ", source_schema, ": ",
    if (sustained) "sustained viral-control counts" else "cumulative loss counts")
  note <- if (percentage) {
    if (identical(context$denominator_status, "valid")) paste0("Denominator: ", context$denominator,
      " initial responders, based on Realistic initial success in 3.2.2. Both scenarios record percentages maintaining uninterrupted viral control since initial confirmation.") else
      paste0("Denominator status: ", context$denominator_status,
        ". Recorded percentages are retained but are not valid observations without a positive Realistic initial-success denominator.")
  } else paste0("Original recorded ", if (sustained) "sustained-control" else "cumulative-loss",
    " counts out of 100 initial responders. Source schema ", source_schema, "; values have not been inverted, rescaled, or reinterpreted as new percentages.")
  columns <- c("Follow-up (years)", if (percentage) "Aspirational (%)" else "Aspirational",
    if (percentage) "Realistic (%)" else "Realistic", if (percentage) "Realistic initial responders" else "Original denominator")
  interview_workbook_block(title, columns, lapply(assessment[[field]] %||% list(), function(row) list(
    interview_workbook_value(row$followup_years), interview_workbook_value(row$aspirational),
    interview_workbook_value(row$realistic), if (identical(context$denominator_status, "valid")) context$denominator else
      paste0(context$denominator_status, if (!is.na(context$denominator)) paste0(" (", context$denominator, ")") else ""))), note)
}

interview_workbook_sections <- function(data) {
  metadata <- data$metadata %||% list()
  profile <- data$expert_profile %||% list()
  opening <- data$opening %||% list()
  review <- data$component_review %||% list()
  code <- interview_workbook_value(metadata$session_code)
  schema <- interview_workbook_value(metadata$schema_version)
  subtitle <- paste0("Session: ", code, "    Source schema: ", schema)
  sections <- list()
  check_product_record <- function(record, product_id) {
    if (!is.list(record)) return(invisible(NULL))
    if (interview_workbook_has_response(record$session_code) &&
        !identical(as.character(record$session_code), as.character(metadata$session_code)))
      stop("A product record belongs to a different interview session.", call. = FALSE)
    if (interview_workbook_has_response(record$product_id) &&
        !identical(as.character(record$product_id), as.character(product_id)))
      stop("A nested record belongs to a different product.", call. = FALSE)
    for (item in record) if (is.list(item)) check_product_record(item, product_id)
    invisible(NULL)
  }
  for (product in data$products %||% list()) check_product_record(product, product$product_id)
  blocks <- list(interview_workbook_answers("Section 0. Interview setup", list(
    list("Coded session identifier", metadata$session_code),
    list("Interview date", metadata$interview_date),
    list("Facilitator initials", metadata$facilitator_initials),
    list("Declaration of financial and/or non-financial interests", interview_workbook_choice(opening$financial_interests,
      c("I have interests to disclose" = "has", "I have no interests to disclose" = "no"))),
    list("Interests to disclose", opening$financial_interests_details)
  )))
  areas <- unique(c(as.character(unlist(profile$expertise_areas, use.names = FALSE)),
                    as.character(unlist(profile$primary_expertise_areas, use.names = FALSE))))
  blocks[[length(blocks) + 1L]] <- interview_workbook_block("Section 1. Q1. Areas of expertise",
    c("Area of expertise", "Applies", "Primary"), lapply(areas, function(area) list(
      interview_workbook_choice(area, EXPERTISE_AREAS),
      if (area %in% profile$expertise_areas) "Yes" else "No",
      if (area %in% profile$primary_expertise_areas) "Yes" else "No")))
  blocks[[length(blocks) + 1L]] <- interview_workbook_answers("Q2. Professional experience", list(
    list("Other relevant expertise", profile$other_expertise),
    list("Years of cure-related professional experience", profile$years_cure_related_experience),
    list("Countries or geographic regions in which you have worked", profile$countries_or_regions)
  ))
  if (length(profile$component_expertise) || interview_workbook_has_response(profile$other_component_expertise)) {
    blocks[[length(blocks) + 1L]] <- interview_workbook_answers("Recorded component expertise (legacy question)", list(
      list("Component-specific expertise", interview_workbook_choice(profile$component_expertise, COMPONENT_EXPERTISE_AREAS)),
      list("Other component expertise", profile$other_component_expertise)), supplemental = TRUE)
  }
  metadata_labels <- c(schema_version = "Source data schema", app_version = "Workspace version",
    instrument_revision = "Instrument revision", session_started_at_utc = "Interview started (UTC)",
    last_updated_at_utc = "Last updated (UTC)", product_count = "Recorded product count",
    durability_time_origin = "Durability follow-up origin", durability_time_origin_status = "Follow-up origin status")
  metadata_rows <- lapply(intersect(names(metadata_labels), names(metadata)), function(name) list(
    metadata_labels[[name]], metadata[[name]]))
  metadata_rows[[length(metadata_rows) + 1L]] <- list("Source record preservation",
    "The hidden Recorded data worksheet contains the complete original session JSON, including saved drafts, retired or additional fields, and archived source interviews.")
  archived_metadata <- data$legacy_session$metadata %||% list()
  if (identical(metadata$schema_version, "2.3.0") &&
      any(archived_metadata$schema_version %in% c("2.0.0", "2.1.0", "2.2.0")) &&
      identical(archived_metadata$session_code, metadata$session_code)) {
    metadata_rows[[length(metadata_rows) + 1L]] <- list("Historical ART-free viral-control estimates",
      "Historical durability responses retain their original count definitions and values. New conditional percentages require answers under the revised question. The original source interview remains in the hidden Recorded data archive.")
  }
  blocks[[length(blocks) + 1L]] <- interview_workbook_answers("Interview metadata", metadata_rows, supplemental = TRUE)
  validation_rows <- interview_workbook_validation_rows(data$validation, "Interview")
  if (length(validation_rows)) blocks[[length(blocks) + 1L]] <- interview_workbook_block(
    "Recorded interview validation", c("Validation", "Recorded message"), validation_rows, supplemental = TRUE)
  if (identical(metadata$schema_version, APP_CONFIG$schema_version) &&
      (!exists("requires_session_archive", mode = "function") || !requires_session_archive(data))) {
    validation <- tryCatch(validate_session_data(data), error = function(error) list(
      status = "not_evaluated",
      message = "Validation could not be fully evaluated for this incomplete saved record; recorded responses are included."))
    validation_rows <- interview_workbook_validation_rows(validation, "Interview")
    if (length(validation_rows)) blocks[[length(blocks) + 1L]] <- interview_workbook_block(
      "Current instrument validation", c("Validation", "Validation message"), validation_rows, supplemental = TRUE)
  }
  sections[["Section 0 & 1"]] <- list(title = "Interview setup and expert profile", subtitle = subtitle, blocks = blocks)

  catalogue <- data$component_catalogue %||% list()
  is_added <- vapply(catalogue, function(item) identical(item$source, "expert_added"), logical(1))
  catalogue_rows <- function(items, expert_added = FALSE) lapply(items, function(item) list(
    interview_workbook_value(item$code), interview_workbook_value(item$component),
    interview_workbook_value(item$scope), if (expert_added || identical(item$source, "expert_added")) "Expert-added response" else "Predefined catalogue"))
  additions <- catalogue[is_added]
  for (item in review$expert_added_components %||% list()) {
    already_shown <- any(vapply(additions, function(other) identical(other$code, item$code) &&
      identical(other$component, item$component) && identical(other$scope, item$scope), logical(1)))
    if (!already_shown) additions[[length(additions) + 1L]] <- item
  }
  blocks <- list(
    interview_workbook_block("Predefined component catalogue", c("Code", "Component", "Description", "Information source"),
                             catalogue_rows(catalogue[!is_added])),
    interview_workbook_answers("Q4. Missing components", list(list("Are any components missing from the list?",
      interview_workbook_choice(review$missing_components_response,
        c("Yes" = "yes", "No" = "no", "Not sure" = "not_sure", "I don't know" = "do_not_know"))))),
    interview_workbook_block("Q5. Expert-added components", c("Code", "Component", "Description", "Information source"),
                             catalogue_rows(additions, expert_added = TRUE)),
    interview_workbook_block("Q6. Components to remove, relabel, or refine", c("Component code or name", "Recommended refinement"),
      lapply(review$component_refinements %||% list(), function(item) list(
        interview_workbook_value(item$component), interview_workbook_value(item$recommendation))))
  )
  sections[["Section 2"]] <- list(title = "Review candidate components", subtitle = subtitle, blocks = blocks)

  for (product in data$products %||% list()) {
    id <- interview_workbook_value(product$product_id)
    name <- paste0("Product ", id)
    if (name %in% names(sections)) stop("Duplicate product identifiers cannot be represented as separate product worksheets.", call. = FALSE)
    component_rows <- lapply(as.list(unlist(product$component_codes, use.names = FALSE)), function(component) {
      matches <- which(vapply(catalogue, function(item) identical(as.character(item$code), as.character(component)), logical(1)))
      label <- if (length(matches)) catalogue[[matches[[1]]]]$component else NULL
      list(interview_workbook_value(component), interview_workbook_value(label))
    })
    blocks <- list(interview_workbook_block("3.1 Product Construction", c("Component code", "Selected component"), component_rows))
    if (interview_workbook_has_response(product$short_label)) blocks[[length(blocks) + 1L]] <- interview_workbook_answers(
      "Recorded product description", list(list("Product label", product$short_label)))
    availability <- if (interview_workbook_has_response(product$availability_label)) product$availability_label else
      interview_workbook_choice(product$availability_code, AVAILABILITY_CHOICES)
    blocks[[length(blocks) + 1L]] <- interview_workbook_answers("Clinical availability", list(
      list("Earliest routine clinical availability", availability)))
    outcome_label <- if (interview_workbook_has_response(product$outcome_label)) product$outcome_label else
      interview_workbook_choice(product$outcome_code, c(OUTCOME_CHOICES, "Either outcome (legacy)" = "B"))
    blocks[[length(blocks) + 1L]] <- interview_workbook_answers("3.2 Intended Cure Outcome and Probabilities", list(
      list("Intended primary cure outcome", outcome_label)))
    if ("viral_load_threshold" %in% names(product) && identical(product$outcome_code, "R")) {
      blocks[[length(blocks) + 1L]] <- interview_workbook_answers("3.2.1 Viral Load Threshold for ART-Free Viral Control", list(
        list("Plasma HIV RNA threshold (copies/mL)", product$viral_load_threshold)))
    }
    recorded_validation <- list()
    for (assessment in product$outcome_assessments %||% list()) {
      outcome <- if (identical(assessment$outcome, "remission")) "ART-free viral control" else
        if (identical(assessment$outcome, "eradication")) "HIV eradication" else interview_workbook_value(assessment$outcome)
      if ("initial_success" %in% names(assessment)) blocks[[length(blocks) + 1L]] <- interview_workbook_block(
        paste0("3.2.2 Probability of Initially Achieving the Intended Cure Outcome: ", outcome),
        c("Population", "Aspirational", "Realistic", "Denominator"), list(list("Initial outcome achievement",
          interview_workbook_value(assessment$initial_success$aspirational),
          interview_workbook_value(assessment$initial_success$realistic), "100 treated recipients")))
      for (field in intersect(c("conditional_sustained_control", "conditional_failure"), names(assessment))) {
        blocks[[length(blocks) + 1L]] <- interview_workbook_durability_block(assessment, field, metadata$schema_version,
          time_origin = metadata$durability_time_origin)
      }
      context <- interview_durability_context(assessment, "conditional_sustained_control", metadata$schema_version)
      if (identical(context$unit, "percentage") && "conditional_sustained_control" %in% names(assessment)) {
        current_validation <- validate_sustained_control(assessment$conditional_sustained_control, context$denominator)
        recorded_validation <- c(recorded_validation, interview_workbook_validation_rows(assessment$validation$initial,
          paste(outcome, "initial achievement")), interview_workbook_validation_rows(current_validation,
            paste(outcome, "current percentages")))
      } else recorded_validation <- c(recorded_validation, interview_workbook_validation_rows(assessment$validation, outcome))
    }
    historical <- product$historical_durability %||% list()
    for (assessment in historical$outcome_assessments %||% list()) {
      for (field in intersect(c("conditional_sustained_control", "conditional_failure"), names(assessment)))
        blocks[[length(blocks) + 1L]] <- interview_workbook_durability_block(assessment, field,
          historical$source_schema_version, historical = TRUE,
          time_origin = historical$time_origin %||% metadata$durability_time_origin)
      recorded_validation <- c(recorded_validation, interview_workbook_validation_rows(assessment$validation,
        paste0("Historical schema ", historical$source_schema_version, " ", assessment$outcome)))
    }
    deep <- product$deep_dive %||% list()
    definition <- deep$outcome_definition %||% list()
    if (length(definition)) blocks[[length(blocks) + 1L]] <- interview_workbook_answers("Recorded outcome definition (legacy questions)", list(
      list("Assessment point value", definition$assessment_point_value), list("Assessment point unit", definition$assessment_point_unit),
      list("Remission success definition type", definition$remission_success_type),
      list("Remission success duration value", definition$remission_success_duration_value),
      list("Remission success duration unit", definition$remission_success_duration_unit),
      list("HIV RNA threshold for remission", definition$remission_hiv_rna_threshold_text),
      list("Observable eradication criterion", definition$eradication_observable_criterion)),
      note = "Original definitions are retained without reinterpreting the historical estimates.")
    if (length(deep$probability_estimates)) {
      blocks[[length(blocks) + 1L]] <- interview_workbook_block("Recorded outcome probability percentiles (legacy questions)",
        c("Recorded outcome", "P5 (%)", "P50 (%)", "P95 (%)"), lapply(deep$probability_estimates, function(row) list(
          interview_workbook_value(row$outcome), interview_workbook_value(row$p5_percent),
          interview_workbook_value(row$p50_percent), interview_workbook_value(row$p95_percent))),
        note = "These are recorded probability percentiles, not Aspirational/Realistic counts or longitudinal sustained-control estimates.")
      for (row in deep$probability_estimates) recorded_validation <- c(recorded_validation,
        interview_workbook_validation_rows(row[c("validation_status", "validation_message")], paste("Probability", row$outcome)))
    }
    if (length(deep$remission_duration_estimates)) {
      blocks[[length(blocks) + 1L]] <- interview_workbook_block("Recorded remission duration percentiles (legacy question)",
        c("Percentile", "Response type", "Duration value", "Duration unit"),
        lapply(names(deep$remission_duration_estimates), function(percentile) {
          row <- deep$remission_duration_estimates[[percentile]]
          list(toupper(percentile), interview_workbook_value(row$type), interview_workbook_value(row$value), interview_workbook_value(row$unit))
        }))
      recorded_validation <- c(recorded_validation, interview_workbook_validation_rows(deep$remission_duration_validation, "Remission duration"))
    }
    if ("remission_duration_category" %in% names(product)) {
      retired_duration_choices <- c("Up to 1 year" = "le_1_year", "Less than 1 year" = "lt_1_year",
        "More than 1 to 3 years" = "gt_1_3_years", "More than 3 to 5 years" = "gt_3_5_years",
        "More than 5 years" = "gt_5_years", "More than 5 to 10 years" = "gt_5_10_years", "More than 10 years" = "gt_10_years",
        "Permanent" = "permanent", "Unable to judge" = "unable")
      blocks[[length(blocks) + 1L]] <- interview_workbook_answers(
        "Recorded expected ART-free viral-control duration (retired question)",
        list(list("Original duration category", interview_workbook_choice(product$remission_duration_category, retired_duration_choices))), supplemental = TRUE)
    }

    eligibility <- product$eligibility %||% list()
    eligibility_fields <- lapply(names(ELIGIBILITY_DOMAIN_LABELS), function(domain) list(
      ELIGIBILITY_DOMAIN_LABELS[[domain]], eligibility[[domain]]))
    blocks[[length(blocks) + 1L]] <- interview_workbook_answers("3.4 Biological Eligibility", eligibility_fields)
    if (length(product$biological_eligibility) || length(deep$conditions)) {
      legacy_fields <- list(list("Recorded eligibility selections", interview_workbook_choice(product$biological_eligibility, BIOLOGICAL_ELIGIBILITY_CHOICES)),
        list("Other eligibility restriction", product$biological_eligibility_other), list("Eligibility notes", product$biological_eligibility_notes))
      condition_labels <- c(open = "Additional conditions", target_population = "Target population", viral_suppression = "Viral suppression conditions",
        preconditioning = "Preconditioning", comorbidities = "Comorbidities", infrastructure = "Infrastructure conditions")
      for (field in intersect(names(condition_labels), names(deep$conditions))) legacy_fields[[length(legacy_fields) + 1L]] <- list(
        condition_labels[[field]], deep$conditions[[field]])
      blocks[[length(blocks) + 1L]] <- interview_workbook_answers("Recorded eligibility and conditions (legacy questions)", legacy_fields)
    }
    delivery <- product$delivery %||% list()
    blocks[[length(blocks) + 1L]] <- interview_workbook_answers("3.5 Delivery and Monitoring", list(
      list("Minimum delivery setting - select all that apply", interview_workbook_choice(delivery$minimum_setting, MINIMUM_SETTING_CHOICES)),
      list("Immediate post-administration monitoring", interview_workbook_choice(delivery$immediate_monitoring, IMMEDIATE_MONITORING_CHOICES)),
      list("Other immediate monitoring", delivery$immediate_monitoring_other),
      list("Long-term monitoring", interview_workbook_choice(delivery$long_term_monitoring, LONG_TERM_MONITORING_CHOICES)),
      list("Other long-term monitoring", delivery$long_term_monitoring_other)))
    if ("setting_label" %in% names(product)) blocks[[length(blocks) + 1L]] <- interview_workbook_answers(
      "Recorded delivery setting (legacy question)", list(list("Delivery setting", product$setting_label)))
    if (length(deep$monitoring_schedule)) {
      rows <- unlist(lapply(deep$monitoring_schedule, function(period) lapply(c("monitoring_tests", "frequency", "care_setting", "triggers_or_stopping_rule"),
        function(field) list(paste(interview_workbook_value(period$period_label), switch(field, monitoring_tests = "monitoring/tests",
          frequency = "frequency", care_setting = "care setting", triggers_or_stopping_rule = "triggers or stopping rule")),
          interview_workbook_value(period[[field]])))), recursive = FALSE)
      blocks[[length(blocks) + 1L]] <- interview_workbook_block("Recorded monitoring schedule (legacy questions)", c("Monitoring question", "Expert response"), rows)
    }
    regimen <- product$regimen %||% list()
    blocks[[length(blocks) + 1L]] <- interview_workbook_block("3.6 Regimen and Component Administration", c(
      "Component", "Administrations / doses / cycles / rounds", "Timing / frequency / schedule"),
      lapply(regimen$component_administrations %||% list(), function(item) list(
        paste(interview_workbook_value(item$component_code), interview_workbook_value(item$component_name)),
        interview_workbook_value(item$number), interview_workbook_value(item$administration_timing))))
    blocks[[length(blocks) + 1L]] <- interview_workbook_answers("Treatment-related healthcare encounters", list(
      list("Number of inpatient admissions", regimen$inpatient_admissions),
      list("Number of outpatient treatment visits", regimen$outpatient_visits)))
    retired_fields <- c(duration_value = "Total regimen duration (original value)", duration_unit = "Total regimen duration (original unit)",
                       inpatient_days = "Inpatient days (original question)")
    if (length(intersect(names(retired_fields), names(regimen)))) blocks[[length(blocks) + 1L]] <- interview_workbook_answers(
      "Recorded retired regimen questions", lapply(intersect(names(retired_fields), names(regimen)), function(field) list(
        retired_fields[[field]], regimen[[field]])), supplemental = TRUE)
    recorded_validation <- c(recorded_validation, interview_workbook_validation_rows(product$validation, "Product"))
    if (length(recorded_validation)) blocks[[length(blocks) + 1L]] <- interview_workbook_block(
      "Recorded validation", c("Validation", "Recorded message"), recorded_validation, supplemental = TRUE)
    sections[[name]] <- list(title = paste("Product", id), subtitle = subtitle, blocks = blocks)
  }
  closing <- data$closing %||% list()
  {
    closing_labels <- c(most_uncertain_or_changeable_judgments = "Q9. Judgments most uncertain or likely to change",
      missing_characteristics_or_model_inputs = "Q10. Missing product characteristics, assumptions, or model inputs",
      additional_comments_or_revisions = "Q11. Additional comments or revisions")
    fields <- lapply(names(closing_labels), function(field) list(closing_labels[[field]], closing[[field]]))
    extra <- setdiff(names(closing), names(closing_labels))
    for (field in extra) fields[[length(fields) + 1L]] <- list(paste("Additional recorded closing response:", gsub("_", " ", field)), closing[[field]])
    sections[["Closing"]] <- list(title = "Closing assessment", subtitle = subtitle,
      blocks = list(interview_workbook_answers("Final comments and revisions", fields)))
  }
  sections
}

# Ordered chunks fit below Excel's 32,767 UTF-16-unit cell limit, including text
# with supplementary Unicode characters. Concatenation reconstructs the source JSON.
interview_workbook_record_chunks <- function(data) {
  json <- as.character(jsonlite::toJSON(data, auto_unbox = TRUE, pretty = FALSE,
                                       na = "null", null = "null", digits = NA))
  starts <- seq.int(1L, max(1L, nchar(json, type = "chars")), by = 14000L)
  data.frame(Chunk = seq_along(starts), JSON = vapply(starts, function(start) substr(json, start, start + 13999L), character(1)),
             stringsAsFactors = FALSE)
}

write_interview_workbook <- function(data, path) {
  if (!requireNamespace("openxlsx", quietly = TRUE)) stop("Excel export requires the openxlsx package. Run install_packages.R first.", call. = FALSE)
  sections <- interview_workbook_sections(data)
  workbook <- openxlsx::createWorkbook(creator = "REALISE Product Workspace", title = "REALISE expert interview")
  title_style <- openxlsx::createStyle(fontName = "Arial", fontSize = 16, fontColour = "#173D66", textDecoration = "bold", valign = "center")
  subtitle_style <- openxlsx::createStyle(fontName = "Arial", fontSize = 11, fontColour = "#445A6A", wrapText = TRUE, valign = "top")
  section_style <- openxlsx::createStyle(fontName = "Arial", fontSize = 11, fontColour = "#FFFFFF", fgFill = "#167A78", textDecoration = "bold", wrapText = TRUE, valign = "center")
  header_style <- openxlsx::createStyle(fontName = "Arial", fontSize = 11, fontColour = "#173D66", fgFill = "#E8F0F5", textDecoration = "bold", wrapText = TRUE, valign = "center", border = "bottom", borderColour = "#BACDD8")
  body_style <- openxlsx::createStyle(fontName = "Arial", fontSize = 11, fontColour = "#253847", wrapText = TRUE, valign = "top", numFmt = "General")
  missing_style <- openxlsx::createStyle(fontName = "Arial", fontSize = 11, fontColour = "#71808A", textDecoration = "italic", wrapText = TRUE, valign = "top")
  text_chunks <- function(value, limit, width) {
    if (!is.character(value) || !nchar(value, type = "chars")) return(list(value))
    characters <- strsplit(value, "", fixed = TRUE)[[1]]
    chunks <- list()
    start <- 1L
    lines <- 1L
    column <- 0L
    for (index in seq_along(characters)) {
      newline <- identical(characters[[index]], "\n")
      next_lines <- lines + as.integer(newline || column >= width)
      if (index - start >= limit || next_lines > 20L) {
        chunks[[length(chunks) + 1L]] <- substr(value, start, index - 1L)
        start <- index
        lines <- 1L
        column <- 0L
      }
      if (newline) {
        lines <- lines + 1L
        column <- 0L
      } else {
        if (column >= width) {
          lines <- lines + 1L
          column <- 0L
        }
        column <- column + 1L
      }
    }
    chunks[[length(chunks) + 1L]] <- substr(value, start, nchar(value, type = "chars"))
    chunks
  }
  for (sheet in names(sections)) {
    section <- sections[[sheet]]
    openxlsx::addWorksheet(workbook, sheet, gridLines = FALSE, tabColour = if (sheet == "Section 2") "#167A78" else "#173D66")
    widths <- if (sheet == "Section 2") c(10, 30, 48, 20) else c(40, 22, 22, 24)
    openxlsx::setColWidths(workbook, sheet, cols = 1:4, widths = widths)
    openxlsx::writeData(workbook, sheet, section$title, startRow = 1L, startCol = 1L, colNames = FALSE)
    openxlsx::mergeCells(workbook, sheet, cols = 1:4, rows = 1L)
    openxlsx::addStyle(workbook, sheet, title_style, rows = 1L, cols = 1:4, gridExpand = TRUE)
    openxlsx::setRowHeights(workbook, sheet, rows = 1L, heights = 34)
    openxlsx::writeData(workbook, sheet, section$subtitle, startRow = 2L, startCol = 1L, colNames = FALSE)
    openxlsx::mergeCells(workbook, sheet, cols = 1:4, rows = 2L)
    openxlsx::addStyle(workbook, sheet, subtitle_style, rows = 2L, cols = 1:4, gridExpand = TRUE)
    openxlsx::setRowHeights(workbook, sheet, rows = 2L, heights = 24)
    openxlsx::freezePane(workbook, sheet, firstActiveRow = 4L)
    cursor <- 4L
    for (block in section$blocks) {
      block_start <- cursor
      openxlsx::writeData(workbook, sheet, block$title, startRow = cursor, startCol = 1L, colNames = FALSE)
      openxlsx::mergeCells(workbook, sheet, cols = 1:4, rows = cursor)
      openxlsx::addStyle(workbook, sheet, section_style, rows = cursor, cols = 1:4, gridExpand = TRUE)
      openxlsx::setRowHeights(workbook, sheet, rows = cursor, heights = if (nchar(block$title) > 100L) 42 else 28)
      cursor <- cursor + 1L
      if (!is.null(block$note)) {
        openxlsx::writeData(workbook, sheet, block$note, startRow = cursor, startCol = 1L, colNames = FALSE)
        openxlsx::mergeCells(workbook, sheet, cols = 1:4, rows = cursor)
        openxlsx::addStyle(workbook, sheet, subtitle_style, rows = cursor, cols = 1:4, gridExpand = TRUE)
        note_lines <- sum(pmax(1, ceiling(nchar(strsplit(block$note, "\n", fixed = TRUE)[[1]]) / (sum(widths) - 3))))
        openxlsx::setRowHeights(workbook, sheet, rows = cursor, heights = max(36, note_lines * 16 + 8))
        cursor <- cursor + 1L
      }
      question_response <- length(block$columns) == 2L
      section_two_answers <- question_response && identical(sheet, "Section 2")
      write_columns <- if (section_two_answers) c(1L, 3L) else seq_along(block$columns)
      response_width <- function(column) {
        if (section_two_answers) return(sum(widths[if (column == 1L) 1:2 else 3:4]))
        if (question_response && column == 2L) return(sum(widths[2:4]))
        widths[[column]]
      }
      for (column in seq_along(block$columns)) openxlsx::writeData(workbook, sheet, block$columns[[column]],
        startRow = cursor, startCol = write_columns[[column]], colNames = FALSE)
      if (section_two_answers) {
        openxlsx::mergeCells(workbook, sheet, cols = 1:2, rows = cursor)
        openxlsx::mergeCells(workbook, sheet, cols = 3:4, rows = cursor)
      } else if (question_response) openxlsx::mergeCells(workbook, sheet, cols = 2:4, rows = cursor)
      openxlsx::addStyle(workbook, sheet, header_style, rows = cursor, cols = 1:4, gridExpand = TRUE)
      header_lines <- vapply(seq_along(block$columns), function(column) {
        max(1, ceiling(nchar(block$columns[[column]]) / max(10, response_width(column) - 3)))
      }, numeric(1))
      openxlsx::setRowHeights(workbook, sheet, rows = cursor, heights = max(32, max(header_lines) * 16 + 8))
      cursor <- cursor + 1L
      if (isTRUE(block$empty)) {
        openxlsx::writeData(workbook, sheet, "Unanswered", startRow = cursor, startCol = 1L, colNames = FALSE)
        openxlsx::mergeCells(workbook, sheet, cols = 1:4, rows = cursor)
        openxlsx::addStyle(workbook, sheet, missing_style, rows = cursor, cols = 1:4, gridExpand = TRUE)
        openxlsx::setRowHeights(workbook, sheet, rows = cursor, heights = 28)
        cursor <- cursor + 1L
      }
      for (source_row in if (isTRUE(block$empty)) list() else block$rows) {
        parts <- lapply(seq_along(source_row), function(column) {
          width <- response_width(column)
          text_chunks(interview_workbook_value(source_row[[column]]),
            if (question_response && column == 2L) 1400L else 400L, max(10, width - 3))
        })
        count <- max(vapply(parts, length, integer(1)))
        for (part in seq_len(count)) {
          displayed <- lapply(parts, function(items) if (part <= length(items)) items[[part]] else "")
          if (part > 1L && identical(displayed[[1]], "")) displayed[[1]] <- "Continued"
          for (column in seq_along(displayed)) openxlsx::writeData(workbook, sheet, displayed[[column]],
            startRow = cursor, startCol = write_columns[[column]], colNames = FALSE)
          if (section_two_answers) {
            openxlsx::mergeCells(workbook, sheet, cols = 1:2, rows = cursor)
            openxlsx::mergeCells(workbook, sheet, cols = 3:4, rows = cursor)
          } else if (question_response) openxlsx::mergeCells(workbook, sheet, cols = 2:4, rows = cursor)
          openxlsx::addStyle(workbook, sheet, body_style, rows = cursor, cols = 1:4, gridExpand = TRUE)
          for (column in seq_along(displayed)) if (identical(displayed[[column]], "Unanswered")) openxlsx::addStyle(
            workbook, sheet, missing_style, rows = cursor, cols = if (section_two_answers) {
              if (column == 1L) 1:2 else 3:4
            } else if (question_response && column == 2L) 2:4 else column,
            gridExpand = TRUE, stack = TRUE)
          line_counts <- vapply(seq_along(displayed), function(column) {
            width <- response_width(column)
            lines <- strsplit(as.character(displayed[[column]]), "\n", fixed = TRUE)[[1]]
            max(1, sum(pmax(1, ceiling(nchar(lines) / max(10, width - 3)))))
          }, numeric(1))
          openxlsx::setRowHeights(workbook, sheet, rows = cursor, heights = min(400, max(28, max(line_counts) * 16 + 8)))
          cursor <- cursor + 1L
        }
      }
      if (isTRUE(block$supplemental) && cursor > block_start + 1L) openxlsx::groupRows(workbook, sheet,
        rows = seq.int(block_start + 1L, cursor - 1L), hidden = FALSE)
      cursor <- cursor + 1L
    }
  }
  openxlsx::addWorksheet(workbook, "Recorded data", visible = FALSE)
  openxlsx::writeData(workbook, "Recorded data", "Original source session JSON. Concatenate JSON chunks in Chunk order to reconstruct the source record.", startRow = 1L, colNames = FALSE)
  openxlsx::writeData(workbook, "Recorded data", interview_workbook_record_chunks(data), startRow = 3L)
  openxlsx::freezePane(workbook, "Recorded data", firstActiveRow = 4L)
  openxlsx::setColWidths(workbook, "Recorded data", cols = 1:2, widths = c(10, 100))
  # openxlsx prepopulates drawing/VML relationships even without drawings. This
  # exporter creates no drawing objects, so remove those unused targets before
  # serialization to keep the package valid for strict Open XML readers.
  workbook$worksheets_rels <- lapply(workbook$worksheets_rels, function(relationships) {
    relationships[!grepl('/(drawing|vmlDrawing)"', relationships)]
  })
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  openxlsx::saveWorkbook(workbook, path, overwrite = TRUE)
  invisible(normalizePath(path, winslash = "/", mustWork = TRUE))
}
