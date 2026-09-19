collect_custom_components <- function(input, maximum = 3L) {
  components <- vector("list", maximum)
  keep <- logical(maximum)

  for (index in seq_len(maximum)) {
    name <- clean_text(get_input(input, paste0("custom_component_name_", index), ""))[1]
    description <- clean_text(get_input(input, paste0("custom_component_description_", index), ""))[1]
    keep[[index]] <- nzchar(name) || nzchar(description)
    components[[index]] <- list(
      code = LETTERS[10L + index],
      component = name,
      scope = description,
      source = "expert_added"
    )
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

probability_outcomes_for_code <- function(outcome_code) {
  switch(
    clean_text(outcome_code)[1],
    E = "eradication",
    R = "remission",
    B = c("eradication", "remission"),
    U = character(0),
    character(0)
  )
}

collect_probability_estimates <- function(input, product_id, outcome_code) {
  outcomes <- probability_outcomes_for_code(outcome_code)
  lapply(outcomes, function(outcome) {
    prefix <- paste0("p", product_id, "_prob_", outcome, "_")
    p5 <- safe_number(get_input(input, paste0(prefix, "p5"), NA_real_))
    p50 <- safe_number(get_input(input, paste0(prefix, "p50"), NA_real_))
    p95 <- safe_number(get_input(input, paste0(prefix, "p95"), NA_real_))
    validation <- validate_probability_triplet(p5, p50, p95)

    list(
      product_id = product_id,
      outcome = outcome,
      p5_percent = p5,
      p50_percent = p50,
      p95_percent = p95,
      validation_status = validation$status,
      validation_message = validation$message
    )
  })
}

collect_duration_triplet <- function(input, product_id) {
  result <- setNames(vector("list", length(PERCENTILES)), PERCENTILES)
  for (percentile in PERCENTILES) {
    prefix <- paste0("p", product_id, "_duration_", percentile, "_")
    result[[percentile]] <- list(
      type = clean_text(get_input(input, paste0(prefix, "type"), ""))[1],
      value = safe_number(get_input(input, paste0(prefix, "value"), NA_real_)),
      unit = clean_text(get_input(input, paste0(prefix, "unit"), "months"))[1]
    )
  }
  result
}

collect_conditions <- function(input, product_id) {
  values <- lapply(unname(CONDITION_FIELDS), function(field) {
    clean_text(get_input(input, paste0("p", product_id, "_condition_", field), ""))[1]
  })
  names(values) <- unname(CONDITION_FIELDS)
  values
}

collect_outcome_definition <- function(input, product_id) {
  list(
    assessment_point_value = safe_number(
      get_input(input, paste0("p", product_id, "_assessment_point_value"), NA_real_)
    ),
    assessment_point_unit = clean_text(
      get_input(input, paste0("p", product_id, "_assessment_point_unit"), "months")
    )[1],
    remission_success_type = clean_text(
      get_input(input, paste0("p", product_id, "_remission_success_type"), "")
    )[1],
    remission_success_duration_value = safe_number(
      get_input(input, paste0("p", product_id, "_remission_success_duration_value"), NA_real_)
    ),
    remission_success_duration_unit = clean_text(
      get_input(input, paste0("p", product_id, "_remission_success_duration_unit"), "months")
    )[1],
    remission_hiv_rna_threshold_text = clean_text(
      get_input(input, paste0("p", product_id, "_remission_threshold"), "")
    )[1],
    eradication_observable_criterion = clean_text(
      get_input(input, paste0("p", product_id, "_eradication_criterion"), "")
    )[1]
  )
}

collect_monitoring_schedule <- function(input, product_id) {
  rows <- vector("list", nrow(MONITORING_PERIODS))
  for (row_index in seq_len(nrow(MONITORING_PERIODS))) {
    period_key <- MONITORING_PERIODS$key[[row_index]]
    prefix <- paste0("p", product_id, "_mon_", period_key, "_")
    rows[[row_index]] <- list(
      period_key = period_key,
      period_label = MONITORING_PERIODS$label[[row_index]],
      monitoring_tests = clean_text(get_input(input, paste0(prefix, "tests"), ""))[1],
      frequency = clean_text(get_input(input, paste0(prefix, "frequency"), ""))[1],
      care_setting = clean_text(get_input(input, paste0(prefix, "setting"), ""))[1],
      triggers_or_stopping_rule = clean_text(get_input(input, paste0(prefix, "triggers"), ""))[1]
    )
  }
  rows
}

collect_product <- function(input, product_id) {
  outcome_code <- clean_text(get_input(input, paste0("product_outcome_", product_id), ""))[1]
  prioritized <- isTRUE(get_input(input, paste0("product_priority_", product_id), FALSE))

  product <- list(
    product_id = product_id,
    short_label = clean_text(get_input(input, paste0("product_label_", product_id), ""))[1],
    component_codes = as.character(
      get_input(input, paste0("product_components_", product_id), character(0))
    ),
    outcome_code = outcome_code,
    outcome_label = choice_label(outcome_code, OUTCOME_CHOICES),
    availability_code = clean_text(
      get_input(input, paste0("product_availability_", product_id), "")
    )[1],
    availability_label = choice_label(
      get_input(input, paste0("product_availability_", product_id), ""),
      AVAILABILITY_CHOICES
    ),
    setting_code = clean_text(get_input(input, paste0("product_setting_", product_id), ""))[1],
    setting_label = choice_label(
      get_input(input, paste0("product_setting_", product_id), ""),
      SETTING_CHOICES
    ),
    prioritized = prioritized
  )

  if (prioritized) {
    duration_triplet <- collect_duration_triplet(input, product_id)
    product$deep_dive <- list(
      conditions = collect_conditions(input, product_id),
      outcome_definition = collect_outcome_definition(input, product_id),
      probability_estimates = collect_probability_estimates(input, product_id, outcome_code),
      remission_duration_estimates = duration_triplet,
      remission_duration_validation = validate_duration_triplet(duration_triplet),
      expected_rebound_pattern = clean_text(
        get_input(input, paste0("p", product_id, "_rebound_pattern"), "")
      )[1],
      assumptions_after_monitoring_stops = clean_text(
        get_input(input, paste0("p", product_id, "_monitoring_stops"), "")
      )[1],
      monitoring_domains = as.character(
        get_input(input, paste0("p", product_id, "_monitoring_domains"), character(0))
      ),
      monitoring_other = clean_text(
        get_input(input, paste0("p", product_id, "_monitoring_other"), "")
      )[1],
      monitoring_schedule = collect_monitoring_schedule(input, product_id)
    )
  } else {
    product$deep_dive <- NULL
  }

  product
}

assemble_session_data <- function(input, n_products, started_at, config = APP_CONFIG,
                                  identity = NULL) {
  n_products <- max(1L, min(as.integer(n_products), config$maximum_product_count))
  products <- lapply(seq_len(n_products), function(product_id) collect_product(input, product_id))

  result <- list(
    metadata = list(
      schema_version = config$schema_version,
      app_version = config$app_version,
      instrument_version = config$instrument_version,
      session_code = clean_text(get_input(input, "session_code", ""))[1],
      interview_date = as.character(get_input(input, "interview_date", Sys.Date()))[1],
      facilitator_initials = clean_text(get_input(input, "facilitator_initials", ""))[1],
      facilitator_id = clean_text(get_input(input, "facilitator_initials", ""))[1],
      session_started_at_utc = started_at,
      last_updated_at_utc = format_utc(),
      product_count = n_products
    ),
    expert_profile = list(
      expertise_areas = as.character(get_input(input, "expertise_applies", character(0))),
      primary_expertise_areas = as.character(get_input(input, "expertise_primary", character(0))),
      other_expertise = clean_text(get_input(input, "expertise_other", ""))[1],
      years_cure_related_experience = safe_number(get_input(input, "years_experience", NA_real_)),
      countries_or_regions = clean_text(get_input(input, "regions_worked", ""))[1],
      component_expertise = as.character(get_input(input, "component_expertise", character(0))),
      other_component_expertise = clean_text(
        get_input(input, "other_component_expertise", "")
      )[1]
    ),
    component_review = list(
      missing_components_response = clean_text(
        get_input(input, "missing_components", "")
      )[1],
      expert_added_components = collect_custom_components(input),
      component_refinements = collect_component_refinements(input)
    ),
    products = products,
    closing = list(
      most_uncertain_or_changeable_judgments = clean_text(
        get_input(input, "closing_uncertain", "")
      )[1],
      missing_characteristics_or_model_inputs = clean_text(
        get_input(input, "closing_missing", "")
      )[1],
      additional_comments_or_revisions = clean_text(
        get_input(input, "closing_other", "")
      )[1]
    )
  )
  if (is.null(identity)) {
    identity <- new_session_identity()
    identity$session_started_at_utc <- started_at
  }
  # Stable identity comes from the server, never regenerated on each keystroke.
  result$metadata <- utils::modifyList(result$metadata, identity)
  result$metadata$r_version <- as.character(getRversion())
  result$metadata$baseline_id <- "R-4.6.1-2026-09-18"
  result$workspace <- list(n_products = n_products, inputs = capture_inputs(input))
  # The input snapshot is for exact recovery; canonical data excludes inapplicable fields.
  for (i in seq_along(result$products)) {
    product <- result$products[[i]]
    if (is.null(product$deep_dive)) next
    definition <- product$deep_dive$outcome_definition
    if (!product$outcome_code %in% c("R", "B", "U")) {
      definition$remission_success_type <- ""
      definition$remission_success_duration_value <- NA_real_
      definition$remission_success_duration_unit <- ""
      definition$remission_hiv_rna_threshold_text <- ""
    }
    if (!product$outcome_code %in% c("E", "B", "U")) definition$eradication_observable_criterion <- ""
    if (definition$remission_success_type != "numeric") definition$remission_success_duration_value <- NA_real_
    product$deep_dive$outcome_definition <- definition
    if (!product$outcome_code %in% c("R", "B")) {
      product$deep_dive$remission_duration_estimates <- NULL
      product$deep_dive$remission_duration_validation <- NULL
      product$deep_dive$expected_rebound_pattern <- ""
      product$deep_dive$assumptions_after_monitoring_stops <- ""
    } else {
      for (q in PERCENTILES) if (product$deep_dive$remission_duration_estimates[[q]]$type != "numeric")
        product$deep_dive$remission_duration_estimates[[q]]$value <- NA_real_
    }
    result$products[[i]] <- product
  }
  result
}

validate_session_data <- function(data, config = APP_CONFIG) {
  errors <- character(0)
  warnings <- character(0)

  if (!nonempty(data$metadata$session_code)) {
    errors <- c(errors, "Enter a coded session identifier before saving or exporting.")
  }
  if (!nonempty(data$metadata$facilitator_id)) errors <- c(errors, "Enter an assigned facilitator ID.")

  applies <- data$expert_profile$expertise_areas
  primary <- data$expert_profile$primary_expertise_areas
  if (length(applies) == 0L) {
    warnings <- c(warnings, "No area of expertise has been selected.")
  }
  if (length(setdiff(primary, applies)) > 0L) {
    errors <- c(errors, "Every primary expertise area must also be selected under areas that apply.")
  }
  experience <- data$expert_profile$years_cure_related_experience
  if (!is.na(experience) && (!is.finite(experience) || experience < 0)) {
    errors <- c(errors, "Years of experience cannot be negative.")
  }
  if (!data$component_review$missing_components_response %in%
      c("yes", "no", "not_sure", "do_not_know")) {
    warnings <- c(warnings, "The missing-components question has not been answered.")
  }

  if (length(data$products) < config$minimum_product_target) {
    warnings <- c(
      warnings,
      paste0(
        "The instrument aims for at least ", config$minimum_product_target,
        " products; only ", length(data$products), " are active."
      )
    )
  }

  prioritized <- vapply(data$products, function(product) isTRUE(product$prioritized), logical(1))
  priority_count <- sum(prioritized)
  if (priority_count == 0L) {
    warnings <- c(warnings, "No product has been prioritized for detailed assessment.")
  }
  if (priority_count > config$maximum_prioritized_products) {
    errors <- c(
      errors,
      paste0(
        "No more than ", config$maximum_prioritized_products,
        " products may be prioritized for detailed assessment."
      )
    )
  }

  for (product in data$products) {
    prefix <- paste0("Product ", product$product_id, ": ")
    if (!nonempty(product$short_label)) {
      errors <- c(errors, paste0(prefix, "short label is missing."))
    }
    if (length(product$component_codes) == 0L) {
      errors <- c(errors, paste0(prefix, "select at least one component."))
    }
    known_components <- c(COMPONENT_LIBRARY$code,
                          vapply(data$component_review$expert_added_components, function(x) x$code, character(1)))
    if (length(setdiff(product$component_codes, known_components)))
      errors <- c(errors, paste0(prefix, "selected component has no current definition."))
    if (!product$outcome_code %in% unname(OUTCOME_CHOICES)) {
      warnings <- c(warnings, paste0(prefix, "intended outcome is missing."))
    }
    if (!product$availability_code %in% unname(AVAILABILITY_CHOICES)) {
      warnings <- c(warnings, paste0(prefix, "clinical availability judgment is missing."))
    }
    if (!product$setting_code %in% unname(SETTING_CHOICES)) {
      warnings <- c(warnings, paste0(prefix, "assumed healthcare setting is missing."))
    }

    if (!isTRUE(product$prioritized) || is.null(product$deep_dive)) {
      next
    }

    for (estimate in product$deep_dive$probability_estimates) {
      if (estimate$validation_status == "invalid") {
        errors <- c(
          errors,
          paste0(prefix, estimate$outcome, " probability estimates are incoherent or out of range.")
        )
      } else if (estimate$validation_status %in% c("incomplete", "missing")) {
        warnings <- c(
          warnings,
          paste0(prefix, estimate$outcome, " probability estimates are incomplete.")
        )
      }
    }

    if (product$outcome_code %in% c("R", "B")) {
      duration_status <- product$deep_dive$remission_duration_validation$status
      if (duration_status == "invalid") {
        errors <- c(errors, paste0(prefix, "remission duration percentiles are incoherent."))
      } else if (duration_status %in% c("incomplete", "missing")) {
        warnings <- c(warnings, paste0(prefix, "remission duration percentiles are incomplete."))
      }
    }

    definition <- product$deep_dive$outcome_definition
    assessment <- safe_number(definition$assessment_point_value)
    if (is.na(assessment)) warnings <- c(warnings, paste0(prefix, "assessment point is missing."))
    if (!is.na(assessment) && (!is.finite(assessment) || assessment < 0))
      errors <- c(errors, paste0(prefix, "assessment point must be finite and nonnegative."))
    if (product$outcome_code %in% c("R", "B")) {
      if (!nonempty(definition$remission_success_type) || !nonempty(definition$remission_hiv_rna_threshold_text))
        warnings <- c(warnings, paste0(prefix, "remission success definition is incomplete."))
      if (identical(definition$remission_success_type, "numeric")) {
        duration <- safe_number(definition$remission_success_duration_value)
        if (is.na(duration)) warnings <- c(warnings, paste0(prefix, "remission success duration is missing."))
        else if (!is.finite(duration) || duration < 0) errors <- c(errors, paste0(prefix, "invalid remission success duration."))
      }
    }
    if (product$outcome_code %in% c("E", "B") && !nonempty(definition$eradication_observable_criterion))
      warnings <- c(warnings, paste0(prefix, "eradication criterion is missing."))

    monitoring_domains <- product$deep_dive$monitoring_domains
    if (length(monitoring_domains) == 0L) warnings <- c(warnings, paste0(prefix, "monitoring domains are missing."))
    if ("unable" %in% monitoring_domains && length(monitoring_domains) > 1L) {
      errors <- c(
        errors,
        paste0(prefix, "'Unable to judge' cannot be combined with specific monitoring domains.")
      )
    }
    if ("other" %in% monitoring_domains && !nonempty(product$deep_dive$monitoring_other)) {
      warnings <- c(warnings, paste0(prefix, "specify the other monitoring domain."))
    }
  }

  status <- if (length(errors) > 0L) {
    "errors"
  } else if (length(warnings) > 0L) {
    "warnings"
  } else {
    "ready"
  }

  list(
    status = status,
    errors = unique(errors),
    warnings = unique(warnings),
    error_count = length(unique(errors)),
    warning_count = length(unique(warnings))
  )
}

session_to_tables <- function(data) {
  session_table <- data.frame(
    schema_version = data$metadata$schema_version,
    app_version = data$metadata$app_version,
    session_code = data$metadata$session_code,
    interview_date = data$metadata$interview_date,
    facilitator_initials = data$metadata$facilitator_initials,
    session_started_at_utc = data$metadata$session_started_at_utc,
    last_updated_at_utc = data$metadata$last_updated_at_utc,
    expertise_areas = collapse_values(data$expert_profile$expertise_areas),
    primary_expertise_areas = collapse_values(data$expert_profile$primary_expertise_areas),
    other_expertise = data$expert_profile$other_expertise,
    years_cure_related_experience = data$expert_profile$years_cure_related_experience,
    countries_or_regions = data$expert_profile$countries_or_regions,
    component_expertise = collapse_values(data$expert_profile$component_expertise),
    other_component_expertise = data$expert_profile$other_component_expertise,
    missing_components_response = data$component_review$missing_components_response,
    stringsAsFactors = FALSE
  )

  added_rows <- lapply(data$component_review$expert_added_components, function(component) {
    list(
      record_type = "expert_added",
      component_code_or_name = component$code,
      component_label = component$component,
      description_or_recommendation = component$scope
    )
  })
  refinement_rows <- lapply(data$component_review$component_refinements, function(item) {
    list(
      record_type = "refinement",
      component_code_or_name = item$component,
      component_label = item$component,
      description_or_recommendation = item$recommendation
    )
  })
  component_review_table <- bind_rows_base(
    c(added_rows, refinement_rows),
    c("record_type", "component_code_or_name", "component_label", "description_or_recommendation")
  )

  product_rows <- lapply(data$products, function(product) {
    list(
      session_code = data$metadata$session_code,
      product_id = product$product_id,
      short_label = product$short_label,
      component_codes = collapse_values(product$component_codes),
      outcome_code = product$outcome_code,
      outcome_label = product$outcome_label,
      availability_code = product$availability_code,
      availability_label = product$availability_label,
      setting_code = product$setting_code,
      setting_label = product$setting_label,
      prioritized = product$prioritized
    )
  })
  products_table <- bind_rows_base(
    product_rows,
    c(
      "session_code", "product_id", "short_label", "component_codes", "outcome_code",
      "outcome_label", "availability_code", "availability_label", "setting_code",
      "setting_label", "prioritized"
    )
  )

  condition_rows <- list()
  definition_rows <- list()
  probability_rows <- list()
  duration_rows <- list()
  rebound_rows <- list()
  monitoring_domain_rows <- list()
  monitoring_schedule_rows <- list()

  for (product in data$products) {
    if (!isTRUE(product$prioritized) || is.null(product$deep_dive)) {
      next
    }
    product_id <- product$product_id
    product_label <- product$short_label

    for (field in names(product$deep_dive$conditions)) {
      condition_rows[[length(condition_rows) + 1L]] <- list(
        product_id = product_id,
        product_label = product_label,
        condition_key = field,
        expert_judgment = product$deep_dive$conditions[[field]]
      )
    }

    definition <- product$deep_dive$outcome_definition
    definition_rows[[length(definition_rows) + 1L]] <- list(
      product_id = product_id,
      product_label = product_label,
      assessment_point_value = definition$assessment_point_value,
      assessment_point_unit = definition$assessment_point_unit,
      remission_success_type = definition$remission_success_type,
      remission_success_duration_value = definition$remission_success_duration_value,
      remission_success_duration_unit = definition$remission_success_duration_unit,
      remission_hiv_rna_threshold_text = definition$remission_hiv_rna_threshold_text,
      eradication_observable_criterion = definition$eradication_observable_criterion
    )

    for (estimate in product$deep_dive$probability_estimates) {
      probability_rows[[length(probability_rows) + 1L]] <- list(
        product_id = product_id,
        product_label = product_label,
        outcome = estimate$outcome,
        p5_percent = estimate$p5_percent,
        p50_percent = estimate$p50_percent,
        p95_percent = estimate$p95_percent,
        validation_status = estimate$validation_status,
        validation_message = estimate$validation_message
      )
    }

    if (product$outcome_code %in% c("R", "B")) {
      for (percentile in names(product$deep_dive$remission_duration_estimates)) {
        estimate <- product$deep_dive$remission_duration_estimates[[percentile]]
        duration_rows[[length(duration_rows) + 1L]] <- list(
          product_id = product_id,
          product_label = product_label,
          percentile = percentile,
          estimate_type = estimate$type,
          value = estimate$value,
          unit = estimate$unit,
          normalized_months = duration_to_months(estimate$value, estimate$unit, estimate$type),
          triplet_validation_status = product$deep_dive$remission_duration_validation$status
        )
      }

      rebound_rows[[length(rebound_rows) + 1L]] <- list(
        product_id = product_id,
        product_label = product_label,
        expected_rebound_pattern = product$deep_dive$expected_rebound_pattern,
        assumptions_after_monitoring_stops = product$deep_dive$assumptions_after_monitoring_stops
      )
    }

    for (domain in product$deep_dive$monitoring_domains) {
      monitoring_domain_rows[[length(monitoring_domain_rows) + 1L]] <- list(
        product_id = product_id,
        product_label = product_label,
        monitoring_domain = domain,
        other_specification = if (domain == "other") product$deep_dive$monitoring_other else ""
      )
    }

    for (schedule_row in product$deep_dive$monitoring_schedule) {
      monitoring_schedule_rows[[length(monitoring_schedule_rows) + 1L]] <- c(
        list(product_id = product_id, product_label = product_label),
        schedule_row
      )
    }
  }

  closing_table <- data.frame(
    session_code = data$metadata$session_code,
    most_uncertain_or_changeable_judgments = data$closing$most_uncertain_or_changeable_judgments,
    missing_characteristics_or_model_inputs = data$closing$missing_characteristics_or_model_inputs,
    additional_comments_or_revisions = data$closing$additional_comments_or_revisions,
    stringsAsFactors = FALSE
  )

  tables <- list(
    session = session_table,
    component_review = component_review_table,
    products = products_table,
    conditions = bind_rows_base(
      condition_rows,
      c("product_id", "product_label", "condition_key", "expert_judgment")
    ),
    outcome_definitions = bind_rows_base(
      definition_rows,
      c(
        "product_id", "product_label", "assessment_point_value", "assessment_point_unit",
        "remission_success_type", "remission_success_duration_value",
        "remission_success_duration_unit", "remission_hiv_rna_threshold_text",
        "eradication_observable_criterion"
      )
    ),
    probability_estimates = bind_rows_base(
      probability_rows,
      c(
        "product_id", "product_label", "outcome", "p5_percent", "p50_percent",
        "p95_percent", "validation_status", "validation_message"
      )
    ),
    remission_duration_estimates = bind_rows_base(
      duration_rows,
      c(
        "product_id", "product_label", "percentile", "estimate_type", "value", "unit",
        "normalized_months", "triplet_validation_status"
      )
    ),
    rebound_and_disengagement = bind_rows_base(
      rebound_rows,
      c(
        "product_id", "product_label", "expected_rebound_pattern",
        "assumptions_after_monitoring_stops"
      )
    ),
    monitoring_domains = bind_rows_base(
      monitoring_domain_rows,
      c("product_id", "product_label", "monitoring_domain", "other_specification")
    ),
    monitoring_schedule = bind_rows_base(
      monitoring_schedule_rows,
      c(
        "product_id", "product_label", "period_key", "period_label", "monitoring_tests",
        "frequency", "care_setting", "triggers_or_stopping_rule"
      )
    ),
    closing = closing_table
  )
  metadata_fields <- c("session_uuid", "session_code", "facilitator_id", "interview_date",
                       "app_version", "instrument_version", "schema_version", "save_revision",
                       "save_id", "parent_save_id", "record_status", "saved_at_utc", "revision_reason",
                       "finalization_note", "baseline_id", "r_version")
  lapply(tables, function(table) {
    for (field in metadata_fields) table[[field]] <- rep(data$metadata[[field]] %||% "", nrow(table))
    table[c(metadata_fields, setdiff(names(table), metadata_fields))]
  })
}
