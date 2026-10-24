`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0L) y else x
}

get_input <- function(input, id, default = NULL) {
  value <- input[[id]]
  if (is.null(value) || length(value) == 0L) default else value
}

clean_text <- function(x) {
  x <- as.character(x %||% "")
  x[is.na(x)] <- ""
  trimws(x)
}

nonempty <- function(x) {
  nzchar(clean_text(x))
}

safe_number <- function(x) {
  if (is.null(x) || length(x) == 0L) {
    return(NA_real_)
  }
  x <- x[[1]]
  if (is.na(x) || identical(x, "")) {
    return(NA_real_)
  }
  suppressWarnings(as.numeric(x))
}

safe_integer <- function(x) {
  value <- safe_number(x)
  if (is.na(value)) NA_integer_ else as.integer(value)
}

is_unanswered_estimate <- function(value) {
  is.null(value) || !length(value) ||
    (length(value) == 1L && (is.na(value) || identical(value, "")))
}

valid_estimate_shape <- function(value) {
  is.numeric(value) && !is.complex(value) && length(value) == 1L && is.null(dim(value))
}

estimate_number <- function(value) {
  if (valid_estimate_shape(value)) as.numeric(value) else NA_real_
}

is_percentile_schema <- function(schema) {
  clean_text(schema)[1] %in% c("2.4.0", "2.5.0")
}

is_scenario_response_schema <- function(schema) identical(clean_text(schema)[1], "2.5.0")

unanswered_scenario_response <- function() list(type = "unanswered", value = NULL, category = NULL)

is_scenario_triplet <- function(triplet) {
  is.list(triplet) && !is.null(names(triplet)) && !anyDuplicated(names(triplet)) &&
    setequal(names(triplet), SCENARIO_RESPONSE_KEYS)
}

scenario_response_input_ids <- function(product_id) {
  unlist(lapply(names(SCENARIO_RESPONSE_QUESTIONS), function(question)
    paste0("p", product_id, "_", question, "_", SCENARIO_RESPONSE_KEYS)), use.names = FALSE)
}

validate_scenario_response <- function(response, question) {
  definition <- SCENARIO_RESPONSE_QUESTIONS[[question]]
  if (is.null(definition)) return("Unknown scenario question.")
  if (is.null(response)) return(character(0))
  if (!is.list(response) || is.null(names(response)) || anyDuplicated(names(response)) ||
      !setequal(names(response), c("type", "value", "category"))) return("Response must be a typed scenario object.")
  type <- response$type
  if (!is.character(type) || length(type) != 1L || is.na(type) ||
      !type %in% c("numeric", "category", "unanswered")) return("Response type is invalid.")
  missing <- function(value) is.null(value)
  if (type == "unanswered") {
    if (!missing(response$value) || !missing(response$category)) return("An unanswered response cannot contain a value or category.")
  } else if (type == "numeric") {
    value <- response$value
    if (!missing(response$category)) return("Numeric and category responses must be mutually exclusive.")
    if (!valid_estimate_shape(value) || !is.finite(value) || value != floor(value) ||
        (!isTRUE(definition$zero) || value != 0) && (value < definition$min || value > definition$max))
      return("Numeric response must be a whole number within the question's allowed range.")
  } else {
    category <- response$category
    if (!missing(response$value)) return("Numeric and category responses must be mutually exclusive.")
    if (!is.character(category) || length(category) != 1L || is.na(category) ||
        !category %in% names(definition$categories)) return("Response category is invalid for this question.")
  }
  character(0)
}

collect_scenario_responses <- function(input, product_id, question) {
  setNames(lapply(SCENARIO_RESPONSE_KEYS, function(scenario) {
    get_input(input, paste0("p", product_id, "_", question, "_", scenario), unanswered_scenario_response())
  }), SCENARIO_RESPONSE_KEYS)
}

product_scenario_responses <- function(product, question) {
  switch(question, art_free_control_length = product$art_free_control_length,
    followup_frequency = product$delivery$followup_frequency,
    treatment_duration = product$regimen$treatment_duration,
    inpatient_admissions = product$regimen$inpatient_admissions,
    outpatient_visits = product$regimen$outpatient_visits)
}

scenario_response_label <- function(response, question) {
  if (length(validate_scenario_response(response, question))) return("Invalid response (retained in source data)")
  if (is.null(response) || identical(response$type, "unanswered")) return("Unanswered")
  definition <- SCENARIO_RESPONSE_QUESTIONS[[question]]
  if (identical(response$type, "category")) return(unname(definition$categories[[response$category]]))
  paste(response$value, definition$unit)
}

scenario_triplet_label <- function(triplet, question) {
  paste(vapply(SCENARIO_RESPONSE_KEYS, function(scenario) paste0(SCENARIO_RESPONSE_LABELS[[scenario]], ": ",
    scenario_response_label(triplet[[scenario]], question)), character(1)), collapse = "; ")
}

scenario_response_rows <- function(data) {
  rows <- list()
  schema <- clean_text(data$metadata$schema_version)[1]
  if (is_scenario_response_schema(schema)) for (product in data$products %||% list()) {
    for (question in names(SCENARIO_RESPONSE_QUESTIONS)) {
      if (question == "art_free_control_length" && !identical(product$outcome_code, "R")) next
      definition <- SCENARIO_RESPONSE_QUESTIONS[[question]]
      triplet <- product_scenario_responses(product, question)
      for (scenario in SCENARIO_RESPONSE_KEYS) {
        response <- if (is.null(triplet)) unanswered_scenario_response() else if (is_scenario_triplet(triplet))
          triplet[[scenario]] %||% unanswered_scenario_response() else list(type = "invalid", value = NULL, category = NULL)
        invalid <- length(validate_scenario_response(response, question)) > 0L
        numeric <- !invalid && identical(response$type, "numeric")
        category <- !invalid && identical(response$type, "category")
        rows[[length(rows) + 1L]] <- list(session_code = data$metadata$session_code, product_id = product$product_id,
          question_id = definition$question_id, subsection = definition$subsection, scenario = scenario,
          unit = definition$unit, response_type = if (invalid) "invalid" else response$type,
          response_value = if (numeric) response$value else NA_real_,
          category = if (category) response$category else NA_character_,
          category_label = if (category) unname(definition$categories[[response$category]]) else NA_character_,
          response_status = if (invalid) "invalid" else if (identical(response$type, "unanswered")) "unanswered" else "recorded",
          source_schema_version = schema, is_historical = FALSE)
      }
    }
  }
  bind_rows_base(rows, c("session_code", "product_id", "question_id", "subsection", "scenario", "unit", "response_type",
    "response_value", "category", "category_label", "response_status", "source_schema_version", "is_historical"))
}

# Reject foreign nested archive links before a record can enter an active
# interview or be relabelled with the current session/product export keys.
assert_session_archive_identity <- function(data) {
  session_code <- data$metadata$session_code
  check_record <- function(record, product_id) {
    if (!is.list(record)) return(invisible(NULL))
    recorded_session <- record$session_code
    if (length(recorded_session) && any(nonempty(unlist(recorded_session, use.names = FALSE))) &&
        !identical(as.character(recorded_session), as.character(session_code))) {
      stop("A product record belongs to a different interview session.", call. = FALSE)
    }
    recorded_product <- record$product_id
    if (length(recorded_product) && any(nonempty(unlist(recorded_product, use.names = FALSE))) &&
        !identical(as.character(recorded_product), as.character(product_id))) {
      stop("A nested record belongs to a different product.", call. = FALSE)
    }
    for (item in record) if (is.list(item)) check_record(item, product_id)
    invisible(NULL)
  }
  for (product in data$products %||% list()) check_record(product, product$product_id)
  invisible(TRUE)
}

validate_scenario_values <- function(values, whole_numbers = TRUE) {
  missing <- vapply(values, is_unanswered_estimate, logical(1))
  numbers <- vapply(values, estimate_number, numeric(1))
  invalid <- !missing & (!vapply(values, valid_estimate_shape, logical(1)) | !is.finite(numbers) | numbers < 0 | numbers > 100 | (whole_numbers & numbers != floor(numbers)))
  errors <- if (any(invalid)) paste0(names(values)[invalid], if (whole_numbers) ": enter a whole number from 0 to 100." else ": enter a percentage from 0 to 100.") else character(0)
  off_increment <- !missing & !invalid & numbers %% 5 != 0
  increment_warnings <- if (any(off_increment)) paste0(
    names(values)[off_increment], ": ", numbers[off_increment],
    " is not a multiple of 5. The saved response is retained unchanged; new slider responses use increments of 5."
  ) else character(0)
  list(values = numbers, missing = missing, invalid = invalid, errors = errors,
       increment_warnings = increment_warnings)
}

scenario_validation_result <- function(checked, warnings, coherent_message) {
  warnings <- c(warnings, checked$increment_warnings)
  status <- if (length(checked$errors)) "invalid" else if (length(warnings)) "warnings" else
    if (all(checked$missing)) "missing" else if (any(checked$missing)) "incomplete" else "valid"
  if (all(checked$missing)) warnings <- c(warnings, "No estimates entered.")
  else if (any(checked$missing)) warnings <- c(warnings, "Some estimates remain unanswered.")
  messages <- c(checked$errors, warnings)
  list(status = status, message = if (length(messages)) paste(messages, collapse = " ") else coherent_message,
       errors = checked$errors, warnings = warnings, values = checked$values)
}

percentile_order_warnings <- function(checked, ids, context) {
  usable <- !checked$missing[ids] & !checked$invalid[ids]
  observed <- checked$values[ids][usable]
  if (length(observed) > 1L && any(diff(observed) < 0)) {
    paste0(if (nzchar(context)) paste0(context, ": ") else "", "expected P20 <= P50 <= P80; please review these judgments.")
  } else character(0)
}

validate_initial_success <- function(initial) {
  values <- setNames(lapply(ESTIMATE_PERCENTILES, function(percentile) initial[[percentile]]), ESTIMATE_PERCENTILES)
  checked <- validate_scenario_values(values)
  warnings <- percentile_order_warnings(checked, ESTIMATE_PERCENTILES, "")
  scenario_validation_result(checked, warnings, "Initial-success percentiles are coherent.")
}

validate_durability_percentiles <- function(rows, whole_numbers, increasing, context) {
  values <- list()
  for (year in DURABILITY_YEARS) {
    matches <- which(vapply(rows, function(row) identical(safe_number(row$followup_years), as.numeric(year)), logical(1)))
    row <- if (length(matches)) rows[[matches[[1]]]] else list()
    for (percentile in ESTIMATE_PERCENTILES) values[paste0(year, "_", percentile)] <- list(row[[percentile]])
  }
  checked <- validate_scenario_values(values, whole_numbers = whole_numbers)
  warnings <- character(0)
  for (percentile in ESTIMATE_PERCENTILES) {
    ids <- paste0(DURABILITY_YEARS, "_", percentile)
    usable <- !checked$missing[ids] & !checked$invalid[ids]
    observed <- checked$values[ids][usable]
    if (length(observed) > 1L && any(if (increasing) diff(observed) < 0 else diff(observed) > 0)) {
      warnings <- c(warnings, paste0(context, ": ", toupper(percentile), " estimates ",
        if (increasing) "decrease" else "increase", " with longer follow-up; please review."))
    }
  }
  for (year in DURABILITY_YEARS) warnings <- c(warnings, percentile_order_warnings(checked,
    paste0(year, "_", ESTIMATE_PERCENTILES), paste0(context, " at ", year, " year(s)")))
  scenario_validation_result(checked, warnings, paste0(context, " percentiles are coherent."))
}

validate_conditional_failure <- function(failure) {
  validate_durability_percentiles(failure, whole_numbers = TRUE, increasing = TRUE,
    context = "Conditional cumulative failure")
}

sustained_control_denominator <- function(value) {
  number <- estimate_number(value)
  status <- if (is_unanswered_estimate(value)) "required" else
    if (is.na(number) || !is.finite(number) || number < 0 || number > 100 || number != floor(number)) "invalid" else
      if (number == 0) "undefined" else "valid"
  message <- switch(status,
    required = "A P50 initial-success estimate in Section 3.2.2 is required for sustained-control percentages.",
    undefined = "Sustained-control percentages are undefined when the P50 initial-success estimate is zero.",
    invalid = "The P50 initial-success denominator must be a whole number from 1 to 100.",
    valid = "")
  list(value = number, status = status, message = message)
}

sustained_control_measurement <- function(denominator) {
  checked <- sustained_control_denominator(denominator)
  list(denominator = checked$value, denominator_status = checked$status,
       denominator_population = "initial_responders_under_p50_initial_success",
       unit = "percentage", time_origin = "initial_confirmation_of_viral_control",
       measurement_definition = "conditional_sustained_art_free_viral_control")
}

validate_sustained_control <- function(sustained, denominator = NA_real_) {
  result <- validate_durability_percentiles(sustained, whole_numbers = FALSE, increasing = FALSE,
    context = "Sustained ART-free viral control")
  denominator_check <- sustained_control_denominator(denominator)
  result$denominator_status <- denominator_check$status
  if (denominator_check$status != "valid") {
    if (any(!vapply(sustained, function(row) all(vapply(ESTIMATE_PERCENTILES,
        function(percentile) is_unanswered_estimate(row[[percentile]]), logical(1))), logical(1)))) {
      result$errors <- c(result$errors, denominator_check$message)
      result$status <- "invalid"
    } else {
      result$warnings <- c(result$warnings, denominator_check$message)
      result$status <- "missing"
    }
    result$message <- paste(c(result$errors, result$warnings), collapse = " ")
  }
  result
}

assessment_durability <- function(assessment) {
  if (identical(assessment$outcome, "remission")) assessment$conditional_sustained_control %||% list()
  else assessment$conditional_failure %||% list()
}

validate_outcome_assessment <- function(initial, failure, outcome = "eradication", denominator = initial$p50) {
  initial_validation <- validate_initial_success(initial)
  failure_validation <- if (identical(outcome, "remission")) validate_sustained_control(failure, denominator) else validate_conditional_failure(failure)
  errors <- c(initial_validation$errors, failure_validation$errors)
  warnings <- c(if (length(initial_validation$warnings)) paste0("Initial success: ", initial_validation$warnings),
                if (length(failure_validation$warnings)) paste0("Durability: ", failure_validation$warnings))
  statuses <- c(initial_validation$status, failure_validation$status)
  status <- if (length(errors)) "invalid" else if ("warnings" %in% statuses) "warnings" else
    if (all(statuses == "missing")) "missing" else if (any(statuses %in% c("missing", "incomplete"))) "incomplete" else "valid"
  messages <- c(errors, warnings)
  result <- list(status = status, message = if (length(messages)) paste(messages, collapse = " ") else
                   if (identical(outcome, "remission")) "Initial success and sustained ART-free viral-control responses are coherent."
                   else "Initial success and conditional durability responses are coherent.",
                 errors = errors, warnings = warnings, initial = initial_validation)
  result[[if (identical(outcome, "remission")) "sustained_control" else "failure"]] <- failure_validation
  result
}

eligibility_response_status <- function(value) {
  values <- clean_text(unlist(value, use.names = FALSE))
  values <- values[nzchar(values)]
  if (!length(values)) "unanswered" else if (identical(values, "uncertain")) "uncertain" else
    if (identical(tolower(values), "no relevant restriction")) "no_relevant_restriction" else
      if (identical(tolower(values), "unable to judge")) "unable_to_judge" else "recorded"
}

eligibility_response_label <- function(value, domain) {
  values <- clean_text(unlist(value, use.names = FALSE))
  choices <- ELIGIBILITY_CHOICES[[domain]]
  if (is.null(choices)) collapse_values(values) else
    collapse_values(vapply(values, choice_label, character(1), choices = choices))
}

choice_label <- function(value, choices) {
  value <- clean_text(value)[1]
  match_index <- match(value, unname(choices))
  if (is.na(match_index)) value else names(choices)[match_index]
}

collapse_values <- function(x, separator = " | ") {
  x <- clean_text(x)
  x <- x[nzchar(x)]
  if (length(x) == 0L) "" else paste(x, collapse = separator)
}

safe_file_stem <- function(x, fallback = "session") {
  x <- clean_text(x)[1]
  x <- gsub("[^A-Za-z0-9_-]+", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_+|_+$", "", x)
  if (!nzchar(x)) fallback else substr(x, 1L, 80L)
}

duration_to_months <- function(value, unit, type = "numeric") {
  type <- clean_text(type)[1]
  if (identical(type, "permanent")) {
    return(Inf)
  }
  if (!identical(type, "numeric")) {
    return(NA_real_)
  }

  value <- safe_number(value)
  unit <- clean_text(unit)[1]
  if (is.na(value) || value < 0) {
    return(NA_real_)
  }

  multiplier <- switch(
    unit,
    weeks = 12 / 52,
    months = 1,
    years = 12,
    NA_real_
  )

  value * multiplier
}

validate_probability_triplet <- function(p5, p50, p95) {
  values <- c(p5 = safe_number(p5), p50 = safe_number(p50), p95 = safe_number(p95))

  if (all(is.na(values))) {
    return(list(status = "missing", message = "No estimates entered.", values = values))
  }
  if (any(is.na(values))) {
    return(list(
      status = "incomplete",
      message = "Enter all three percentiles or leave all three blank.",
      values = values
    ))
  }
  if (any(values < 0 | values > 100)) {
    return(list(
      status = "invalid",
      message = "Each estimate must be between 0 and 100 percent.",
      values = values
    ))
  }
  if (!(values[["p5"]] <= values[["p50"]] && values[["p50"]] <= values[["p95"]])) {
    return(list(
      status = "invalid",
      message = "Please review: P5 must be no greater than P50, and P50 no greater than P95.",
      values = values
    ))
  }

  list(status = "valid", message = "Percentile order is coherent.", values = values)
}

validate_duration_triplet <- function(triplet) {
  required_names <- c("p5", "p50", "p95")
  if (!all(required_names %in% names(triplet))) {
    stop("Duration triplet must contain p5, p50, and p95.", call. = FALSE)
  }

  normalized <- vapply(
    required_names,
    function(percentile) {
      item <- triplet[[percentile]]
      duration_to_months(item$value, item$unit, item$type)
    },
    numeric(1)
  )

  types <- vapply(
    required_names,
    function(percentile) clean_text(triplet[[percentile]]$type)[1],
    character(1)
  )

  if (all(!nzchar(types))) {
    return(list(status = "missing", message = "No duration estimates entered.", months = normalized))
  }
  if (all(types == "unable")) {
    return(list(
      status = "valid",
      message = "Unable to judge has been recorded for all three duration percentiles.",
      months = normalized
    ))
  }
  if (any(types == "unable" | !nzchar(types)) || any(is.na(normalized))) {
    return(list(
      status = "incomplete",
      message = "Complete all three duration percentiles or mark all three unable to judge.",
      months = normalized
    ))
  }
  if (!(normalized[["p5"]] <= normalized[["p50"]] && normalized[["p50"]] <= normalized[["p95"]])) {
    return(list(
      status = "invalid",
      message = "Please review: duration P5 must be no greater than P50, and P50 no greater than P95.",
      months = normalized
    ))
  }

  list(status = "valid", message = "Duration percentile order is coherent.", months = normalized)
}

empty_data_frame <- function(columns) {
  result <- as.data.frame(
    setNames(replicate(length(columns), character(0), simplify = FALSE), columns),
    stringsAsFactors = FALSE
  )
  result
}

bind_rows_base <- function(rows, columns) {
  if (length(rows) == 0L) {
    return(empty_data_frame(columns))
  }

  normalized <- lapply(rows, function(row) {
    missing_columns <- setdiff(columns, names(row))
    for (column in missing_columns) {
      row[[column]] <- NA_character_
    }
    row <- row[columns]
    as.data.frame(row, stringsAsFactors = FALSE, optional = TRUE)
  })

  result <- do.call(rbind, normalized)
  rownames(result) <- NULL
  result
}

format_utc <- function(time = Sys.time()) {
  format(time, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC", usetz = FALSE)
}
