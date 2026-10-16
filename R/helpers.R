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

validate_scenario_values <- function(values, whole_numbers = TRUE) {
  missing <- vapply(values, is_unanswered_estimate, logical(1))
  numbers <- vapply(values, safe_number, numeric(1))
  invalid <- !missing & (!is.finite(numbers) | numbers < 0 | numbers > 100 | (whole_numbers & numbers != floor(numbers)))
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

validate_initial_success <- function(initial) {
  checked <- validate_scenario_values(list(
    aspirational = initial$aspirational, realistic = initial$realistic
  ))
  warnings <- character(0)
  if (!any(checked$missing | checked$invalid) && checked$values[["aspirational"]] < checked$values[["realistic"]]) {
    warnings <- "Aspirational initial success is lower than Realistic; please review these judgments."
  }
  scenario_validation_result(checked, warnings, "Initial-success estimates are coherent.")
}

validate_conditional_failure <- function(failure) {
  years <- c(1L, 2L, 5L, 10L)
  scenarios <- c("aspirational", "realistic")
  values <- list()
  for (year in years) {
    matches <- which(vapply(failure, function(row) identical(safe_number(row$followup_years), as.numeric(year)), logical(1)))
    row <- if (length(matches)) failure[[matches[[1]]]] else list()
    for (scenario in scenarios) values[paste0(year, "_", scenario)] <- list(row[[scenario]])
  }
  checked <- validate_scenario_values(values)
  warnings <- character(0)
  for (scenario in scenarios) {
    ids <- paste0(years, "_", scenario)
    usable <- !checked$missing[ids] & !checked$invalid[ids]
    observed <- checked$values[ids][usable]
    if (length(observed) > 1L && any(diff(observed) < 0)) {
      warnings <- c(warnings, paste0("Conditional cumulative failure: ", scenario, " estimates decrease with longer follow-up; please review."))
    }
  }
  for (year in years) {
    ids <- paste0(year, "_", scenarios)
    if (!any(checked$missing[ids] | checked$invalid[ids]) && checked$values[ids[[1]]] > checked$values[ids[[2]]]) {
      warnings <- c(warnings, paste0("Conditional failure by ", year, " year(s): Aspirational exceeds Realistic; please review."))
    }
  }
  scenario_validation_result(checked, warnings, "Conditional cumulative-failure estimates are coherent.")
}

sustained_control_denominator <- function(value) {
  number <- safe_number(value)
  status <- if (is_unanswered_estimate(value)) "required" else
    if (is.na(number) || !is.finite(number) || number < 0 || number > 100 || number != floor(number)) "invalid" else
      if (number == 0) "undefined" else "valid"
  message <- switch(status,
    required = "A Realistic initial-success estimate in Section 3.2.2 is required for sustained-control percentages.",
    undefined = "Sustained-control percentages are undefined when the Realistic initial-success estimate is zero.",
    invalid = "The Realistic initial-success denominator must be a whole number from 1 to 100.",
    valid = "")
  list(value = number, status = status, message = message)
}

sustained_control_measurement <- function(denominator) {
  checked <- sustained_control_denominator(denominator)
  list(denominator = checked$value, denominator_status = checked$status,
       denominator_population = "initial_responders_under_realistic_initial_success",
       unit = "percentage", time_origin = "initial_confirmation_of_viral_control",
       measurement_definition = "conditional_sustained_art_free_viral_control")
}

validate_sustained_control <- function(sustained, denominator = NA_real_) {
  years <- c(1L, 2L, 5L, 10L)
  scenarios <- c("aspirational", "realistic")
  values <- list()
  for (year in years) {
    matches <- which(vapply(sustained, function(row) identical(safe_number(row$followup_years), as.numeric(year)), logical(1)))
    row <- if (length(matches)) sustained[[matches[[1]]]] else list()
    for (scenario in scenarios) values[paste0(year, "_", scenario)] <- list(row[[scenario]])
  }
  checked <- validate_scenario_values(values, whole_numbers = FALSE)
  warnings <- character(0)
  for (scenario in scenarios) {
    ids <- paste0(years, "_", scenario)
    usable <- !checked$missing[ids] & !checked$invalid[ids]
    observed <- checked$values[ids][usable]
    if (length(observed) > 1L && any(diff(observed) > 0)) {
      warnings <- c(warnings, paste0("Sustained ART-free viral control: ", scenario, " estimates increase with longer follow-up; please review."))
    }
  }
  for (year in years) {
    ids <- paste0(year, "_", scenarios)
    if (!any(checked$missing[ids] | checked$invalid[ids]) && checked$values[ids[[1]]] < checked$values[ids[[2]]]) {
      warnings <- c(warnings, paste0("Sustained ART-free viral control at ", year, " year(s): Aspirational is lower than Realistic; please review."))
    }
  }
  result <- scenario_validation_result(checked, warnings, "Conditional sustained ART-free viral-control percentages are coherent.")
  denominator_check <- sustained_control_denominator(denominator)
  result$denominator_status <- denominator_check$status
  if (denominator_check$status != "valid") {
    if (any(!checked$missing)) {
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

validate_outcome_assessment <- function(initial, failure, outcome = "eradication", denominator = initial$realistic) {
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
  value <- tolower(clean_text(value)[1])
  if (!nzchar(value)) "unanswered" else if (value == "no relevant restriction") "no_relevant_restriction" else
    if (value == "unable to judge") "unable_to_judge" else "described"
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
