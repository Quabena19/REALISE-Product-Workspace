testthat::test_that("initial percentiles accept whole-number boundaries and ties", {
  for (triplet in list(c(0, 0, 0), c(100, 100, 100), c(20, 50, 90))) {
    result <- validate_initial_success(as.list(setNames(triplet, ESTIMATE_PERCENTILES)))
    testthat::expect_equal(result$status, "valid")
  }
  input <- make_mock_input()
  for (year in DURABILITY_YEARS) for (percentile in ESTIMATE_PERCENTILES) {
    input[[paste0("p1_sustained_remission_", year, "_", percentile)]] <- 0
  }
  testthat::expect_equal(validate_session_data(make_session(input = input))$status, "ready")
})

testthat::test_that("invalid ranges and count fractions report errors without changing recorded drafts", {
  for (value in c(-1, 101, Inf)) for (field in c("p1_initial_remission_p80", "p1_sustained_remission_20_p50")) {
    input <- make_mock_input()
    input[[field]] <- value
    data <- make_session(input = input)
    result <- validate_session_data(data)
    testthat::expect_equal(result$status, "errors", info = paste(field, value))
    testthat::expect_equal(data$products[[1]]$input_state[[field]], value)
  }
  for (field in c("p1_initial_remission_p80", "p2_failure_eradication_20_p20")) {
    input <- make_mock_input()
    input[[field]] <- 4.5
    data <- make_session(input = input)
    testthat::expect_equal(validate_session_data(data)$status, "errors")
    testthat::expect_equal(data$products[[as.integer(substr(field, 2, 2))]]$input_state[[field]], 4.5)
  }
  input <- make_mock_input()
  input$p1_sustained_remission_5_p50 <- 4.5
  data <- make_session(input = input)
  testthat::expect_length(validate_session_data(data)$errors, 0L)
  testthat::expect_equal(data$products[[1]]$outcome_assessments[[1]]$conditional_sustained_control[[3]]$p50, 4.5)
})

testthat::test_that("five-unit increments pass and saved off-step values warn without rounding", {
  for (value in seq(0, 100, by = 5)) {
    testthat::expect_equal(validate_initial_success(list(p20 = value, p50 = value, p80 = value))$status, "valid")
  }
  input <- make_mock_input()
  input$p1_initial_remission_p50 <- 13
  input$p1_sustained_remission_1_p50 <- 14
  data <- make_session(input = input)
  result <- validate_session_data(data)
  testthat::expect_equal(result$status, "warnings")
  testthat::expect_length(result$errors, 0L)
  testthat::expect_true(any(grepl("13 is not a multiple of 5", result$warnings, fixed = TRUE)))
  testthat::expect_true(any(grepl("14 is not a multiple of 5", result$warnings, fixed = TRUE)))
  values <- session_to_input_values(data)
  testthat::expect_equal(values$p1_initial_remission_p50, 13)
  testthat::expect_equal(values$p1_sustained_remission_1_p50, 14)
})

testthat::test_that("ordering and follow-up inconsistencies warn independently and preserve all estimates", {
  cases <- list(
    list(p1_initial_remission_p20 = 70, p1_initial_remission_p50 = 20),
    list(p1_sustained_remission_5_p20 = 95, p1_sustained_remission_5_p50 = 20),
    list(p1_sustained_remission_2_p80 = 80, p1_sustained_remission_5_p80 = 85),
    list(p5_sustained_remission_10_p50 = 50, p5_sustained_remission_20_p50 = 55),
    list(p2_failure_eradication_10_p20 = 50, p2_failure_eradication_20_p20 = 45),
    list(p2_failure_eradication_20_p20 = 90, p2_failure_eradication_20_p80 = 80))
  for (change in cases) {
    input <- make_mock_input(5L)
    for (name in names(change)) input[[name]] <- change[[name]]
    data <- make_session(5L, input)
    result <- validate_session_data(data)
    testthat::expect_equal(result$status, "warnings")
    testthat::expect_length(result$errors, 0L)
    for (name in names(change)) {
      id <- as.integer(substr(name, 2, 2))
      testthat::expect_equal(data$products[[id]]$input_state[[name]], change[[name]])
    }
  }
  partial <- validate_initial_success(list(p20 = 80, p80 = 20))
  testthat::expect_match(partial$message, "P20 <= P50 <= P80", fixed = TRUE)
  testthat::expect_true(is.na(partial$values[["p50"]]))
})

testthat::test_that("missing estimates warn and uncertain outcomes suppress active assessment requirements", {
  input <- make_mock_input()
  for (name in outcome_draft_input_ids(1L)) input[[name]] <- NULL
  result <- validate_session_data(make_session(input = input))
  testthat::expect_equal(result$status, "warnings")
  testthat::expect_true(any(grepl("Product 1", result$warnings, fixed = TRUE)))
  input$product_outcome_1 <- "U"
  unable <- make_session(input = input)
  testthat::expect_length(unable$products[[1]]$outcome_assessments, 0L)
  testthat::expect_length(validate_session_data(unable)$errors, 0L)
  testthat::expect_false(any(grepl("Initial success|Durability", validate_session_data(unable)$warnings)))
})

testthat::test_that("missing zero and invalid P50 denominators retain unsupported percentage observations", {
  rows <- lapply(DURABILITY_YEARS, function(year) list(followup_years = year, p20 = 60, p50 = 70, p80 = 80))
  for (denominator in c(NA_real_, 0, -1, 101, 30.5, Inf)) {
    result <- validate_sustained_control(rows, denominator)
    testthat::expect_equal(result$status, "invalid")
    testthat::expect_equal(unname(result$values), rep(c(60, 70, 80), 5L))
  }
  for (percentage in c(0, 100, 80.25)) {
    percentages <- lapply(rows, function(row) utils::modifyList(row, list(p20 = percentage, p50 = percentage, p80 = percentage)))
    result <- validate_sustained_control(percentages, 30)
    testthat::expect_length(result$errors, 0L)
    testthat::expect_equal(unname(result$values), rep(percentage, 15L))
  }
  blank <- lapply(DURABILITY_YEARS, function(year) list(followup_years = year))
  testthat::expect_equal(validate_sustained_control(blank, 0)$status, "missing")
})

testthat::test_that("clinical eligibility validates category membership exclusivity and unanswered states", {
  input <- make_mock_input()
  input$p1_eligibility_age <- character(0)
  input$p1_eligibility_viral_suppression <- "uncertain"
  input$p1_eligibility_pregnancy <- "no"
  input$p1_eligibility_other <- ""
  data <- make_session(input = input)
  result <- validate_session_data(data)
  testthat::expect_length(result$errors, 0L)
  testthat::expect_true(any(grepl("Age is unanswered", result$warnings, fixed = TRUE)))
  testthat::expect_false(any(grepl("Viral suppression is unanswered|Pregnancy/desire for pregnancy is unanswered", result$warnings)))
  for (change in list(list(p1_eligibility_age = c("uncertain", "minors")),
      list(p1_eligibility_viral_suppression = c("uncertain", "suppressed")),
      list(p1_eligibility_age = "unsupported"))) {
    modified <- input
    for (name in names(change)) modified[[name]] <- change[[name]]
    testthat::expect_equal(validate_session_data(make_session(input = modified))$status, "errors")
  }
})

testthat::test_that("retired fields and viral threshold text do not add new validation rules", {
  input <- make_mock_input()
  baseline <- validate_session_data(make_session(input = input))
  for (threshold in c("", "<50 copies/mL; assay dependent", "Unable to define", "0", "-1")) {
    input$p1_viral_load_threshold <- threshold
    testthat::expect_equal(validate_session_data(make_session(input = input)), baseline)
  }
  input$p1_remission_duration_category <- "unable"
  input$p1_regimen_duration_value <- ""
  input$p1_regimen_duration_unit <- "invalid retired unit"
  input$p1_inpatient_days <- "retired"
  input$p1_eligibility_cd4 <- "retired CD4 qualification"
  input$p1_eligibility_early_treatment <- "retired early treatment qualification"
  data <- make_session(input = input)
  testthat::expect_equal(validate_session_data(data), baseline)
  testthat::expect_false(any(c("cd4", "early_treatment") %in% names(data$products[[1]]$eligibility)))
  testthat::expect_false("inpatient_days" %in% names(data$products[[1]]$regimen))
})

testthat::test_that("existing component expertise delivery and monitoring constraints remain", {
  input <- make_mock_input()
  input$product_components_2 <- character(0)
  testthat::expect_true(any(grepl("Product 2:.*component", validate_session_data(make_session(input = input))$errors)))
  input <- make_mock_input()
  input$product_components_1 <- c("A", "K")
  testthat::expect_false("K" %in% make_session(input = input)$products[[1]]$component_codes)
  input <- make_mock_input()
  input$expertise_primary <- c(input$expertise_primary, unname(EXPERTISE_AREAS[3]))
  testthat::expect_true(any(grepl("primary expertise", validate_session_data(make_session(input = input))$errors)))
  for (field in "immediate_monitoring") {
    valid <- if (field == "immediate_monitoring") "overnight" else "enhanced"
    for (selected in list(c(valid, "unsupported_monitoring"), c(valid, valid))) {
      input <- make_mock_input()
      input[[paste0("p1_", field)]] <- selected
      data <- make_session(input = input)
      testthat::expect_equal(as.character(data$products[[1]]$delivery[[field]]), selected)
      testthat::expect_equal(validate_session_data(data)$status, "errors")
    }
  }
})

testthat::test_that("direct imported estimate types are invalid rather than coerced to numeric observations", {
  malformed <- list(TRUE, FALSE, "40", list(40), c(40, 50), matrix(40), 40+1i)
  for (value in malformed) {
    initial <- list(p20 = 20, p50 = value, p80 = 80)
    result <- validate_initial_success(initial)
    testthat::expect_equal(result$status, "invalid")
    testthat::expect_true(is.na(result$values[["p50"]]))
    denominator <- sustained_control_denominator(value)
    testthat::expect_equal(denominator$status, "invalid")
    testthat::expect_true(is.na(denominator$value))
    data <- make_session()
    data$products[[1]]$outcome_assessments[[1]]$initial_success$p50 <- value
    original <- data
    testthat::expect_equal(validate_session_data(data)$status, "errors")
    rows <- session_to_tables(data)
    testthat::expect_true(is.na(rows$initial_success_estimates$p50[[1]]))
    testthat::expect_equal(rows$initial_success_estimates$validation_status[[1]], "invalid")
    control <- rows$durability_estimates[rows$durability_estimates$product_id == 1L, ]
    testthat::expect_true(all(control$denominator_status == "invalid"))
    testthat::expect_true(all(control$validation_status == "invalid"))
    testthat::expect_equal(data, original)
  }
})

testthat::test_that("historical normalized rows retain numeric columns and reject raw Boolean or string estimates", {
  source <- previous_percentage_session_fixture()
  data <- make_session()
  record <- source$products[[1]]$outcome_assessments[[1]]
  record$initial_success$realistic <- TRUE
  record$conditional_sustained_control[[1]]$realistic <- "40"
  data$products[[1]]$historical_outcome_assessments <- list(source_schema_version = "2.3.0",
    session_code = data$metadata$session_code, outcome_assessments = list(record))
  original <- data
  tables <- session_to_tables(data)
  for (table in list(tables$initial_success_estimates, tables$durability_estimates)) {
    for (column in c("p20", "p50", "p80", "aspirational", "realistic")) testthat::expect_true(is.numeric(table[[column]]))
  }
  old_initial <- tables$initial_success_estimates[tables$initial_success_estimates$is_historical, ]
  old_control <- tables$durability_estimates[tables$durability_estimates$is_historical, ]
  testthat::expect_true(is.na(old_initial$realistic[[1]]))
  testthat::expect_equal(old_initial$validation_status[[1]], "invalid")
  testthat::expect_true(is.na(old_control$realistic[[1]]))
  testthat::expect_true(all(old_control$validation_status == "invalid"))
  testthat::expect_equal(data, original)
})
