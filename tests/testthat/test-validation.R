testthat::test_that("initial success and durability accept whole-number boundaries and ties", {
  for (pair in list(c(0, 0), c(100, 100), c(90, 50))) {
    result <- validate_initial_success(list(aspirational = pair[[1]], realistic = pair[[2]]))
    testthat::expect_equal(result$status, "valid")
  }
  input <- make_mock_input()
  for (year in c(1, 2, 5, 10)) {
    input[[paste0("p1_sustained_remission_", year, "_aspirational")]] <- 0
    input[[paste0("p1_sustained_remission_", year, "_realistic")]] <- 0
  }
  data <- make_session(input = input)
  testthat::expect_equal(validate_sustained_control(data$products[[1]]$outcome_assessments[[1]]$conditional_sustained_control, 40)$status, "valid")
  testthat::expect_equal(validate_session_data(data)$status, "ready")
})

testthat::test_that("range and fractional values are errors rather than silent corrections", {
  for (value in c(-1, 101, Inf)) {
    for (field in c("p1_initial_remission_aspirational", "p1_sustained_remission_5_realistic")) {
      input <- make_mock_input()
      input[[field]] <- value
      data <- make_session(input = input)
      result <- validate_session_data(data)
      testthat::expect_equal(result$status, "errors", info = paste(field, value))
      testthat::expect_true(length(result$errors) > 0L)
      testthat::expect_equal(data$products[[1]]$input_state[[field]], value)
    }
  }
  input <- make_mock_input()
  input$p1_initial_remission_aspirational <- 4.5
  testthat::expect_equal(validate_session_data(make_session(input = input))$status, "errors")
  input <- make_mock_input()
  input$p1_sustained_remission_5_realistic <- 4.5
  data <- make_session(input = input)
  testthat::expect_length(validate_session_data(data)$errors, 0L)
  testthat::expect_equal(data$products[[1]]$outcome_assessments[[1]]$conditional_sustained_control[[3]]$realistic, 4.5)
})

testthat::test_that("five-unit increments are valid while recorded off-increment values warn without rounding", {
  for (value in seq(0, 100, by = 5)) {
    result <- validate_initial_success(list(aspirational = value, realistic = min(value, 50)))
    testthat::expect_equal(result$status, "valid")
  }
  input <- make_mock_input()
  input$p1_initial_remission_realistic <- 13
  input$p1_sustained_remission_1_realistic <- 14
  data <- make_session(input = input)
  validation <- validate_session_data(data)
  testthat::expect_equal(validation$status, "warnings")
  testthat::expect_length(validation$errors, 0L)
  testthat::expect_true(any(grepl("13 is not a multiple of 5", validation$warnings, fixed = TRUE)))
  testthat::expect_true(any(grepl("14 is not a multiple of 5", validation$warnings, fixed = TRUE)))
  testthat::expect_equal(data$products[[1]]$outcome_assessments[[1]]$initial_success$realistic, 13)
  testthat::expect_equal(data$products[[1]]$outcome_assessments[[1]]$conditional_sustained_control[[1]]$realistic, 14)
  values <- session_to_input_values(data)
  testthat::expect_equal(values$p1_initial_remission_realistic, 13)
  testthat::expect_equal(values$p1_sustained_remission_1_realistic, 14)
})

testthat::test_that("scientific relationship inconsistencies warn and preserve entered estimates", {
  cases <- list(
    list(p1_initial_remission_aspirational = 20, p1_initial_remission_realistic = 70),
    list(p1_sustained_remission_5_aspirational = 15, p1_sustained_remission_5_realistic = 20),
    list(p1_sustained_remission_2_aspirational = 80, p1_sustained_remission_5_aspirational = 85),
    list(p5_sustained_remission_2_realistic = 50, p5_sustained_remission_5_realistic = 55)
  )
  for (change in cases) {
    input <- make_mock_input(5)
    for (name in names(change)) input[[name]] <- change[[name]]
    data <- make_session(5, input)
    result <- validate_session_data(data)
    testthat::expect_equal(result$status, "warnings")
    testthat::expect_length(result$errors, 0L)
    testthat::expect_true(length(result$warnings) > 0L)
    for (name in names(change)) {
      id <- as.integer(substr(name, 2, 2))
      testthat::expect_equal(data$products[[id]]$input_state[[name]], change[[name]])
    }
  }
})

testthat::test_that("missing outcome estimates warn while unable-to-judge does not require them", {
  input <- make_mock_input()
  for (name in grep("^p1_(initial|failure|sustained)_", names(input), value = TRUE)) input[[name]] <- NULL
  data <- make_session(input = input)
  result <- validate_session_data(data)
  testthat::expect_equal(result$status, "warnings")
  testthat::expect_true(any(grepl("Product 1", result$warnings, fixed = TRUE)))
  input$product_outcome_1 <- "U"
  unable_validation <- validate_session_data(make_session(input = input))
  testthat::expect_length(unable_validation$errors, 0L)
  testthat::expect_false(any(grepl("Initial success|Durability|remission duration", unable_validation$warnings, ignore.case = TRUE)))
})

testthat::test_that("viral load thresholds add no required, numeric, or other validation rules", {
  input <- make_mock_input()
  baseline <- validate_session_data(make_session(input = input))
  for (threshold in c("", "<50 copies/mL; assay dependent", "Unable to define", "0", "-1", "200 / 1,000")) {
    input$p1_viral_load_threshold <- threshold
    input$p2_viral_load_threshold <- threshold
    input$p3_viral_load_threshold <- threshold
    testthat::expect_equal(validate_session_data(make_session(input = input)), baseline)
  }
})

testthat::test_that("retired label, assessment point, Q3, and eligibility validations are absent", {
  input <- make_mock_input()
  input$product_label_1 <- ""
  input$p1_assessment_point_value <- NA_real_
  input$component_expertise <- character(0)
  input$p1_biological_eligibility <- c("none", "age", "suppressed", "unsuppressed")
  input$p1_inpatient_days <- "Not applicable; only outpatient care"
  input$p1_regimen_duration_value <- "Two courses, with an option to repeat"
  input$p1_administrations_A <- "As clinically indicated"
  input$p1_eligibility_age <- "No relevant restriction"
  input$p1_eligibility_cd4 <- "Unable to judge"
  input$p1_eligibility_pregnancy <- ""
  result <- validate_session_data(make_session(input = input))
  testthat::expect_length(result$errors, 0L)
  testthat::expect_false(any(grepl("label|assessment point|component-specific expertise|suppressed and", c(result$errors, result$warnings), ignore.case = TRUE)))
})

testthat::test_that("retired remission and regimen duration fields do not affect active validation or recovery", {
  baseline <- validate_session_data(make_session())
  for (category in c("", "unable", "permanent")) {
    input <- make_mock_input()
    input$p1_remission_duration_category <- category
    input$p1_regimen_duration_value <- ""
    input$p1_regimen_duration_unit <- "invalid retired unit"
    data <- make_session(input = input)
    testthat::expect_false("remission_duration_category" %in% names(data$products[[1]]))
    testthat::expect_false(any(c("duration_value", "duration_unit") %in% names(data$products[[1]]$regimen)))
    testthat::expect_equal(validate_session_data(data), baseline)
    testthat::expect_false(any(grepl("remission_duration_category|regimen_duration", names(session_to_input_values(data)))))
  }
})

testthat::test_that("conditional sustained percentages validate boundaries and warn for increasing uninterrupted follow-up values", {
  rows <- lapply(c(1L, 2L, 5L, 10L), function(year) list(followup_years = year, aspirational = 100, realistic = 0))
  testthat::expect_equal(validate_sustained_control(rows, 30)$status, "valid")
  rows[[2]]$aspirational <- 90
  rows[[3]]$aspirational <- 80
  rows[[4]]$aspirational <- 70
  testthat::expect_equal(validate_sustained_control(rows, 30)$status, "valid")
  rows[[3]]$aspirational <- 95
  testthat::expect_equal(validate_sustained_control(rows, 30)$status, "warnings")
  rows[[3]]$aspirational <- 80
  rows[[3]]$realistic <- 85
  testthat::expect_equal(validate_sustained_control(rows, 30)$status, "warnings")
  result <- validate_outcome_assessment(list(aspirational = 80, realistic = 40), rows, "remission")
  testthat::expect_true("sustained_control" %in% names(result))
  testthat::expect_false("failure" %in% names(result))
})

testthat::test_that("missing, zero and invalid Realistic responder denominators never validate percentages", {
  rows <- lapply(c(1L, 2L, 5L, 10L), function(year) list(followup_years = year, aspirational = 80, realistic = 70))
  for (denominator in c(NA_real_, 0, -1, 101, 30.5, Inf)) {
    result <- validate_sustained_control(rows, denominator)
    testthat::expect_false(result$status == "valid", info = denominator)
    testthat::expect_equal(unname(result$values), rep(c(80, 70), 4L))
  }
  for (percentage in c(0, 100, 80.25)) {
    percentages <- lapply(rows, function(row) utils::modifyList(row, list(aspirational = percentage, realistic = percentage)))
    result <- validate_sustained_control(percentages, 30)
    testthat::expect_length(result$errors, 0L)
    testthat::expect_equal(unname(result$values), rep(percentage, 8L))
  }
})

testthat::test_that("component and count constraints remain while retired K is inactive", {
  input <- make_mock_input()
  input$product_components_2 <- character(0)
  result <- validate_session_data(make_session(input = input))
  testthat::expect_true(any(grepl("Product 2:.*component", result$errors)))
  input <- make_mock_input()
  input$product_components_1 <- c("A", "K")
  data <- make_session(input = input)
  testthat::expect_false("K" %in% data$products[[1]]$component_codes)
  data <- make_session()
  data$products <- data$products[1:2]
  testthat::expect_false(identical(validate_session_data(data)$status, "ready"))
  data$products <- rep(make_session()$products, 2L)
  testthat::expect_equal(validate_session_data(data)$status, "errors")
})

testthat::test_that("unaffected expertise, delivery, monitoring, and other feedback remain", {
  input <- make_mock_input()
  input$expertise_primary <- c(input$expertise_primary, unname(EXPERTISE_AREAS[3]))
  testthat::expect_true(any(grepl("primary expertise", validate_session_data(make_session(input = input))$errors, ignore.case = TRUE)))
  input <- make_mock_input()
  input$p1_minimum_setting <- c("hospital", "unsupported_setting")
  testthat::expect_equal(validate_session_data(make_session(input = input))$status, "errors")
  input <- make_mock_input()
  input$p1_immediate_monitoring_other <- ""
  input$p2_long_term_monitoring_other <- ""
  result <- validate_session_data(make_session(input = input))
  testthat::expect_true(any(grepl("immediate", result$warnings, ignore.case = TRUE)))
  testthat::expect_true(any(grepl("long.term", result$warnings, ignore.case = TRUE)))
  for (field in c("immediate_monitoring", "long_term_monitoring")) {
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
