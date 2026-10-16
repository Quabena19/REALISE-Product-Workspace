consolidated_test_source <- function(rows) {
  source <- rows[rows$record_type == "source_record", ]
  source <- source[order(as.integer(source$response_index)), ]
  jsonlite::fromJSON(paste(source$response_value, collapse = ""), simplifyVector = FALSE)
}

testthat::test_that("consolidated CSV retains product/time/scenario keys and common Realistic percentage denominators", {
  input <- make_mock_input()
  input$product_outcome_2 <- "R"
  input$p1_initial_remission_aspirational <- 90
  input$p1_initial_remission_realistic <- 30
  input$p2_initial_remission_aspirational <- 80
  input$p2_initial_remission_realistic <- 70
  input$p1_sustained_remission_1_realistic <- 80.25
  data <- make_session(input = input)
  rows <- session_to_consolidated_rows(data)
  required <- c("session_code", "section", "product_id", "subsection", "question_or_field_id", "response_value",
    "followup_years", "scenario", "response_unit", "denominator", "denominator_population", "denominator_status",
    "response_status", "measurement_definition", "time_origin", "outcome", "component_code", "response_index", "record_type", "source_schema_version")
  testthat::expect_setequal(names(rows), required)
  testthat::expect_true(all(rows$session_code == data$metadata$session_code))
  testthat::expect_true(all(c("0", "1", "2", "3", "Closing") %in% rows$section))
  estimates <- rows[rows$question_or_field_id == "conditional_sustained_control" & rows$record_type == "response", ]
  for (id in 1:2) {
    product <- estimates[estimates$product_id == as.character(id), ]
    testthat::expect_equal(nrow(product), 8L)
    testthat::expect_setequal(product$followup_years, c("1", "2", "5", "10"))
    testthat::expect_setequal(product$scenario, c("aspirational", "realistic"))
    testthat::expect_true(all(product$denominator == as.character(c(30, 70)[[id]])))
    testthat::expect_true(all(product$denominator_status == "valid"))
    testthat::expect_true(all(product$response_unit == "percentage"))
    testthat::expect_true(all(product$denominator_population == "initial_responders_under_realistic_initial_success"))
    testthat::expect_true(all(product$measurement_definition == "conditional_sustained_art_free_viral_control"))
    testthat::expect_true(all(product$time_origin == "initial_confirmation_of_viral_control"))
  }
  keys <- paste(estimates$session_code, estimates$product_id, estimates$followup_years, estimates$scenario)
  testthat::expect_false(anyDuplicated(keys) > 0L)
  value <- estimates$response_value[estimates$product_id == "1" & estimates$followup_years == "1" & estimates$scenario == "realistic"]
  testthat::expect_equal(value, "80.25")
  testthat::expect_equal(session_consolidated_filename(data), "REALISE_Interview_EXP-TEST-001_Consolidated.csv")
  for (denominator in c(NA_real_, 0, 30.5)) {
    input$p1_initial_remission_realistic <- denominator
    rows <- session_to_consolidated_rows(make_session(input = input))
    unsupported <- rows[rows$product_id == "1" & !is.na(rows$product_id) & rows$question_or_field_id == "conditional_sustained_control", ]
    testthat::expect_false(any(unsupported$response_status == "valid"))
    testthat::expect_true(all(unsupported$denominator_status == if (is.na(denominator)) "required" else if (denominator == 0) "undefined" else "invalid"))
    testthat::expect_equal(unsupported$response_value[unsupported$followup_years == "1" & unsupported$scenario == "realistic"], "80.25")
  }
  stale <- data
  stale$products[[1]]$outcome_assessments[[1]]$conditional_sustained_control[[2]]$aspirational <- 100
  stale$products[[1]]$outcome_assessments[[1]]$durability_measurement$denominator <- 90
  stale$products[[1]]$outcome_assessments[[1]]$validation <- list(status = "valid", sustained_control = list(status = "valid"))
  rows <- session_to_consolidated_rows(stale)
  observed <- rows[rows$product_id == "1" & !is.na(rows$product_id) & rows$question_or_field_id == "conditional_sustained_control", ]
  testthat::expect_false(any(observed$response_status == "valid"))
  testthat::expect_true(all(observed$denominator == "30"))
  testthat::expect_equal(observed$response_value[observed$followup_years == "2" & observed$scenario == "aspirational"], "100")
})

testthat::test_that("consolidated CSV preserves repeated administrations, missing and zero values, literal text and complete source JSON", {
  with_temporary_directory(function(directory) {
    data <- make_session()
    literal <- "=SUM(A1:A2), quoted \"text\"\nSecond line with \u03b1"
    data$products[[1]]$eligibility$age <- literal
    data$products[[1]]$eligibility$cd4 <- "Not applicable"
    data$products[[1]]$eligibility$pregnancy <- ""
    data$products[[1]]$outcome_assessments[[1]]$conditional_sustained_control[[1]]$realistic <- 0
    repeated <- data$products[[1]]$regimen$component_administrations[[1]]
    repeated$number <- "Repeated component course"
    repeated$administration_timing <- "At month 12"
    data$products[[1]]$regimen$component_administrations[[3]] <- repeated
    data$products[[1]]$input_state$p1_administrations_G <- "Inactive draft"
    data$products[[1]]$unknown_field <- list(FALSE, 0, "Future value")
    data$legacy_session <- previous_scenario_session_fixture()
    original <- serialize(data, NULL)
    path <- file.path(directory, session_consolidated_filename(data))
    write_session_consolidated_csv(data, path)
    rows <- utils::read.csv(path, colClasses = "character", stringsAsFactors = FALSE, na.strings = "", fileEncoding = "UTF-8")
    testthat::expect_equal(serialize(data, NULL), original)
    testthat::expect_equal(consolidated_test_source(rows), excel_test_json_source(data))
    selected <- rows[rows$product_id == "1" & !is.na(rows$product_id) & rows$record_type == "response", ]
    age <- selected[selected$question_or_field_id == "eligibility.age", ]
    testthat::expect_equal(gsub("\r\n", "\n", age$response_value, fixed = TRUE), literal)
    testthat::expect_equal(selected$response_status[selected$question_or_field_id == "eligibility.cd4"], "not_applicable")
    testthat::expect_equal(selected$response_status[selected$question_or_field_id == "eligibility.pregnancy"], "unanswered")
    zero <- selected[selected$question_or_field_id == "conditional_sustained_control" & selected$followup_years == "1" & selected$scenario == "realistic", ]
    testthat::expect_equal(zero$response_value, "0")
    administrations <- selected[selected$question_or_field_id == "component_administrations.number" & selected$component_code == "A", ]
    testthat::expect_equal(nrow(administrations), 2L)
    testthat::expect_setequal(administrations$response_index, c("1", "3"))
    testthat::expect_true("Repeated component course" %in% administrations$response_value)
    testthat::expect_false("Inactive draft" %in% selected$response_value)
  })
})

testthat::test_that("consolidated historical rows retain original loss or sustained-count units without inversion", {
  for (schema in c("2.0.0", "2.1.0", "2.2.0")) {
    old <- if (schema == "2.2.0") previous_sustained_count_session_fixture() else previous_scenario_session_fixture()
    old$metadata$schema_version <- schema
    original <- serialize(old, NULL)
    rows <- session_to_consolidated_rows(old)
    field <- if (schema == "2.2.0") "conditional_sustained_control" else "conditional_failure"
    selected <- rows[rows$product_id == "1" & !is.na(rows$product_id) & rows$question_or_field_id == field & rows$followup_years == "1" & rows$scenario == "aspirational", ]
    testthat::expect_equal(selected$response_value, if (schema == "2.2.0") "98" else "2")
    testthat::expect_true(all(selected$response_unit == "number_of_individuals"))
    testthat::expect_true(all(selected$denominator == "100"))
    testthat::expect_true(all(selected$source_schema_version == schema))
    testthat::expect_equal(serialize(old, NULL), original)
    testthat::expect_equal(consolidated_test_source(rows), excel_test_json_source(old))
    restored <- as_revised_session_data(old)
    rows <- session_to_consolidated_rows(restored)
    historical <- rows[rows$product_id == "1" & !is.na(rows$product_id) & rows$record_type == "historical_response" & rows$question_or_field_id == field & rows$followup_years == "1" & rows$scenario == "aspirational", ]
    testthat::expect_equal(historical$response_value, if (schema == "2.2.0") "98" else "2")
    testthat::expect_true(all(historical$response_unit == "number_of_individuals"))
    current <- rows[rows$product_id == "1" & !is.na(rows$product_id) & rows$record_type == "response" & rows$question_or_field_id == "conditional_sustained_control", ]
    testthat::expect_true(all(is.na(current$response_value)))
    testthat::expect_false(any(current$response_status == "valid"))
  }
})
