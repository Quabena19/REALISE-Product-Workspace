consolidated_test_source <- function(rows) {
  source <- rows[rows$record_type == "source_record", ]
  source <- source[order(as.integer(source$response_index)), ]
  jsonlite::fromJSON(paste(source$response_value, collapse = ""), simplifyVector = FALSE)
}

testthat::test_that("all percentiles, fifth follow-up and categorical selections have distinct export keys", {
  input <- make_mock_input(5)
  input$p1_initial_remission_p20 <- 17
  input$p1_initial_remission_p50 <- 35
  input$p1_initial_remission_p80 <- 92
  input$p1_sustained_remission_20_p80 <- 83.25
  data <- make_session(5, input)
  original <- serialize(data, NULL)
  rows <- session_to_consolidated_rows(data)
  initial <- rows[rows$product_id == "1" & !is.na(rows$product_id) & rows$question_or_field_id == "initial_success", ]
  testthat::expect_equal(initial$response_value, c("17", "35", "92"))
  testthat::expect_equal(initial$percentile, c("p20", "p50", "p80"))
  testthat::expect_true(all(is.na(initial$scenario)))
  durability <- rows[rows$product_id == "1" & !is.na(rows$product_id) & rows$question_or_field_id == "conditional_sustained_control", ]
  testthat::expect_equal(nrow(durability), 15L)
  testthat::expect_true(all(durability$denominator == "35"))
  testthat::expect_equal(durability$response_value[durability$followup_years == "20" & durability$percentile == "p80"], "83.25")
  age <- rows[rows$product_id == "1" & !is.na(rows$product_id) & rows$question_or_field_id == "eligibility.age", ]
  testthat::expect_equal(age$response_value, c("adult_18_65", "over_65"))
  testthat::expect_equal(age$response_index, 1:2)
  testthat::expect_true(all(age$subsection == "3.3"))
  loss <- rows[rows$product_id == "2" & !is.na(rows$product_id) & rows$question_or_field_id == "conditional_failure", ]
  testthat::expect_equal(nrow(loss), 15L)
  testthat::expect_true(all(loss$denominator == "100"))
  testthat::expect_true(all(loss$response_unit == "number_of_individuals"))
  loss_block <- Filter(function(block) grepl("3.2.3", block$title, fixed = TRUE), interview_workbook_sections(data)[["Product 2"]]$blocks)[[1]]
  testthat::expect_equal(loss_block$columns[2:4], c("P20 - Lower loss", "P50 - Median loss", "P80 - Upper loss"))
  testthat::expect_equal(serialize(data, NULL), original)
})

testthat::test_that("schema 2.3 percentages and both initial scenarios remain historical without new answers", {
  old <- previous_percentage_session_fixture()
  old$products[[1]]$outcome_assessments[[1]]$conditional_sustained_control[[1]]$realistic <- 83.25
  restored <- as_revised_session_data(old)
  rows <- session_to_consolidated_rows(restored)
  historical <- rows[rows$product_id == "1" & !is.na(rows$product_id) & rows$record_type == "historical_response", ]
  initial <- historical[historical$question_or_field_id == "initial_success", ]
  testthat::expect_equal(nrow(initial), 2L)
  testthat::expect_equal(initial$scenario, c("aspirational", "realistic"))
  testthat::expect_true(all(is.na(initial$percentile)))
  durability <- historical[historical$question_or_field_id == "conditional_sustained_control", ]
  testthat::expect_equal(nrow(durability), 8L)
  testthat::expect_true(all(durability$response_unit == "percentage"))
  testthat::expect_true(all(durability$denominator_population == "initial_responders_under_realistic_initial_success"))
  testthat::expect_equal(durability$response_value[durability$followup_years == "1" & durability$scenario == "realistic"], "83.25")
  current <- rows[rows$product_id == "1" & !is.na(rows$product_id) & rows$record_type == "response" &
    rows$question_or_field_id %in% c("initial_success", "conditional_sustained_control"), ]
  testthat::expect_true(all(is.na(current$response_value)))
  testthat::expect_equal(consolidated_test_source(rows)$legacy_session, excel_test_json_source(old))
})

testthat::test_that("direct exports retain unsupported raw types without valid numeric observations", {
  for (raw in list(TRUE, "40", c(40, 50), list(40), list(c(40, 50)))) {
    data <- make_session()
    data$products[[1]]$outcome_assessments[[1]]$initial_success$p50 <- raw
    data$products[[1]]$outcome_assessments[[1]]$conditional_sustained_control[[1]]$p20 <- raw
    original <- serialize(data, NULL)
    rows <- session_to_consolidated_rows(data)
    selected <- rows[rows$product_id == "1" & !is.na(rows$product_id), ]
    initial <- selected[selected$question_or_field_id == "initial_success" & selected$percentile == "p50", ]
    testthat::expect_equal(initial$response_status, "invalid")
    durability <- selected[selected$question_or_field_id == "conditional_sustained_control", ]
    testthat::expect_true(all(durability$denominator_status == "invalid"))
    testthat::expect_false(any(durability$response_status == "valid"))
    testthat::expect_true(all(is.na(durability$denominator)))
    testthat::expect_equal(consolidated_test_source(rows), excel_test_json_source(data))
    testthat::expect_equal(serialize(data, NULL), original)
  }
})

testthat::test_that("consolidated CSV retains product/time/percentile keys and common P50 percentage denominators", {
  input <- make_mock_input()
  input$product_outcome_2 <- "R"
  input$p1_initial_remission_p20 <- 90
  input$p1_initial_remission_p50 <- 30
  input$p2_initial_remission_p20 <- 80
  input$p2_initial_remission_p50 <- 70
  input$p1_sustained_remission_1_p50 <- 80.25
  data <- make_session(input = input)
  rows <- session_to_consolidated_rows(data)
  required <- c("session_code", "section", "product_id", "subsection", "question_or_field_id", "response_value",
    "followup_years", "scenario", "percentile", "response_unit", "denominator", "denominator_population", "denominator_status",
    "response_status", "measurement_definition", "time_origin", "time_origin_status", "outcome", "component_code", "response_index", "record_type", "source_schema_version",
    "response_type", "category", "category_label", "is_historical")
  testthat::expect_setequal(names(rows), required)
  testthat::expect_true(all(rows$session_code == data$metadata$session_code))
  testthat::expect_true(all(c("0", "1", "2", "3", "Closing") %in% rows$section))
  estimates <- rows[rows$question_or_field_id == "conditional_sustained_control" & rows$record_type == "response", ]
  for (id in 1:2) {
    product <- estimates[estimates$product_id == as.character(id), ]
    testthat::expect_equal(nrow(product), 15L)
    testthat::expect_setequal(product$followup_years, c("1", "2", "5", "10", "20"))
    testthat::expect_setequal(product$percentile, c("p20", "p50", "p80"))
    testthat::expect_true(all(product$denominator == as.character(c(30, 70)[[id]])))
    testthat::expect_true(all(product$denominator_status == "valid"))
    testthat::expect_true(all(product$response_unit == "percentage"))
    testthat::expect_true(all(product$denominator_population == "initial_responders_under_p50_initial_success"))
    testthat::expect_true(all(product$measurement_definition == "conditional_sustained_art_free_viral_control"))
    testthat::expect_true(all(product$time_origin == "initial_confirmation_of_viral_control"))
  }
  keys <- paste(estimates$session_code, estimates$product_id, estimates$followup_years, estimates$percentile)
  testthat::expect_false(anyDuplicated(keys) > 0L)
  value <- estimates$response_value[estimates$product_id == "1" & estimates$followup_years == "1" & estimates$percentile == "p50"]
  testthat::expect_equal(value, "80.25")
  testthat::expect_equal(session_consolidated_filename(data), "REALISE_Interview_EXP-TEST-001_Consolidated.csv")
  for (denominator in c(NA_real_, 0, 30.5)) {
    input$p1_initial_remission_p50 <- denominator
    rows <- session_to_consolidated_rows(make_session(input = input))
    unsupported <- rows[rows$product_id == "1" & !is.na(rows$product_id) & rows$question_or_field_id == "conditional_sustained_control", ]
    testthat::expect_false(any(unsupported$response_status == "valid"))
    testthat::expect_true(all(unsupported$denominator_status == if (is.na(denominator)) "required" else if (denominator == 0) "undefined" else "invalid"))
    testthat::expect_equal(unsupported$response_value[unsupported$followup_years == "1" & unsupported$percentile == "p50"], "80.25")
  }
  stale <- data
  stale$products[[1]]$outcome_assessments[[1]]$conditional_sustained_control[[2]]$p20 <- 100
  stale$products[[1]]$outcome_assessments[[1]]$durability_measurement$denominator <- 90
  stale$products[[1]]$outcome_assessments[[1]]$validation <- list(status = "valid", sustained_control = list(status = "valid"))
  rows <- session_to_consolidated_rows(stale)
  observed <- rows[rows$product_id == "1" & !is.na(rows$product_id) & rows$question_or_field_id == "conditional_sustained_control", ]
  testthat::expect_false(any(observed$response_status == "valid"))
  testthat::expect_true(all(observed$denominator == "30"))
  testthat::expect_equal(observed$response_value[observed$followup_years == "2" & observed$percentile == "p20"], "100")
})

testthat::test_that("consolidated CSV preserves repeated administrations, missing and zero values, literal text and complete source JSON", {
  with_temporary_directory(function(directory) {
    data <- make_session()
    literal <- "=SUM(A1:A2), quoted \"text\"\nSecond line with \u03b1"
    data$products[[1]]$eligibility$other <- literal
    data$products[[1]]$eligibility$cd4 <- "Not applicable"
    data$products[[1]]$eligibility$pregnancy <- ""
    data$products[[1]]$outcome_assessments[[1]]$conditional_sustained_control[[1]]$p50 <- 0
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
    age <- selected[selected$question_or_field_id == "eligibility.other", ]
    testthat::expect_equal(gsub("\r\n", "\n", age$response_value, fixed = TRUE), literal)
    testthat::expect_equal(selected$response_status[selected$question_or_field_id == "eligibility.cd4"], "not_applicable")
    testthat::expect_equal(selected$response_status[selected$question_or_field_id == "eligibility.pregnancy"], "unanswered")
    zero <- selected[selected$question_or_field_id == "conditional_sustained_control" & selected$followup_years == "1" & selected$percentile == "p50", ]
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

testthat::test_that("consolidated scenario rows agree with normalized rows without percentile assumptions", {
  data <- make_session()
  numeric <- function(value) list(type = "numeric", value = value, category = NULL)
  category <- function(value) list(type = "category", value = NULL, category = value)
  data$products[[1]]$art_free_control_length <- list(pessimistic = category("less_than_1"),
    realistic = numeric(8), optimistic = category("more_than_20"))
  data$products[[1]]$delivery$followup_frequency <- list(pessimistic = numeric(1),
    realistic = unanswered_scenario_response(), optimistic = category("more_than_12"))
  data$products[[1]]$regimen$inpatient_admissions <- list(pessimistic = category("more_than_10"),
    realistic = numeric(2), optimistic = numeric(0))
  data$products[[1]]$regimen$outpatient_visits <- list(pessimistic = numeric(10),
    realistic = numeric(4), optimistic = unanswered_scenario_response())
  rows <- session_to_consolidated_rows(data)
  normalized <- scenario_response_rows(data)
  selected <- rows[!is.na(rows$response_type), ]
  testthat::expect_equal(nrow(selected), 42L)
  testthat::expect_true(all(is.na(selected$percentile)))
  testthat::expect_false(any(selected$is_historical))
  testthat::expect_true(all(selected$source_schema_version == "2.5.0"))
  keys <- paste(selected$session_code, selected$product_id, selected$question_or_field_id, selected$scenario)
  normalized_keys <- paste(normalized$session_code, normalized$product_id, normalized$question_id, normalized$scenario)
  testthat::expect_false(anyDuplicated(keys) > 0L)
  testthat::expect_setequal(keys, normalized_keys)
  normalized <- normalized[match(keys, normalized_keys), ]
  for (field in c("response_type", "category", "category_label", "response_status"))
    testthat::expect_equal(selected[[field]], normalized[[field]], info = field)
  testthat::expect_equal(selected$response_unit, normalized$unit)
  testthat::expect_equal(selected$response_value, as.character(normalized$response_value))
  zero <- selected[selected$product_id == "1" & selected$question_or_field_id == "regimen.inpatient_admissions" & selected$scenario == "optimistic", ]
  testthat::expect_equal(zero$response_value, "0")
  testthat::expect_equal(zero$response_type, "numeric")
  testthat::expect_true(is.na(zero$category))
  unanswered <- selected[selected$product_id == "1" & selected$question_or_field_id == "delivery.followup_frequency" & selected$scenario == "realistic", ]
  testthat::expect_true(is.na(unanswered$response_value))
  testthat::expect_equal(unanswered$response_status, "unanswered")
  testthat::expect_equal(consolidated_test_source(rows), excel_test_json_source(data))
})

testthat::test_that("schema 2.4 consolidated rows preserve old monitoring and encounter text as history", {
  old <- make_session()
  old$metadata$schema_version <- "2.4.0"
  for (id in seq_along(old$products)) {
    old$products[[id]]$art_free_control_length <- NULL
    old$products[[id]]$delivery$followup_frequency <- NULL
    old$products[[id]]$delivery$long_term_monitoring <- c("enhanced", "other")
    old$products[[id]]$delivery$long_term_monitoring_other <- "  Monitoring originally described in free text\nSecond line, quoted \"exactly\"  "
    old$products[[id]]$regimen$inpatient_admissions <- "  2 planned; another if needed  "
    old$products[[id]]$regimen$outpatient_visits <- "20 plus visits as needed"
  }
  original <- serialize(old, NULL)
  rows <- session_to_consolidated_rows(old)
  testthat::expect_false(any(rows$response_type %in% c("numeric", "category", "unanswered")))
  initial <- rows[!is.na(rows$product_id) & rows$product_id == "1" & rows$question_or_field_id == "initial_success", ]
  testthat::expect_equal(initial$percentile, c("p20", "p50", "p80"))
  testthat::expect_equal(initial$response_value, c("25", "40", "80"))
  testthat::expect_true(all(rows$subsection[rows$question_or_field_id == "conditional_sustained_control"] == "3.2.3"))
  testthat::expect_equal(serialize(old, NULL), original)
  restored <- as_revised_session_data(old)
  rows <- session_to_consolidated_rows(restored)
  for (field in c("delivery.long_term_monitoring_other", "regimen.inpatient_admissions", "regimen.outpatient_visits")) {
    historical <- rows[!is.na(rows$product_id) & rows$product_id == "1" & rows$question_or_field_id == field & rows$is_historical, ]
    testthat::expect_equal(nrow(historical), 1L)
    testthat::expect_equal(historical$source_schema_version, "2.4.0")
    testthat::expect_true(is.na(historical$scenario))
    testthat::expect_equal(historical$response_type, "historical_text")
    expected <- switch(field, delivery.long_term_monitoring_other = old$products[[1]]$delivery$long_term_monitoring_other,
      regimen.inpatient_admissions = old$products[[1]]$regimen$inpatient_admissions,
      regimen.outpatient_visits = old$products[[1]]$regimen$outpatient_visits)
    testthat::expect_equal(historical$response_value, expected)
  }
  active <- rows[!is.na(rows$response_type) & rows$record_type == "response", ]
  testthat::expect_true(all(active$response_type == "unanswered"))
  testthat::expect_true(all(is.na(active$response_value)))
  testthat::expect_equal(consolidated_test_source(rows)$legacy_session, excel_test_json_source(old))
})

testthat::test_that("invalid scenario shapes are retained in source and never exported as observations", {
  data <- make_session()
  data$products[[1]]$regimen$inpatient_admissions$pessimistic <- list(type = "numeric", value = 11, category = NULL)
  data$products[[1]]$delivery$followup_frequency$realistic <- list(type = "numeric", value = "3", category = NULL)
  data$products[[1]]$art_free_control_length$optimistic <- list(type = "category", value = 20, category = "more_than_20")
  rows <- session_to_consolidated_rows(data)
  invalid <- rows[!is.na(rows$response_type) & rows$response_type == "invalid", ]
  testthat::expect_equal(nrow(invalid), 3L)
  testthat::expect_true(all(invalid$response_status == "invalid"))
  testthat::expect_true(all(is.na(invalid$response_value)))
  testthat::expect_true(all(is.na(invalid$category)))
  testthat::expect_equal(consolidated_test_source(rows), excel_test_json_source(data))
  blocks <- interview_workbook_sections(data)[["Product 1"]]$blocks
  displayed <- unlist(lapply(blocks, function(block) block$rows), recursive = TRUE, use.names = FALSE)
  testthat::expect_equal(sum(displayed == "Invalid response (retained in source data)"), 3L)
})
