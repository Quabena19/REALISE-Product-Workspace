testthat::test_that("revised sessions retain unaffected profile, declaration, catalogue review, and closing", {
  input <- make_mock_input()
  data <- make_session(input = input)
  testthat::expect_equal(data$metadata$schema_version, APP_CONFIG$schema_version)
  testthat::expect_equal(data$expert_profile$expertise_areas, input$expertise_applies)
  testthat::expect_equal(data$expert_profile$primary_expertise_areas, input$expertise_primary)
  testthat::expect_equal(data$expert_profile$years_cure_related_experience, 12)
  testthat::expect_equal(data$expert_profile$countries_or_regions, input$regions_worked)
  testthat::expect_false(any(c("component_expertise", "other_component_expertise") %in% names(data$expert_profile)))
  testthat::expect_equal(data$opening$financial_interests, "has")
  testthat::expect_equal(data$opening$financial_interests_details, input$financial_interests_details)
  testthat::expect_equal(data$component_review$expert_added_components[[1]]$code, "L")
  testthat::expect_equal(data$component_review$component_refinements[[1]]$recommendation, input$refinement_description_1)
  testthat::expect_equal(data$closing$most_uncertain_or_changeable_judgments, input$closing_uncertain)
  testthat::expect_equal(data$closing$additional_comments_or_revisions, input$closing_other)
  input$missing_components <- "not_sure"
  testthat::expect_equal(make_session(input = input)$component_review$missing_components_response, "not_sure")
  input$missing_components <- "do_not_know"
  testthat::expect_equal(make_session(input = input)$component_review$missing_components_response, "do_not_know")
})

testthat::test_that("three through five products have independent outcome, eligibility, and scenario regimen responses", {
  for (count in 3:5) {
    input <- make_mock_input(count)
    data <- make_session(count, input)
    testthat::expect_length(data$products, count)
    testthat::expect_equal(validate_session_data(data)$status, "ready")
    for (id in seq_len(count)) {
      product <- data$products[[id]]
      testthat::expect_equal(product$product_id, id)
      testthat::expect_false(any(c("short_label", "deep_dive", "biological_eligibility") %in% names(product)))
      testthat::expect_equal(as.character(product$eligibility$age), input[[paste0("p", id, "_eligibility_age")]])
      testthat::expect_equal(names(product$eligibility), c("age", "viral_suppression", "pregnancy", "other"))
      testthat::expect_false(any(c("duration_value", "duration_unit") %in% names(product$regimen)))
      testthat::expect_equal(product$regimen$inpatient_admissions, collect_scenario_responses(input, id, "inpatient_admissions"))
      testthat::expect_false("inpatient_days" %in% names(product$regimen))
      testthat::expect_equal(product$regimen$outpatient_visits, collect_scenario_responses(input, id, "outpatient_visits"))
      testthat::expect_length(product$outcome_assessments, 1L)
    }
  }
  testthat::expect_length(make_session(6)$products, 5L)
})

testthat::test_that("selected components alone create administration rows while inactive text drafts survive", {
  input <- make_mock_input()
  input$p1_administrations_G <- "A dormant single administration"
  input$p1_administration_timing_G <- "At baseline only"
  data <- make_session(input = input)
  for (id in 1:3) {
    product <- data$products[[id]]
    rows <- product$regimen$component_administrations
    testthat::expect_equal(vapply(rows, function(x) x$component_code, character(1)), product$component_codes)
    for (item in rows) {
      testthat::expect_equal(item$number, input[[paste0("p", id, "_administrations_", item$component_code)]])
      testthat::expect_equal(item$administration_timing, input[[paste0("p", id, "_administration_timing_", item$component_code)]])
    }
  }
  testthat::expect_equal(data$products[[1]]$input_state$p1_administrations_G, "A dormant single administration")
  testthat::expect_equal(data$products[[1]]$input_state$p1_administration_timing_G, "At baseline only")
  input$product_components_1 <- c("F", "G")
  edited <- make_session(input = input)
  rows <- edited$products[[1]]$regimen$component_administrations
  testthat::expect_equal(rows[[2]]$number, "A dormant single administration")
  testthat::expect_equal(edited$products[[2]], data$products[[2]])
})

testthat::test_that("selected outcomes retain independent success and durability records and ignore retired dual-outcome input", {
  input <- make_mock_input()
  input$p3_estimate_both <- TRUE
  input$p3_initial_eradication_p80 <- 95
  input$p3_initial_remission_p80 <- 65
  input$p3_failure_eradication_1_p80 <- 5
  data <- make_session(input = input)
  control <- data$products[[3]]$outcome_assessments
  testthat::expect_length(control, 1L)
  testthat::expect_equal(control[[1]]$outcome, "remission")
  testthat::expect_equal(control[[1]]$initial_success$p80, 65)
  testthat::expect_equal(control[[1]]$conditional_sustained_control[[1]]$p80, 85)
  testthat::expect_equal(vapply(control[[1]]$conditional_sustained_control, function(x) x$followup_years, numeric(1)), c(1, 2, 5, 10, 20))
  testthat::expect_false("conditional_failure" %in% names(control[[1]]))
  testthat::expect_true("sustained_control" %in% names(control[[1]]$validation))
  testthat::expect_false("failure" %in% names(control[[1]]$validation))
  testthat::expect_false("estimate_both" %in% names(data$products[[3]]))
  testthat::expect_false("remission_duration_category" %in% names(data$products[[3]]))
  testthat::expect_false("remission_duration_category" %in% names(data$products[[1]]))
  testthat::expect_false(any(grepl("sustained_success|p5|p95|assessment_point", names(control[[1]]))))
  input$product_outcome_3 <- "U"
  input$p3_estimate_both <- TRUE
  uncertain <- make_session(input = input)$products[[3]]
  testthat::expect_length(uncertain$outcome_assessments, 0L)
  testthat::expect_equal(uncertain$input_state$p3_initial_eradication_p80, 95)
  testthat::expect_equal(uncertain$input_state$p3_initial_remission_p80, 65)
  testthat::expect_false(any(session_to_tables(make_session(input = input))$initial_success_estimates$product_id == 3L))
  input$product_outcome_3 <- "E"
  eradication_only <- make_session(input = input)
  testthat::expect_length(eradication_only$products[[3]]$outcome_assessments, 1L)
  testthat::expect_equal(eradication_only$products[[3]]$outcome_assessments[[1]]$outcome, "eradication")
  testthat::expect_equal(eradication_only$products[[3]]$outcome_assessments[[1]]$initial_success$p80, 95)
  testthat::expect_equal(eradication_only$products[[3]]$outcome_assessments[[1]]$conditional_failure[[1]]$p80, 5)
  testthat::expect_true("failure" %in% names(eradication_only$products[[3]]$outcome_assessments[[1]]$validation))
  testthat::expect_false("conditional_sustained_control" %in% names(eradication_only$products[[3]]$outcome_assessments[[1]]))
  testthat::expect_equal(eradication_only$products[[2]], data$products[[2]])
  testthat::expect_false(any(session_to_tables(eradication_only)$initial_success_estimates$product_id == 3L &
                             session_to_tables(eradication_only)$initial_success_estimates$outcome == "remission"))
  input$product_outcome_3 <- "R"
  testthat::expect_equal(make_session(input = input)$products[[3]]$outcome_assessments, control)
})

testthat::test_that("viral-load definitions remain product-specific free text with inactive drafts preserved", {
  input <- make_mock_input(5)
  input$p1_viral_load_threshold <- '<50 copies/mL, sustained; allow "blips"\nReviewed at follow-up'
  data <- make_session(5, input)
  for (id in 1:5) {
    threshold <- input[[paste0("p", id, "_viral_load_threshold")]]
    testthat::expect_equal(data$products[[id]]$viral_load_threshold, if (id == 2L) "" else threshold)
    testthat::expect_equal(data$products[[id]]$input_state[[paste0("p", id, "_viral_load_threshold")]], threshold)
  }
  for (outcome in c("E", "U")) {
    input$product_outcome_1 <- outcome
    switched <- make_session(5, input)
    testthat::expect_equal(switched$products[[1]]$viral_load_threshold, "")
    testthat::expect_equal(switched$products[[1]]$input_state$p1_viral_load_threshold, input$p1_viral_load_threshold)
    testthat::expect_equal(switched$products[[2]], data$products[[2]])
    testthat::expect_equal(session_to_tables(switched)$outcome_definitions$viral_load_threshold[[1]], "")
  }
  input$product_outcome_1 <- "R"
  testthat::expect_equal(make_session(5, input)$products[[1]], data$products[[1]])
  for (response in c("", "Unable to judge", "Threshold depends on the assay and follow-up")) {
    input$p1_viral_load_threshold <- response
    testthat::expect_equal(make_session(5, input)$products[[1]]$viral_load_threshold, response)
    testthat::expect_equal(validate_session_data(make_session(5, input))$status, "ready")
  }
})

testthat::test_that("unanswered success and sustained control differ from explicit zero", {
  input <- make_mock_input()
  input$p1_initial_remission_p80 <- NULL
  input$p1_initial_remission_p50 <- 0
  input$p1_sustained_remission_1_p80 <- NULL
  input$p1_sustained_remission_1_p50 <- 0
  data <- make_session(input = input)
  assessment <- data$products[[1]]$outcome_assessments[[1]]
  testthat::expect_true(is.na(assessment$initial_success$p80))
  testthat::expect_equal(assessment$initial_success$p50, 0)
  testthat::expect_true(is.na(assessment$conditional_sustained_control[[1]]$p80))
  testthat::expect_equal(assessment$conditional_sustained_control[[1]]$p50, 0)
  values <- session_to_input_values(data)
  testthat::expect_true(is.na(values$p1_initial_remission_p80))
  testthat::expect_equal(values$p1_initial_remission_p50, 0)
})

testthat::test_that("all active standard and custom components support Not applicable and arbitrary count/timing text", {
  input <- make_mock_input()
  input$custom_component_name_2 <- "Second custom mechanism"
  input$custom_component_name_3 <- "Third custom mechanism"
  codes <- c(LETTERS[1:10], LETTERS[12:14])
  input$product_components_1 <- codes
  for (code in codes) {
    input[[paste0("p1_administrations_", code)]] <- "Not applicable"
    input[[paste0("p1_administration_timing_", code)]] <- paste("Schedule for", code, "depends on response")
  }
  data <- make_session(input = input)
  rows <- data$products[[1]]$regimen$component_administrations
  testthat::expect_equal(vapply(rows, function(row) row$component_code, character(1)), codes)
  testthat::expect_true(all(vapply(rows, function(row) identical(row$number, "Not applicable"), logical(1))))
  for (row in rows) testthat::expect_equal(row$administration_timing, paste("Schedule for", row$component_code, "depends on response"))
  restored <- session_to_input_values(data)
  for (code in codes) {
    testthat::expect_equal(restored[[paste0("p1_administrations_", code)]], "Not applicable")
    testthat::expect_equal(restored[[paste0("p1_administration_timing_", code)]], paste("Schedule for", code, "depends on response"))
  }
  testthat::expect_equal(validate_session_data(data)$status, "ready")
})

testthat::test_that("clinical eligibility preserves categories, free text, uncertain and unanswered distinctly", {
  input <- make_mock_input()
  input$p1_eligibility_age <- c("minors", "adult_18_65")
  input$p1_eligibility_viral_suppression <- "uncertain"
  input$p1_eligibility_pregnancy <- ""
  input$p1_eligibility_other <- "Individual assessment required"
  data <- make_session(input = input)
  rows <- session_to_tables(data)$biological_eligibility
  rows <- rows[rows$product_id == 1L, ]
  testthat::expect_equal(rows$response_code[rows$domain_code == "age"], c("minors", "adult_18_65"))
  testthat::expect_equal(rows$response_status[rows$domain_code == "viral_suppression"], "uncertain")
  testthat::expect_equal(rows$response_status[rows$domain_code == "pregnancy"], "unanswered")
  testthat::expect_equal(rows$response_text[rows$domain_code == "other"], "Individual assessment required")
  testthat::expect_equal(names(data$products[[1]]$eligibility), c("age", "viral_suppression", "pregnancy", "other"))
  testthat::expect_equal(as.character(data$products[[2]]$eligibility$age), input$p2_eligibility_age)
})

testthat::test_that("normalized tables preserve IDs and separate success from durability without retired fields", {
  data <- make_session()
  tables <- session_to_tables(data)
  required <- c("session", "expertise_areas", "component_review", "component_catalogue", "products",
                "product_components", "outcome_definitions", "delivery_requirements", "delivery_settings",
                "biological_eligibility", "regimen", "scenario_responses", "component_administrations", "initial_success_estimates",
                "durability_estimates", "closing")
  testthat::expect_setequal(names(tables), required)
  testthat::expect_equal(nrow(tables$products), 3L)
  testthat::expect_equal(nrow(tables$product_components), 6L)
  testthat::expect_equal(nrow(tables$component_administrations), 6L)
  testthat::expect_equal(nrow(tables$initial_success_estimates), 3L)
  testthat::expect_equal(nrow(tables$durability_estimates), 15L)
  testthat::expect_false("estimate_both" %in% names(tables$products))
  testthat::expect_equal(tables$outcome_definitions$viral_load_threshold,
    vapply(data$products, function(product) product$viral_load_threshold, character(1)))
  testthat::expect_false("K" %in% tables$component_catalogue$component_code)
  testthat::expect_true(all(c("A", "J", "L") %in% tables$component_catalogue$component_code))
  for (table in tables) {
    testthat::expect_true("session_code" %in% names(table))
    testthat::expect_false(any(grepl("product_label|short_label|assessment_point|p5_percent|p50_percent|p95_percent|inpatient_days", names(table))))
    if (nrow(table)) testthat::expect_true(all(table$session_code == data$metadata$session_code))
    if ("product_id" %in% names(table)) testthat::expect_true(all(table$product_id %in% tables$products$product_id))
  }
  testthat::expect_equal(tables$component_administrations$component_code, tables$product_components$component_code)
  testthat::expect_true(all(tables$durability_estimates$followup_years %in% c(1, 2, 5, 10, 20)))
  testthat::expect_true(all(tables$initial_success_estimates$denominator == 100))
  testthat::expect_true(all(tables$initial_success_estimates$denominator_population == "treated_recipients"))
  remission <- tables$durability_estimates$outcome == "remission"
  testthat::expect_equal(tables$durability_estimates$denominator[remission],
    vapply(tables$durability_estimates$product_id[remission], function(id) data$products[[id]]$outcome_assessments[[1]]$initial_success$p50, numeric(1)))
  testthat::expect_true(all(tables$durability_estimates$denominator[!remission] == 100))
  testthat::expect_true(all(tables$durability_estimates$denominator_population[remission] == "initial_responders_under_p50_initial_success"))
  testthat::expect_true(all(tables$durability_estimates$denominator_population[!remission] == "initial_responders"))
  testthat::expect_true(all(tables$durability_estimates$unit[remission] == "percentage"))
  testthat::expect_true(all(tables$durability_estimates$measurement_definition[remission] == "conditional_sustained_art_free_viral_control"))
  testthat::expect_true(all(tables$durability_estimates$time_origin[remission] == "initial_confirmation_of_viral_control"))
  testthat::expect_equal(tables$durability_estimates$estimate_type,
    ifelse(tables$durability_estimates$outcome == "remission", "conditional_sustained_viral_control_percentage", "cumulative_failure"))
  testthat::expect_false(any(c("remission_duration_category", "remission_duration_label") %in% names(tables$outcome_definitions)))
  testthat::expect_false(any(c("duration_value", "duration_unit") %in% names(tables$regimen)))
  testthat::expect_true(all(tables$durability_estimates$time_origin_status[remission] == "specified"))
  testthat::expect_true(all(tables$durability_estimates$time_origin_status[!remission] == "provisional"))
  for (domain in names(ELIGIBILITY_CHOICES)) {
    rows <- tables$biological_eligibility[tables$biological_eligibility$domain_code == domain, ]
    testthat::expect_true(all(rows$response_code %in% unname(ELIGIBILITY_CHOICES[[domain]])))
  }
  testthat::expect_true(all(c("p20", "p50", "p80", "aspirational", "realistic") %in% names(tables$initial_success_estimates)))
  testthat::expect_true(all(is.na(tables$initial_success_estimates$aspirational)))
})

testthat::test_that("each product uses its P50 initial success for all sustained percentiles without rescaling", {
  input <- make_mock_input()
  input$product_outcome_2 <- "R"
  input$p1_initial_remission_p80 <- 90
  input$p1_initial_remission_p50 <- 30
  input$p2_initial_remission_p80 <- 80
  input$p2_initial_remission_p50 <- 70
  data <- make_session(input = input)
  for (id in 1:2) {
    assessment <- data$products[[id]]$outcome_assessments[[1]]
    measurement <- assessment$durability_measurement
    testthat::expect_equal(measurement$denominator, c(30, 70)[[id]])
    testthat::expect_equal(measurement$denominator_status, "valid")
    testthat::expect_equal(measurement$denominator_population, "initial_responders_under_p50_initial_success")
    testthat::expect_equal(measurement$unit, "percentage")
    testthat::expect_equal(measurement$time_origin, "initial_confirmation_of_viral_control")
  }
  original <- data$products[[1]]$outcome_assessments[[1]]$conditional_sustained_control
  input$p1_initial_remission_p50 <- 70
  changed <- make_session(input = input)
  testthat::expect_equal(changed$products[[1]]$outcome_assessments[[1]]$durability_measurement$denominator, 70)
  testthat::expect_equal(changed$products[[1]]$outcome_assessments[[1]]$conditional_sustained_control, original)
  testthat::expect_equal(changed$products[[2]], data$products[[2]])
  for (denominator in c(NA_real_, 0, 30.5)) {
    input$p1_initial_remission_p50 <- denominator
    recorded <- make_session(input = input)$products[[1]]$outcome_assessments[[1]]
    testthat::expect_equal(recorded$conditional_sustained_control, original)
    testthat::expect_equal(recorded$durability_measurement$denominator_status,
      if (is.na(denominator)) "required" else if (denominator == 0) "undefined" else "invalid")
    testthat::expect_false(recorded$validation$sustained_control$status == "valid")
  }
})

testthat::test_that("historical durability joins require matching session and product keys while archives remain intact", {
  archive <- previous_scenario_session_fixture()
  archive$metadata$session_code <- "FOREIGN-SESSION"
  data <- assemble_session_data(make_mock_input(), 3L, "2026-10-04T12:00:00Z", APP_CONFIG, legacy_session = archive)
  testthat::expect_equal(data$legacy_session, archive)
  testthat::expect_true(all(vapply(data$products, function(product) is.null(product$historical_durability), logical(1))))
  testthat::expect_false(any(session_to_tables(data)$durability_estimates$is_historical))
  testthat::expect_false(any(session_to_consolidated_rows(data)$record_type == "historical_response"))
  archive$metadata$session_code <- data$metadata$session_code
  same <- assemble_session_data(make_mock_input(), 3L, "2026-10-04T12:00:00Z", APP_CONFIG, legacy_session = archive)
  testthat::expect_equal(same$products[[1]]$historical_outcome_assessments$session_code, same$metadata$session_code)
  testthat::expect_true(any(session_to_tables(same)$durability_estimates$is_historical))
})

testthat::test_that("unrelated delivery and monitoring multiselect responses and labels remain unchanged", {
  data <- make_session()
  product <- data$products[[1]]
  testthat::expect_equal(as.character(product$delivery$minimum_setting), c("referral", "hospital"))
  testthat::expect_equal(as.character(product$delivery$immediate_monitoring), c("overnight", "other"))
  testthat::expect_null(product$delivery$long_term_monitoring)
  testthat::expect_equal(product$delivery$followup_frequency, collect_scenario_responses(make_mock_input(), 1L, "followup_frequency"))
  tables <- session_to_tables(data)
  testthat::expect_equal(tables$delivery_settings$setting_code[tables$delivery_settings$product_id == 1L], c("referral", "hospital"))
  testthat::expect_equal(tables$delivery_settings$setting_label[tables$delivery_settings$product_id == 1L], names(MINIMUM_SETTING_CHOICES)[1:2])
  testthat::expect_equal(tables$delivery_requirements$immediate_monitoring[[1]], "overnight | other")
  testthat::expect_equal(sum(tables$delivery_requirements$question_id == "delivery.followup_frequency"), 9L)
  testthat::expect_equal(tables$delivery_requirements$immediate_monitoring_label[[1]], "Overnight inpatient monitoring | Other")
})

testthat::test_that("schema 2.3 archives preserve scenarios, original eligibility and nested histories without inferred percentiles", {
  old <- previous_percentage_session_fixture()
  old$metadata$session_code <- "EXP-TEST-001"
  old$products[[1]]$historical_durability <- list(source_schema_version = "2.0.0", session_code = old$metadata$session_code,
    outcome_assessments = previous_scenario_session_fixture()$products[[1]]$outcome_assessments)
  data <- assemble_session_data(list(session_code = old$metadata$session_code), 3L, "test", legacy_session = old)
  testthat::expect_equal(data$legacy_session, old)
  for (id in seq_along(data$products)) {
    product <- data$products[[id]]
    testthat::expect_equal(product$historical_outcome_assessments$outcome_assessments, old$products[[id]]$outcome_assessments)
    testthat::expect_equal(product$historical_outcome_assessments$input_state, old$products[[id]]$input_state)
    testthat::expect_equal(product$historical_eligibility$eligibility, old$products[[id]]$eligibility)
    testthat::expect_true(all(vapply(product$input_state[outcome_draft_input_ids(id)], is.na, logical(1))))
  }
  testthat::expect_equal(data$products[[1]]$historical_durability, old$products[[1]]$historical_durability)
  again <- assemble_session_data(list(session_code = old$metadata$session_code), 3L, "test", legacy_session = data)
  testthat::expect_equal(again$legacy_session, old)
  testthat::expect_equal(again$products[[1]]$historical_outcome_assessments, data$products[[1]]$historical_outcome_assessments)
  tables <- session_to_tables(again)
  historical <- tables$initial_success_estimates[tables$initial_success_estimates$is_historical, ]
  testthat::expect_true(all(is.na(historical$p20)))
  testthat::expect_true(any(!is.na(historical$realistic)))
  testthat::expect_true(all(tables$biological_eligibility$source_schema_version[tables$biological_eligibility$is_historical] == "2.3.0"))
})

testthat::test_that("malformed current originals remain exact alongside their previous archive", {
  source <- make_session()
  source$legacy_session <- previous_percentage_session_fixture()
  source$products[[1]]$initial_note <- "Unknown field retained in source"
  source$products[[1]]$outcome_assessments[[1]]$initial_success$p50 <- "invalid raw answer"
  testthat::expect_true(requires_session_archive(source))
  data <- assemble_session_data(make_mock_input(), 3L, "test", legacy_session = source)
  testthat::expect_equal(data$legacy_session, source)
  testthat::expect_equal(data$legacy_session$products[[1]]$outcome_assessments[[1]]$initial_success$p50, "invalid raw answer")
})

testthat::test_that("historical dedup removes exact copies while retaining distinct judgments and origins", {
  data <- make_session()
  historical <- previous_percentage_session_fixture()$products[[1]]$outcome_assessments[[1]]
  archive <- list(source_schema_version = "2.3.0", time_origin = "initial_outcome_confirmation",
    time_origin_status = "provisional", outcome_assessments = list(historical))
  data$products[[1]]$historical_outcome_assessments <- archive
  data$products[[1]]$historical_durability <- archive
  rows <- session_to_tables(data)$durability_estimates
  testthat::expect_equal(sum(rows$is_historical), 4L)
  data$products[[1]]$historical_durability$outcome_assessments[[1]]$conditional_sustained_control[[1]]$realistic <- 49
  testthat::expect_equal(sum(session_to_tables(data)$durability_estimates$is_historical), 8L)
  data$products[[1]]$historical_durability <- archive
  data$products[[1]]$historical_durability$time_origin <- "different_recorded_origin"
  testthat::expect_equal(sum(session_to_tables(data)$durability_estimates$is_historical), 8L)
})

testthat::test_that("foreign archive session or product links cannot be relabelled in normalized tables", {
  for (archive_field in c("historical_outcome_assessments", "historical_durability", "historical_eligibility")) {
    data <- make_session()
    data$products[[1]][[archive_field]] <- list(source_schema_version = "2.3.0", session_code = "UNRELATED-SESSION")
    original <- data
    testthat::expect_error(session_to_tables(data), "different interview session", fixed = TRUE)
    testthat::expect_equal(data, original)
  }
  data <- make_session()
  data$products[[1]]$historical_outcome_assessments <- list(source_schema_version = "2.3.0",
    session_code = data$metadata$session_code, outcome_assessments = list(list(product_id = 2L)))
  testthat::expect_error(session_to_tables(data), "different product", fixed = TRUE)
  data$products[[1]]$historical_outcome_assessments$outcome_assessments[[1]]$product_id <- 1L
  testthat::expect_silent(session_to_tables(data))
})

testthat::test_that("direct older normalized exports contain only original historical answers and units", {
  for (source in list(previous_scenario_session_fixture(), previous_sustained_count_session_fixture(), previous_percentage_session_fixture())) {
    original <- source
    tables <- session_to_tables(source)
    testthat::expect_equal(tables$session$source_schema_version, source$metadata$schema_version)
    testthat::expect_equal(tables$session$schema_version, APP_CONFIG$schema_version)
    initial <- tables$initial_success_estimates
    durability <- tables$durability_estimates
    eligibility <- tables$biological_eligibility
    testthat::expect_true(all(initial$is_historical))
    testthat::expect_true(all(durability$is_historical))
    testthat::expect_true(all(eligibility$is_historical))
    testthat::expect_true(all(tables$expertise_areas$is_historical))
    testthat::expect_equal(nrow(initial), sum(vapply(source$products, function(product) length(product$outcome_assessments), integer(1))))
    testthat::expect_equal(nrow(durability), sum(vapply(source$products, function(product)
      sum(vapply(product$outcome_assessments, function(assessment)
        length(assessment$conditional_failure) + length(assessment$conditional_sustained_control), integer(1))), integer(1))))
    testthat::expect_true(all(is.na(initial$p20) & is.na(initial$p50) & is.na(initial$p80)))
    testthat::expect_true(all(is.na(durability$p20) & is.na(durability$p50) & is.na(durability$p80)))
    testthat::expect_true(all(initial$source_schema_version == source$metadata$schema_version))
    control <- durability[durability$outcome == "remission", ]
    if (identical(source$metadata$schema_version, "2.3.0")) {
      testthat::expect_true(all(control$unit == "percentage"))
      testthat::expect_true(all(control$denominator_population == "initial_responders_under_realistic_initial_success"))
    } else testthat::expect_true(all(control$unit == "number_of_individuals"))
    testthat::expect_equal(eligibility$response_text, unlist(lapply(source$products,
      function(product) unname(unlist(product$eligibility))), use.names = FALSE))
    testthat::expect_equal(source, original)
    restored <- as_revised_session_data(source)
    restored_rows <- session_to_tables(restored)$durability_estimates
    testthat::expect_true(any(!restored_rows$is_historical))
    testthat::expect_true(any(restored_rows$is_historical))
  }
})
