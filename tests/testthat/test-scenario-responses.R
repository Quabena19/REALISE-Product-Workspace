scenario_test_numeric <- function(value) list(type = "numeric", value = value, category = NULL)
scenario_test_category <- function(category) list(type = "category", value = NULL, category = category)
scenario_test_unanswered <- function() list(type = "unanswered", value = NULL, category = NULL)
scenario_test_names <- c("pessimistic", "realistic", "optimistic")
scenario_test_questions <- c("art_free_control_length", "followup_frequency", "inpatient_admissions", "outpatient_visits")

scenario_test_triplet <- function(pessimistic, realistic, optimistic) {
  list(pessimistic = pessimistic, realistic = realistic, optimistic = optimistic)
}

scenario_test_set <- function(input, id, question, responses) {
  for (scenario in scenario_test_names) {
    input[[paste0("p", id, "_", question, "_", scenario)]] <- responses[[scenario]]
  }
  input
}

scenario_test_product_responses <- function(product, question) {
  if (question == "art_free_control_length") return(product$art_free_control_length)
  if (question == "followup_frequency") return(product$delivery$followup_frequency)
  product$regimen[[question]]
}

testthat::test_that("all three scenario answers remain independent across questions and products", {
  input <- make_mock_input(5)
  for (id in 1:5) {
    for (question in scenario_test_questions) {
      # Deliberately not sorted: these are scenario judgments, not percentiles.
      input <- scenario_test_set(input, id, question, scenario_test_triplet(
        scenario_test_numeric(id), scenario_test_numeric(id + 2L), scenario_test_numeric(id + 1L)))
    }
  }
  data <- make_session(5, input)
  for (id in 1:5) {
    for (question in scenario_test_questions) {
      expected <- scenario_test_triplet(scenario_test_numeric(id),
        scenario_test_numeric(id + 2L), scenario_test_numeric(id + 1L))
      testthat::expect_equal(collect_scenario_responses(input, id, question), expected,
        info = paste(id, question))
      actual <- scenario_test_product_responses(data$products[[id]], question)
      if (question == "art_free_control_length" && input[[paste0("product_outcome_", id)]] != "R") {
        testthat::expect_null(actual)
      } else {
        testthat::expect_named(actual, scenario_test_names)
        testthat::expect_equal(actual, expected, info = paste(id, question))
      }
    }
  }
  testthat::expect_length(validate_session_data(data)$errors, 0L)
  input$p1_followup_frequency_realistic <- scenario_test_category("more_than_12")
  changed <- make_session(5, input)
  testthat::expect_equal(changed$products[[1]]$delivery$followup_frequency$pessimistic,
    data$products[[1]]$delivery$followup_frequency$pessimistic)
  testthat::expect_equal(changed$products[[1]]$delivery$followup_frequency$optimistic,
    data$products[[1]]$delivery$followup_frequency$optimistic)
  testthat::expect_equal(changed$products[2:5], data$products[2:5])
})

testthat::test_that("zero, category and unanswered responses retain their distinct meanings", {
  input <- make_mock_input()
  expected <- scenario_test_triplet(scenario_test_numeric(0),
    scenario_test_category("more_than_10"), scenario_test_unanswered())
  for (question in c("inpatient_admissions", "outpatient_visits")) {
    input <- scenario_test_set(input, 1, question, expected)
    testthat::expect_equal(collect_scenario_responses(input, 1, question), expected)
  }
  data <- make_session(input = input)
  for (question in c("inpatient_admissions", "outpatient_visits")) {
    actual <- data$products[[1]]$regimen[[question]]
    testthat::expect_identical(actual$pessimistic$type, "numeric")
    testthat::expect_equal(actual$pessimistic$value, 0)
    testthat::expect_null(actual$pessimistic$category)
    testthat::expect_identical(actual$realistic$type, "category")
    testthat::expect_null(actual$realistic$value)
    testthat::expect_identical(actual$realistic$category, "more_than_10")
    testthat::expect_equal(actual$optimistic, scenario_test_unanswered())
  }
  rows <- scenario_response_rows(data)
  rows <- rows[rows$product_id == 1L & rows$question_id == "regimen.inpatient_admissions", , drop = FALSE]
  testthat::expect_equal(rows$scenario, scenario_test_names)
  testthat::expect_equal(rows$response_type, c("numeric", "category", "unanswered"))
  testthat::expect_equal(rows$response_value, c(0, NA_real_, NA_real_))
  testthat::expect_equal(rows$category, c(NA_character_, "more_than_10", NA_character_))
  testthat::expect_equal(rows$response_status, c("recorded", "recorded", "unanswered"))
  testthat::expect_equal(collect_scenario_responses(list(), 1, "followup_frequency"),
    scenario_test_triplet(scenario_test_unanswered(), scenario_test_unanswered(), scenario_test_unanswered()))
})

testthat::test_that("scenario validation enforces each question's exact numeric and category domain", {
  domains <- list(
    art_free_control_length = list(maximum = 20, categories = c("less_than_1", "more_than_20")),
    followup_frequency = list(maximum = 12, categories = "more_than_12"),
    inpatient_admissions = list(maximum = 10, categories = "more_than_10"),
    outpatient_visits = list(maximum = 10, categories = "more_than_10")
  )
  for (question in names(domains)) {
    domain <- domains[[question]]
    valid_values <- c(1, domain$maximum,
      if (question %in% c("inpatient_admissions", "outpatient_visits")) 0 else numeric(0))
    for (value in valid_values) {
      testthat::expect_length(validate_scenario_response(scenario_test_numeric(value), question), 0L)
    }
    for (category in domain$categories) {
      testthat::expect_length(validate_scenario_response(scenario_test_category(category), question), 0L)
    }
    testthat::expect_length(validate_scenario_response(scenario_test_unanswered(), question), 0L)
    invalid_values <- list(-1, domain$maximum + 1, 1.5, Inf, NaN, "1", TRUE, c(1, 2), list(1))
    if (!question %in% c("inpatient_admissions", "outpatient_visits")) invalid_values <- c(invalid_values, list(0))
    for (value in invalid_values) {
      testthat::expect_gt(length(validate_scenario_response(scenario_test_numeric(value), question)), 0L)
    }
    for (category in setdiff(c("less_than_1", "more_than_20", "more_than_12", "more_than_10", "zero", "unknown"), domain$categories)) {
      testthat::expect_gt(length(validate_scenario_response(scenario_test_category(category), question)), 0L)
    }
  }
})

testthat::test_that("contradictory or malformed typed responses cannot become valid observations", {
  invalid <- list(
    3, "more_than_10", TRUE,
    list(type = "numeric", value = 3, category = "more_than_10"),
    list(type = "category", value = 3, category = "more_than_10"),
    list(type = "unanswered", value = 0, category = NULL),
    list(type = "unanswered", value = NULL, category = "more_than_10"),
    list(type = "numeric", value = NULL, category = NULL),
    list(type = "category", value = NULL, category = NULL),
    list(type = "numeric", value = 3),
    list(type = "category", category = "more_than_10"),
    list(type = "unanswered"),
    list(type = "numeric", value = 3, category = NULL, extra = "unsupported"),
    list(type = c("numeric", "category"), value = 3, category = NULL),
    list(type = "category", value = NULL, category = c("more_than_10", "more_than_10")),
    list(type = "unsupported", value = NULL, category = NULL)
  )
  for (response in invalid) {
    testthat::expect_gt(length(validate_scenario_response(response, "inpatient_admissions")), 0L)
  }
  input <- make_mock_input()
  input$p1_inpatient_admissions_realistic <- scenario_test_numeric(11)
  testthat::expect_gt(length(validate_session_data(make_session(input = input))$errors), 0L)
})

testthat::test_that("inactive length of ART free control remains a draft and contributes no active rows", {
  input <- make_mock_input()
  expected <- scenario_test_triplet(scenario_test_category("less_than_1"),
    scenario_test_numeric(8), scenario_test_category("more_than_20"))
  input <- scenario_test_set(input, 1, "art_free_control_length", expected)
  active <- make_session(input = input)
  testthat::expect_equal(active$products[[1]]$art_free_control_length, expected)
  active_rows <- scenario_response_rows(active)
  for (outcome in c("E", "U")) {
    input$product_outcome_1 <- outcome
    inactive <- make_session(input = input)
    testthat::expect_null(inactive$products[[1]]$art_free_control_length)
    for (scenario in scenario_test_names) {
      input_id <- paste0("p1_art_free_control_length_", scenario)
      testthat::expect_equal(inactive$products[[1]]$input_state[[input_id]], expected[[scenario]])
      testthat::expect_equal(session_to_input_values(inactive)[[input_id]], expected[[scenario]])
    }
    rows <- scenario_response_rows(inactive)
    testthat::expect_equal(nrow(rows), nrow(active_rows) - 3L)
    testthat::expect_false(any(rows$product_id == 1L & rows$question_id == "art_free_control_length"))
    testthat::expect_equal(as.list(rows[rows$product_id != 1L, , drop = FALSE]),
      as.list(active_rows[active_rows$product_id != 1L, , drop = FALSE]))
    testthat::expect_equal(inactive$products[2:3], active$products[2:3])
  }
  input$product_outcome_1 <- "R"
  testthat::expect_equal(make_session(input = input)$products[[1]], active$products[[1]])
})

testthat::test_that("schema 2.5 JSON recovery round trips every scenario response type and inactive draft", {
  with_temporary_directory(function(directory) {
    input <- make_mock_input(5)
    cases <- list(
      art_free_control_length = scenario_test_triplet(scenario_test_category("less_than_1"),
        scenario_test_numeric(13), scenario_test_category("more_than_20")),
      followup_frequency = scenario_test_triplet(scenario_test_category("more_than_12"),
        scenario_test_unanswered(), scenario_test_numeric(12)),
      inpatient_admissions = scenario_test_triplet(scenario_test_numeric(0),
        scenario_test_numeric(10), scenario_test_category("more_than_10")),
      outpatient_visits = scenario_test_triplet(scenario_test_category("more_than_10"),
        scenario_test_numeric(0), scenario_test_numeric(1))
    )
    for (id in 1:5) for (question in names(cases)) {
      input <- scenario_test_set(input, id, question, cases[[question]])
    }
    input$p5_outpatient_visits_optimistic <- scenario_test_unanswered()
    original <- make_session(5, input)
    testthat::expect_identical(original$metadata$schema_version, "2.5.0")
    path <- file.path(directory, "scenario-current.json")
    write_session_json(original, path)
    restored <- read_session_for_restore(path)
    testthat::expect_null(restored$legacy_session)
    for (id in 1:5) for (question in names(cases)) for (scenario in scenario_test_names) {
      input_id <- paste0("p", id, "_", question, "_", scenario)
      testthat::expect_equal(restored$input_values[[input_id]], input[[input_id]], info = input_id)
    }
    rebuilt <- assemble_session_data(restored$input_values, restored$n_products, restored$started_at,
      APP_CONFIG, legacy_session = restored$legacy_session)
    for (field in c("opening", "expert_profile", "component_review", "products", "closing")) {
      testthat::expect_equal(rebuilt[[field]], original[[field]], info = field)
    }
    testthat::expect_equal(scenario_response_rows(rebuilt), scenario_response_rows(original))
  })
})

testthat::test_that("malformed schema 2.5 scenario sources stay archived while controls restore unanswered", {
  with_temporary_directory(function(directory) {
    for (kind in c("active_response", "inactive_draft", "triplet_shape", "unknown_scenario",
                   "missing_scenario", "missing_triplet")) {
      original <- make_session()
      if (kind == "active_response") {
        original$products[[1]]$regimen$inpatient_admissions$realistic <- scenario_test_numeric(11)
        original$products[[1]]$input_state$p1_inpatient_admissions_realistic <- scenario_test_numeric(11)
        expected_unanswered <- "p1_inpatient_admissions_realistic"
      } else if (kind == "inactive_draft") {
        # Product 2 has eradication as its intended outcome; a bad hidden draft
        # must be recoverable even though it cannot enter active response rows.
        original$products[[2]]$input_state$p2_art_free_control_length_pessimistic <-
          list(type = "numeric", value = 7, category = "more_than_20")
        expected_unanswered <- "p2_art_free_control_length_pessimistic"
      } else if (kind == "triplet_shape") {
        original$products[[1]]$delivery$followup_frequency <- 7
        expected_unanswered <- paste0("p1_followup_frequency_", scenario_test_names)
      } else if (kind == "unknown_scenario") {
        original$products[[1]]$delivery$followup_frequency$unsupported <- scenario_test_numeric(4)
        expected_unanswered <- character(0)
      } else if (kind == "missing_scenario") {
        original$products[[1]]$delivery$followup_frequency$optimistic <- NULL
        expected_unanswered <- "p1_followup_frequency_optimistic"
      } else {
        original$products[[1]]$delivery$followup_frequency <- NULL
        expected_unanswered <- paste0("p1_followup_frequency_", scenario_test_names)
      }
      path <- file.path(directory, paste0(kind, ".json"))
      write_session_json(original, path)
      source <- jsonlite::read_json(path, simplifyVector = FALSE)
      restored <- read_session_for_restore(path)
      testthat::expect_equal(restored$legacy_session, source, info = kind)
      testthat::expect_match(paste(restored$notes, collapse = " "), "scenario", ignore.case = TRUE)
      for (input_id in expected_unanswered) {
        testthat::expect_equal(restored$input_values[[input_id]], scenario_test_unanswered(), info = input_id)
      }
      rebuilt <- assemble_session_data(restored$input_values, restored$n_products, restored$started_at,
        APP_CONFIG, legacy_session = restored$legacy_session)
      testthat::expect_equal(rebuilt$legacy_session, source, info = kind)
      for (input_id in expected_unanswered) {
        product_id <- as.integer(sub("^p([0-9]+)_.*$", "\\1", input_id))
        testthat::expect_equal(rebuilt$products[[product_id]]$input_state[[input_id]],
          scenario_test_unanswered(), info = input_id)
      }
    }
  })
})

testthat::test_that("current active typed answers take precedence over stale input-state drafts", {
  with_temporary_directory(function(directory) {
    original <- make_session()
    expected <- scenario_test_triplet(scenario_test_category("less_than_1"),
      scenario_test_numeric(8), scenario_test_category("more_than_20"))
    original$products[[1]]$art_free_control_length <- expected
    original$products[[1]]$delivery$followup_frequency$realistic <- scenario_test_category("more_than_12")
    original$products[[1]]$regimen$inpatient_admissions$realistic <- scenario_test_numeric(0)
    for (scenario in scenario_test_names) {
      original$products[[1]]$input_state[[paste0("p1_art_free_control_length_", scenario)]] <- scenario_test_numeric(2)
    }
    original$products[[1]]$input_state$p1_followup_frequency_realistic <- scenario_test_numeric(3)
    original$products[[1]]$input_state$p1_inpatient_admissions_realistic <- scenario_test_category("more_than_10")
    hidden <- scenario_test_category("more_than_20")
    original$products[[2]]$input_state$p2_art_free_control_length_realistic <- hidden
    path <- file.path(directory, "stale-drafts.json")
    write_session_json(original, path)
    restored <- read_session_for_restore(path)
    for (scenario in scenario_test_names) {
      testthat::expect_equal(restored$input_values[[paste0("p1_art_free_control_length_", scenario)]],
        expected[[scenario]])
    }
    testthat::expect_equal(restored$input_values$p1_followup_frequency_realistic,
      scenario_test_category("more_than_12"))
    testthat::expect_equal(restored$input_values$p1_inpatient_admissions_realistic, scenario_test_numeric(0))
    testthat::expect_equal(restored$input_values$p2_art_free_control_length_realistic, hidden)
  })
})

testthat::test_that("a questionnaire archive survives recovery even without a complete legacy session", {
  with_temporary_directory(function(directory) {
    original <- make_session()
    original$products[[1]]$historical_questionnaire_responses <- list(
      source_schema_version = "2.4.0", session_code = original$metadata$session_code,
      delivery = list(long_term_monitoring = "other", long_term_monitoring_other = "Historical follow-up prose"),
      regimen = list(inpatient_admissions = "0 planned", outpatient_visits = "As needed"))
    testthat::expect_null(original$legacy_session)
    path <- file.path(directory, "questionnaire-archive-only.json")
    write_session_json(original, path)
    source <- jsonlite::read_json(path, simplifyVector = FALSE)
    restored <- read_session_for_restore(path)
    testthat::expect_equal(restored$legacy_session$products[[1]]$historical_questionnaire_responses,
      source$products[[1]]$historical_questionnaire_responses)
    rebuilt <- assemble_session_data(restored$input_values, restored$n_products, restored$started_at,
      APP_CONFIG, legacy_session = restored$legacy_session)
    testthat::expect_equal(rebuilt$products[[1]]$historical_questionnaire_responses,
      source$products[[1]]$historical_questionnaire_responses)
  })
})

testthat::test_that("schema 2.4 recovery preserves percentiles and eligibility and archives replaced questions verbatim", {
  with_temporary_directory(function(directory) {
    input <- make_mock_input()
    input$p1_initial_remission_p20 <- 0
    input$p1_initial_remission_p50 <- 43
    input$p1_initial_remission_p80 <- NA_real_
    input$p1_sustained_remission_20_p20 <- 12.345
    input$p1_sustained_remission_20_p50 <- 0
    input$p1_sustained_remission_20_p80 <- NA_real_
    input$p1_eligibility_age <- c("minors", "over_65")
    input$p1_eligibility_pregnancy <- "uncertain"
    # Construct the former questionnaire shape explicitly, independent of the
    # new collection contract. Historical prose includes meaningful zero text.
    original <- make_session(input = input)
    original$metadata$schema_version <- "2.4.0"
    for (id in seq_along(original$products)) {
      product <- original$products[[id]]
      product$art_free_control_length <- NULL
      product$delivery$followup_frequency <- NULL
      product$delivery$long_term_monitoring <- I(input[[paste0("p", id, "_long_term_monitoring")]])
      product$delivery$long_term_monitoring_other <- paste0("Follow-up prose ", id, ": every 3 to 4 months\nThen as needed")
      product$regimen$inpatient_admissions <- if (id == 1L) "0 planned; another if clinically required" else paste(id, "planned admissions")
      product$regimen$outpatient_visits <- paste0(id, " to ", id + 3L, "; visits as needed")
      product$input_state <- product$input_state[!grepl(
        "_(art_free_control_length|followup_frequency|inpatient_admissions|outpatient_visits)_(pessimistic|realistic|optimistic)$",
        names(product$input_state))]
      original$products[[id]] <- product
    }
    path <- file.path(directory, "former-2.4.json")
    write_session_json(original, path)
    source <- jsonlite::read_json(path, simplifyVector = FALSE)
    restored <- read_session_for_restore(path)
    for (id in seq_along(source$products)) {
      for (question in scenario_test_questions) for (scenario in scenario_test_names) {
        testthat::expect_equal(restored$input_values[[paste0("p", id, "_", question, "_", scenario)]],
          scenario_test_unanswered(), info = paste(id, question, scenario))
      }
      for (input_id in outcome_draft_input_ids(id)) {
        testthat::expect_equal(restored$input_values[[input_id]], input[[input_id]], info = input_id)
      }
    }
    rebuilt <- assemble_session_data(restored$input_values, restored$n_products, restored$started_at,
      APP_CONFIG, legacy_session = restored$legacy_session)
    testthat::expect_equal(rebuilt$legacy_session, source)
    for (id in seq_along(source$products)) {
      product <- rebuilt$products[[id]]
      prior <- source$products[[id]]
      archive <- product$historical_questionnaire_responses
      testthat::expect_equal(archive, list(source_schema_version = "2.4.0",
        session_code = source$metadata$session_code,
        delivery = list(long_term_monitoring = prior$delivery$long_term_monitoring,
          long_term_monitoring_other = prior$delivery$long_term_monitoring_other),
        regimen = list(inpatient_admissions = prior$regimen$inpatient_admissions,
          outpatient_visits = prior$regimen$outpatient_visits)))
      testthat::expect_equal(excel_test_json_source(product$eligibility), prior$eligibility)
      testthat::expect_equal(excel_test_json_source(product$outcome_assessments), prior$outcome_assessments)
      for (question in scenario_test_questions) {
        actual <- scenario_test_product_responses(product, question)
        if (question == "art_free_control_length" && prior$outcome_code != "R") {
          testthat::expect_null(actual)
        } else {
          testthat::expect_equal(actual, scenario_test_triplet(scenario_test_unanswered(),
            scenario_test_unanswered(), scenario_test_unanswered()))
        }
      }
    }
    resaved_path <- file.path(directory, "former-2.4-resaved.json")
    write_session_json(rebuilt, resaved_path)
    recovered <- read_session_for_restore(resaved_path)
    again <- assemble_session_data(recovered$input_values, recovered$n_products, recovered$started_at,
      APP_CONFIG, legacy_session = recovered$legacy_session)
    testthat::expect_equal(again$legacy_session, source)
    for (id in seq_along(source$products)) {
      testthat::expect_equal(again$products[[id]]$historical_questionnaire_responses,
        rebuilt$products[[id]]$historical_questionnaire_responses)
    }
  })
})
