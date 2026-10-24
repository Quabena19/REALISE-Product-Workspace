testthat::test_that("JSON upload handler emits correct slider, text, and component restoration messages", {
  with_temporary_directory(function(directory) {
    previous_directory <- getwd()
    setwd(project_root)
    on.exit(setwd(previous_directory), add = TRUE)
    app_environment <- new.env(parent = globalenv())
    source(file.path(project_root, "app.R"), local = app_environment)
    app_environment$APP_CONFIG$local_data_directory <- directory

    restored_input <- make_mock_input(3)
    restored_input$session_code <- "RESTORED-ZERO-001"
    restored_input$p1_initial_remission_p20 <- 0
    restored_input$p1_initial_remission_p50 <- NA_real_
    restored_input$p1_sustained_remission_1_p20 <- 0
    restored_input$p1_sustained_remission_1_p50 <- NA_real_
    restored_input$p1_sustained_remission_20_p80 <- 82.125
    restored_input$p1_viral_load_threshold <- "Below 50 copies/mL, with assay qualifications"
    restored_input$p2_viral_load_threshold <- "Below 200 copies/mL (inactive draft)"
    restored_input$p1_eligibility_age <- c("minors", "adult_18_65")
    restored_input$p1_eligibility_viral_suppression <- "uncertain"
    restored_input$p1_eligibility_pregnancy <- "no"
    restored_input$p1_eligibility_other <- "Additional eligibility qualifications"
    restored_input$p1_administrations_A <- "Not applicable"
    restored_input$p1_administration_timing_A <- "Every 2 weeks for 6 weeks"
    restored_input$p1_inpatient_admissions_realistic <- list(type = "numeric", value = 0, category = NULL)
    restored_input$p1_treatment_duration_pessimistic <- list(type = "category", value = NULL, category = "above_12_months")
    restored_input$p1_treatment_duration_realistic <- list(type = "numeric", value = 12, category = NULL)
    restored_input$p1_treatment_duration_optimistic <- list(type = "category", value = NULL, category = "below_1_month")
    restored_input$p1_outpatient_visits_optimistic <- list(type = "category", value = NULL, category = "more_than_10")
    restored_input$p1_followup_frequency_pessimistic <- list(type = "unanswered", value = NULL, category = NULL)
    restored_input$p2_art_free_control_length_realistic <- list(type = "category", value = NULL, category = "more_than_20")
    record <- make_session(3, restored_input)
    path <- file.path(directory, "restore-session.json")
    write_session_json(record, path)
    upload <- data.frame(name = basename(path), size = file.info(path)$size,
                         type = "application/json", datapath = path, stringsAsFactors = FALSE)

    shiny::testServer(app_environment$server, {
      session$flushReact()
      do.call(session$setInputs, make_mock_input(5))
      session$setInputs(select_product_3 = 1, add_product = 1)
      session$setInputs(add_product = 2)
      testthat::expect_equal(n_products(), 5L)
      testthat::expect_equal(active_product(), 5L)
      messages <- new.env(parent = emptyenv())
      original_send_input_message <- session$sendInputMessage
      session$sendInputMessage <- function(inputId, message) {
        messages[[inputId]] <- message
        original_send_input_message(inputId, message)
      }

      session$setInputs(restore_json = upload)
      session$flushReact()
      testthat::expect_equal(n_products(), 3L)
      testthat::expect_equal(active_product(), 1L)
      testthat::expect_equal(session_started_at(), record$metadata$session_started_at_utc)
      testthat::expect_null(legacy_session())
      testthat::expect_match(restore_message(), "Interview restored.", fixed = TRUE)
      testthat::expect_equal(messages$p1_initial_remission_p20, list(value = 0))
      testthat::expect_equal(messages$p1_initial_remission_p50, list(value = NULL))
      testthat::expect_equal(messages$p1_sustained_remission_1_p20, list(value = 0))
      testthat::expect_equal(messages$p1_sustained_remission_1_p50, list(value = NULL))
      testthat::expect_equal(messages$p1_sustained_remission_20_p80, list(value = 82.125))
      testthat::expect_equal(messages$p5_initial_remission_p20, list(value = NULL))
      testthat::expect_false(any(grepl("remission_duration_category|regimen_duration", ls(messages))))
      testthat::expect_equal(messages$p1_viral_load_threshold$value, restored_input$p1_viral_load_threshold)
      testthat::expect_equal(messages$p2_viral_load_threshold$value, restored_input$p2_viral_load_threshold)
      testthat::expect_equal(messages$p5_viral_load_threshold$value, "")
      testthat::expect_false(any(grepl("_estimate_both$", ls(messages))))
      testthat::expect_equal(messages$p1_eligibility_age$value, c("minors", "adult_18_65"))
      testthat::expect_equal(messages$p1_eligibility_viral_suppression$value, "uncertain")
      testthat::expect_equal(messages$p1_eligibility_pregnancy$value, "no")
      testthat::expect_equal(messages$p1_eligibility_other$value, "Additional eligibility qualifications")
      testthat::expect_false(any(grepl("eligibility_(cd4|early_treatment)$|_(initial|sustained|failure)_.+_(aspirational|realistic)$", ls(messages))))
      testthat::expect_equal(messages$p1_administrations_A$value, "Not applicable")
      testthat::expect_equal(messages$p1_administration_timing_A$value, "Every 2 weeks for 6 weeks")
      for (input_id in c(paste0("p1_treatment_duration_", SCENARIO_RESPONSE_KEYS),
                         "p1_inpatient_admissions_realistic", "p1_outpatient_visits_optimistic",
                         "p1_followup_frequency_pessimistic", "p2_art_free_control_length_realistic")) {
        testthat::expect_equal(messages[[input_id]], list(value = restored_input[[input_id]]), info = input_id)
      }
      testthat::expect_equal(messages$p5_inpatient_admissions_realistic,
        list(value = list(type = "unanswered", value = NULL, category = NULL)))
      for (scenario in SCENARIO_RESPONSE_KEYS) testthat::expect_equal(
        messages[[paste0("p5_treatment_duration_", scenario)]], list(value = unanswered_scenario_response()))
      testthat::expect_false("p1_inpatient_days" %in% ls(messages))
      testthat::expect_equal(messages$product_components_2$value, c("G", "L"))
      testthat::expect_equal(messages$product_components_5$value, character(0))
      testthat::expect_equal(messages$p5_administrations_A$value, "")
      testthat::expect_false(any(grepl("^product_label_|assessment_point|^component_expertise$|prob_", ls(messages))))
      testthat::expect_match(messages$product_components_2$options, "Expert-added component", fixed = TRUE)

      # MockShinySession does not run browser input bindings. Acknowledge the
      # emitted values to exercise the server's catalogue-pending state and data.
      values <- read_session_for_restore(path)$input_values
      do.call(session$setInputs, values)
      for (field in c("opening", "expert_profile", "component_review", "products", "closing")) {
        testthat::expect_equal(current_session()[[field]], record[[field]], info = field)
      }
      testthat::expect_length(restored_component_selections(), 0L)
      before_bad_upload <- current_session()$products
      broken_path <- file.path(directory, "broken-session.json")
      writeLines("{not valid JSON", broken_path)
      bad_upload <- upload
      bad_upload$name <- basename(broken_path)
      bad_upload$datapath <- broken_path
      session$setInputs(restore_json = bad_upload)
      testthat::expect_match(restore_message(), "could not be restored", fixed = TRUE)
      testthat::expect_equal(current_session()$products, before_bad_upload)
      testthat::expect_equal(n_products(), 3L)

      contradictory <- record
      contradictory$products[[1]]$eligibility$age <- c("minors", "uncertain")
      contradictory_path <- file.path(directory, "contradictory-eligibility.json")
      write_session_json(contradictory, contradictory_path)
      bad_upload$name <- basename(contradictory_path)
      bad_upload$datapath <- contradictory_path
      session$setInputs(restore_json = bad_upload)
      testthat::expect_match(restore_message(), "invalid clinical eligibility", fixed = TRUE)
      testthat::expect_equal(current_session()$products, before_bad_upload)
      testthat::expect_equal(n_products(), 3L)
      testthat::expect_equal(active_product(), 1L)

      mixed_history <- record
      mixed_history$products[[1]]$historical_outcome_assessments <- list(
        source_schema_version = "2.3.0", session_code = "A-DIFFERENT-INTERVIEW",
        outcome_assessments = previous_percentage_session_fixture()$products[[1]]$outcome_assessments)
      mixed_path <- file.path(directory, "mixed-interview-history.json")
      write_session_json(mixed_history, mixed_path)
      bad_upload$name <- basename(mixed_path)
      bad_upload$datapath <- mixed_path
      session$setInputs(restore_json = bad_upload)
      testthat::expect_match(restore_message(), "different interview session", fixed = TRUE)
      testthat::expect_equal(current_session()$products, before_bad_upload)
      testthat::expect_equal(n_products(), 3L)
      testthat::expect_equal(active_product(), 1L)
    })
  })
})

testthat::test_that("current schema recovery preserves every percentile, blank, zero and categorical answer", {
  with_temporary_directory(function(directory) {
    input <- make_mock_input(5)
    input$p1_initial_remission_p20 <- 0
    input$p1_initial_remission_p50 <- 43
    input$p1_initial_remission_p80 <- NA_real_
    input$p1_sustained_remission_20_p20 <- 12.345
    input$p1_sustained_remission_20_p50 <- 0
    input$p1_sustained_remission_20_p80 <- NA_real_
    input$p2_initial_remission_p20 <- 37 # Inactive outcome draft.
    input$p5_failure_eradication_20_p80 <- 103 # Invalid inactive draft stays exact.
    input$p4_eligibility_age <- c("minors", "over_65")
    input$p4_eligibility_viral_suppression <- c("suppressed", "unsuppressed")
    input$p4_eligibility_pregnancy <- "uncertain"
    input$p4_eligibility_other <- "Additional eligibility: first line\nsecond line"
    input$p5_eligibility_age <- character(0)
    input$p5_eligibility_viral_suppression <- character(0)
    input$p5_eligibility_pregnancy <- ""
    input$p5_eligibility_other <- ""
    original <- make_session(5, input)
    path <- file.path(directory, "current.json")
    write_session_json(original, path)
    restored <- read_session_for_restore(path)
    values <- restored$input_values
    for (id in c("p1_initial_remission_p20", "p1_initial_remission_p50", "p1_initial_remission_p80",
                 "p1_sustained_remission_20_p20", "p1_sustained_remission_20_p50", "p1_sustained_remission_20_p80",
                 "p2_initial_remission_p20", "p5_failure_eradication_20_p80",
                 "p4_eligibility_age", "p4_eligibility_viral_suppression", "p4_eligibility_pregnancy",
                 "p4_eligibility_other", "p5_eligibility_age", "p5_eligibility_viral_suppression",
                 "p5_eligibility_pregnancy", "p5_eligibility_other")) {
      testthat::expect_equal(values[[id]], input[[id]], info = id)
    }
    testthat::expect_false(is_legacy_session(original))
    testthat::expect_true(is_percentile_session(original))
    testthat::expect_null(restored$legacy_session)
    rebuilt <- assemble_session_data(values, restored$n_products, restored$started_at,
      APP_CONFIG, legacy_session = restored$legacy_session)
    for (field in c("opening", "expert_profile", "component_review", "products", "closing")) {
      testthat::expect_equal(rebuilt[[field]], original[[field]], info = field)
    }
  })
})

testthat::test_that("all supported older schemas archive source without inferring new answers", {
  with_temporary_directory(function(directory) {
    schemas <- c("1.0.0", "1.1.0", "1.2.0", "1.3.0", "1.4.0", "2.0.0", "2.1.0", "2.2.0", "2.3.0")
    for (schema in schemas) {
      original <- if (startsWith(schema, "1.")) previous_revised_session_fixture() else
        if (schema == "2.3.0") previous_percentage_session_fixture() else previous_scenario_session_fixture()
      original$metadata$schema_version <- schema
      original$expert_profile$expertise_areas <- c("hiv_cure_basic_science", "clinical_pharmacology",
        "industry_product_development", "regulatory_gene_cell", "other")
      original$expert_profile$primary_expertise_areas <- c("clinical_pharmacology", "hiv_cure_basic_science")
      original$products[[1]]$eligibility$age <- "Exact original narrative, not an age category"
      original$products[[1]]$eligibility$cd4 <- "CD4 text remains historical"
      original$legacy_session <- list(source = "Nested archive remains intact", explicit_zero = 0, unanswered = NULL)
      path <- file.path(directory, paste0(schema, ".json"))
      write_session_json(original, path)
      source <- jsonlite::read_json(path, simplifyVector = FALSE)
      restored <- read_session_for_restore(path)
      values <- restored$input_values
      testthat::expect_equal(restored$legacy_session, source, info = schema)
      testthat::expect_match(paste(restored$notes, collapse = " "), "no retired selection was merged", fixed = TRUE)
      testthat::expect_equal(values$expertise_applies, c("hiv_cure_basic_science", "other"), info = schema)
      testthat::expect_equal(values$expertise_primary, "hiv_cure_basic_science", info = schema)
      for (product_id in seq_len(APP_CONFIG$maximum_product_count)) {
        prefix <- paste0("p", product_id, "_")
        testthat::expect_true(all(vapply(values[outcome_draft_input_ids(product_id)], function(value) is.na(value), logical(1))), info = schema)
        testthat::expect_identical(values[[paste0(prefix, "eligibility_age")]], character(0), info = schema)
        testthat::expect_identical(values[[paste0(prefix, "eligibility_viral_suppression")]], character(0), info = schema)
        testthat::expect_identical(values[[paste0(prefix, "eligibility_pregnancy")]], "", info = schema)
        testthat::expect_identical(values[[paste0(prefix, "eligibility_other")]], "", info = schema)
      }
      testthat::expect_equal(values$financial_interests, clean_text(source$opening$financial_interests)[1], info = schema)
      testthat::expect_equal(values$p1_administrations_A, clean_text(source$products[[1]]$regimen$component_administrations[[1]]$number)[1], info = schema)
      rebuilt <- assemble_session_data(values, restored$n_products, restored$started_at,
        APP_CONFIG, legacy_session = restored$legacy_session)
      testthat::expect_equal(rebuilt$legacy_session, source, info = schema)
      archive <- rebuilt$products[[1]]$historical_outcome_assessments
      if (length(source$products[[1]]$outcome_assessments)) {
        testthat::expect_equal(archive$source_schema_version, schema, info = schema)
        testthat::expect_equal(archive$outcome_assessments, source$products[[1]]$outcome_assessments, info = schema)
        testthat::expect_equal(archive$input_state, source$products[[1]]$input_state, info = schema)
      }
      resaved_path <- file.path(directory, paste0(schema, "-resaved.json"))
      write_session_json(rebuilt, resaved_path)
      recovered <- read_session_for_restore(resaved_path)
      again <- assemble_session_data(recovered$input_values, recovered$n_products, recovered$started_at,
        APP_CONFIG, legacy_session = recovered$legacy_session)
      testthat::expect_equal(again$legacy_session, source, info = schema)
      testthat::expect_equal(again$products[[1]]$historical_outcome_assessments,
        jsonlite::read_json(resaved_path, simplifyVector = FALSE)$products[[1]]$historical_outcome_assessments, info = schema)
      testthat::expect_equal(again$products[[1]]$historical_durability,
        jsonlite::read_json(resaved_path, simplifyVector = FALSE)$products[[1]]$historical_durability, info = schema)
    }
  })
})

testthat::test_that("contradictory or malformed new eligibility imports fail without rewriting source", {
  with_temporary_directory(function(directory) {
    examples <- list(
      list(domain = "age", value = c("minors", "uncertain")),
      list(domain = "age", value = c("minors", "minors")),
      list(domain = "age", value = "unknown age category"),
      list(domain = "age", value = list(list("minors"))),
      list(domain = "viral_suppression", value = c("suppressed", "uncertain")),
      list(domain = "viral_suppression", value = TRUE),
      list(domain = "pregnancy", value = c("yes", "no")),
      list(domain = "pregnancy", value = "No relevant restriction"),
      list(domain = "other", value = list("text in an unsupported array"))
    )
    for (index in seq_along(examples)) {
      example <- examples[[index]]
      data <- make_session()
      data$products[[1]]$eligibility[[example$domain]] <- example$value
      path <- file.path(directory, paste0("malformed-", index, ".json"))
      write_session_json(data, path)
      before <- readLines(path, warn = FALSE)
      testthat::expect_error(read_session_for_restore(path), "invalid clinical eligibility")
      testthat::expect_identical(readLines(path, warn = FALSE), before)
    }
  })
})

testthat::test_that("malformed numeric sources are archived and exact numeric invalid drafts remain recoverable", {
  with_temporary_directory(function(directory) {
    original <- make_session()
    original$products[[1]]$outcome_assessments[[1]]$initial_success$p20 <- "Not a numeric estimate"
    original$products[[1]]$input_state$p1_initial_remission_p20 <- "Not a numeric estimate"
    original$products[[1]]$input_state$p1_sustained_remission_1_p20 <- TRUE
    original$products[[1]]$input_state$p1_sustained_remission_2_p20 <- "30"
    original$products[[1]]$input_state$p1_sustained_remission_5_p20 <- list(30)
    original$products[[1]]$input_state$p1_initial_eradication_p80 <- 107
    original$products[[1]]$input_state$p1_failure_eradication_20_p20 <- 7.25
    path <- file.path(directory, "invalid-estimates.json")
    write_session_json(original, path)
    source <- jsonlite::read_json(path, simplifyVector = FALSE)
    restored <- read_session_for_restore(path)
    testthat::expect_equal(restored$legacy_session, source)
    testthat::expect_true(is.na(restored$input_values$p1_initial_remission_p20))
    for (year in c(1L, 2L, 5L)) testthat::expect_true(is.na(restored$input_values[[paste0("p1_sustained_remission_", year, "_p20")]]))
    testthat::expect_equal(restored$input_values$p1_initial_eradication_p80, 107)
    testthat::expect_equal(restored$input_values$p1_failure_eradication_20_p20, 7.25)
    testthat::expect_match(paste(restored$notes, collapse = " "), "Malformed estimate values", fixed = TRUE)
    rebuilt <- assemble_session_data(restored$input_values, restored$n_products, restored$started_at,
      APP_CONFIG, legacy_session = restored$legacy_session)
    testthat::expect_equal(rebuilt$legacy_session, source)

    # A newly malformed current source must also survive when it already carries
    # an earlier archive. Unwrapping only that older archive would lose its raw value.
    original$legacy_session <- previous_scenario_session_fixture()
    write_session_json(original, path)
    source_with_history <- jsonlite::read_json(path, simplifyVector = FALSE)
    recovered <- read_session_for_restore(path)
    rebuilt <- assemble_session_data(recovered$input_values, recovered$n_products, recovered$started_at,
      APP_CONFIG, legacy_session = recovered$legacy_session)
    testthat::expect_equal(rebuilt$legacy_session, source_with_history)
    write_session_json(rebuilt, path)
    recovered_again <- read_session_for_restore(path)
    again <- assemble_session_data(recovered_again$input_values, recovered_again$n_products, recovered_again$started_at,
      APP_CONFIG, legacy_session = recovered_again$legacy_session)
    testthat::expect_equal(again$legacy_session, source_with_history)
  })
})

testthat::test_that("nested histories from another interview or product cannot replace a restored session", {
  with_temporary_directory(function(directory) {
    original <- make_session()
    assessment <- previous_percentage_session_fixture()$products[[1]]$outcome_assessments
    cases <- list(
      list(field = "historical_outcome_assessments", value = list(source_schema_version = "2.3.0",
        session_code = "OTHER-INTERVIEW", outcome_assessments = assessment), message = "different interview session"),
      list(field = "historical_durability", value = list(source_schema_version = "2.3.0",
        session_code = original$metadata$session_code, product_id = 2L,
        outcome_assessments = assessment), message = "different product"),
      list(field = "historical_eligibility", value = list(source_schema_version = "2.3.0",
        session_code = "OTHER-INTERVIEW", eligibility = list(age = "Original text")), message = "different interview session"),
      list(field = "historical_questionnaire_responses", value = list(source_schema_version = "2.4.0",
        session_code = "OTHER-INTERVIEW", regimen = list(inpatient_admissions = "0 planned")),
        message = "different interview session")
    )
    for (index in seq_along(cases)) {
      example <- cases[[index]]
      data <- original
      data$products[[1]][[example$field]] <- example$value
      path <- file.path(directory, paste0("mixed-history-", index, ".json"))
      write_session_json(data, path)
      source <- readLines(path, warn = FALSE)
      testthat::expect_error(read_session_for_restore(path), example$message)
      testthat::expect_identical(readLines(path, warn = FALSE), source)
    }

    original$products[[1]]$historical_outcome_assessments <- list(source_schema_version = "2.3.0",
      session_code = original$metadata$session_code, product_id = 1L, outcome_assessments = assessment)
    path <- file.path(directory, "matching-history.json")
    write_session_json(original, path)
    restored <- read_session_for_restore(path)
    testthat::expect_equal(restored$input_values$p1_initial_remission_p50,
      original$products[[1]]$outcome_assessments[[1]]$initial_success$p50)
    testthat::expect_equal(restored$legacy_session$products[[1]]$historical_outcome_assessments,
      jsonlite::read_json(path, simplifyVector = FALSE)$products[[1]]$historical_outcome_assessments)
  })
})
