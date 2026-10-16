testthat::test_that("manual export creates JSON, linked revised CSVs, and validation without overwrite", {
  with_temporary_directory(function(directory) {
    data <- make_session(5)
    saved <- save_interview_files(data, config = APP_CONFIG, root_directory = directory)
    testthat::expect_match(basename(saved), "^EXP-TEST-001_[0-9]{8}_[0-9]{6}")
    expected <- c(interview_workbook_filename(data), session_consolidated_filename(data), "session.json", paste0(names(session_to_tables(data)), ".csv"), "validation_report.txt")
    testthat::expect_true(all(file.exists(file.path(saved, expected))))
    products <- utils::read.csv(file.path(saved, "products.csv"), stringsAsFactors = FALSE)
    success <- utils::read.csv(file.path(saved, "initial_success_estimates.csv"), stringsAsFactors = FALSE)
    failure <- utils::read.csv(file.path(saved, "durability_estimates.csv"), stringsAsFactors = FALSE)
    administrations <- utils::read.csv(file.path(saved, "component_administrations.csv"), stringsAsFactors = FALSE)
    testthat::expect_equal(nrow(products), 5L)
    testthat::expect_equal(nrow(success), 5L)
    testthat::expect_equal(nrow(failure), 20L)
    testthat::expect_equal(failure$estimate_type,
      ifelse(failure$outcome == "remission", "conditional_sustained_viral_control_percentage", "cumulative_failure"))
    remission_row <- failure[failure$product_id == 1L & failure$followup_years == 1L, ]
    testthat::expect_equal(remission_row$aspirational, 95)
    testthat::expect_equal(remission_row$realistic, 85)
    testthat::expect_equal(nrow(administrations), 12L)
    for (table in list(success, failure, administrations)) {
      testthat::expect_true(all(table$product_id %in% products$product_id))
      testthat::expect_true(all(table$session_code == "EXP-TEST-001"))
    }
    json <- jsonlite::read_json(file.path(saved, "session.json"))
    testthat::expect_equal(json$metadata$schema_version, APP_CONFIG$schema_version)
    testthat::expect_equal(json$products[[5]]$regimen$outpatient_visits, "20 plus visits as needed")
    testthat::expect_false(any(c("duration_value", "duration_unit") %in% names(json$products[[1]]$regimen)))
    testthat::expect_false("remission_duration_category" %in% names(json$products[[1]]))
    testthat::expect_equal(json$products[[1]]$outcome_assessments[[1]]$conditional_sustained_control[[1]]$aspirational, 95)
    testthat::expect_false("conditional_failure" %in% names(json$products[[1]]$outcome_assessments[[1]]))
    testthat::expect_equal(json$products[[1]]$viral_load_threshold, data$products[[1]]$viral_load_threshold)
    testthat::expect_equal(json$products[[2]]$viral_load_threshold, "")
    testthat::expect_equal(json$products[[2]]$input_state$p2_viral_load_threshold,
      data$products[[2]]$input_state$p2_viral_load_threshold)
    definitions <- utils::read.csv(file.path(saved, "outcome_definitions.csv"), stringsAsFactors = FALSE)
    testthat::expect_equal(definitions$viral_load_threshold,
      vapply(data$products, function(product) product$viral_load_threshold, character(1)))
    recovered <- read_session_for_restore(file.path(saved, "session.json"))
    testthat::expect_equal(recovered$input_values$p1_viral_load_threshold, json$products[[1]]$viral_load_threshold)
    testthat::expect_equal(recovered$input_values$p2_viral_load_threshold,
      json$products[[2]]$input_state$p2_viral_load_threshold)
    testthat::expect_true(any(grepl("Status: ready", readLines(file.path(saved, "validation_report.txt")), fixed = TRUE)))
    second <- save_interview_files(data, config = APP_CONFIG, root_directory = directory)
    testthat::expect_false(identical(saved, second))
    testthat::expect_true(file.exists(file.path(saved, "session.json")))
  })
})

testthat::test_that("JSON, CSV, ZIP, autosave and recovery retain revised and inactive responses", {
  with_temporary_directory(function(directory) {
    input <- make_mock_input(5)
    input$p1_initial_eradication_aspirational <- 90
    input$p1_initial_eradication_realistic <- 70
    input$p1_administrations_G <- "Dormant schedule draft"
    input$p1_administration_timing_G <- "Every two weeks"
    input$p1_viral_load_threshold <- '<50 copies/mL, sustained; allow "blips"\nReviewed at follow-up'
    input$p2_viral_load_threshold <- "Below 200 copies/mL, pending selection of viral control"
    data <- make_session(5, input)
    path <- write_autosave(data, directory)
    restored <- read_session_for_restore(path)
    testthat::expect_equal(restored$n_products, 5L)
    testthat::expect_length(restored$notes, 0L)
    testthat::expect_equal(restored$started_at, data$metadata$session_started_at_utc)
    rebuilt <- assemble_session_data(restored$input_values, restored$n_products, restored$started_at,
                                     APP_CONFIG, legacy_session = restored$legacy_session)
    for (field in c("opening", "expert_profile", "component_review", "products", "closing")) {
      testthat::expect_equal(rebuilt[[field]], data[[field]], info = field)
    }
    testthat::expect_equal(restored$input_values$p1_initial_eradication_aspirational, 90)
    testthat::expect_equal(restored$input_values$p1_administrations_G, "Dormant schedule draft")
    testthat::expect_equal(restored$input_values$p1_administration_timing_G, "Every two weeks")
    testthat::expect_false(any(grepl("remission_duration_category|regimen_duration", names(restored$input_values))))
    testthat::expect_equal(restored$input_values$p1_viral_load_threshold, input$p1_viral_load_threshold)
    testthat::expect_equal(restored$input_values$p2_viral_load_threshold, input$p2_viral_load_threshold)
    tables <- session_to_tables(rebuilt)
    testthat::expect_false(any(tables$initial_success_estimates$product_id == 1L & tables$initial_success_estimates$outcome == "eradication"))
    testthat::expect_false(any(tables$component_administrations$product_id == 1L & tables$component_administrations$component_code == "G"))
    testthat::expect_false("remission_duration_category" %in% names(tables$outcome_definitions))
    testthat::expect_equal(tables$outcome_definitions$viral_load_threshold[[1]], input$p1_viral_load_threshold)
    testthat::expect_equal(tables$outcome_definitions$viral_load_threshold[[2]], "")
    bundle <- file.path(directory, "bundle.zip")
    create_export_zip(rebuilt, bundle, APP_CONFIG)
    testthat::expect_setequal(zip::zip_list(bundle)$filename,
      c(interview_workbook_filename(rebuilt), session_consolidated_filename(rebuilt), "session.json", paste0(names(tables), ".csv"), "validation_report.txt"))
    extracted <- file.path(directory, "extracted")
    zip::unzip(bundle, exdir = extracted)
    zipped_json <- jsonlite::read_json(file.path(extracted, "session.json"))
    testthat::expect_equal(zipped_json$products[[1]]$viral_load_threshold, input$p1_viral_load_threshold)
    testthat::expect_equal(zipped_json$products[[2]]$input_state$p2_viral_load_threshold, input$p2_viral_load_threshold)
    zipped_definitions <- utils::read.csv(file.path(extracted, "outcome_definitions.csv"), stringsAsFactors = FALSE)
    testthat::expect_equal(zipped_definitions$viral_load_threshold,
      vapply(rebuilt$products, function(product) product$viral_load_threshold, character(1)))
    testthat::expect_equal(read_session_for_restore(file.path(extracted, "session.json"))$input_values$p1_viral_load_threshold,
      input$p1_viral_load_threshold)
    revised <- make_session(5, utils::modifyList(restored$input_values, list(product_outcome_1 = "E", product_components_1 = c("A", "G"))))
    testthat::expect_equal(revised$products[[1]]$outcome_assessments[[1]]$initial_success$aspirational, 90)
    testthat::expect_equal(revised$products[[1]]$regimen$component_administrations[[2]]$number, "Dormant schedule draft")
    control <- make_session(5, utils::modifyList(restored$input_values, list(product_outcome_2 = "R")))
    testthat::expect_equal(control$products[[2]]$viral_load_threshold, input$p2_viral_load_threshold)
    testthat::expect_equal(control$products[[1]], rebuilt$products[[1]])
  })
})

testthat::test_that("JSON null means unanswered while zero remains zero after save and recovery", {
  with_temporary_directory(function(directory) {
    input <- make_mock_input()
    input$p1_initial_remission_aspirational <- NA_real_
    input$p1_initial_remission_realistic <- 0
    input$p1_sustained_remission_1_aspirational <- NA_real_
    input$p1_sustained_remission_1_realistic <- 0
    input$years_experience <- NA_real_
    path <- file.path(directory, "missingness.json")
    write_session_json(make_session(input = input), path)
    json <- jsonlite::read_json(path)
    testthat::expect_null(json$products[[1]]$outcome_assessments[[1]]$initial_success$aspirational)
    testthat::expect_equal(json$products[[1]]$outcome_assessments[[1]]$initial_success$realistic, 0)
    original_json <- json
    tables <- session_to_tables(json)
    testthat::expect_true("years_cure_related_experience" %in% names(tables$session))
    testthat::expect_true(is.na(tables$session$years_cure_related_experience))
    initial <- tables$initial_success_estimates[tables$initial_success_estimates$product_id == 1L, ]
    durability <- tables$durability_estimates[tables$durability_estimates$product_id == 1L & tables$durability_estimates$followup_years == 1L, ]
    testthat::expect_true(is.na(initial$aspirational))
    testthat::expect_equal(initial$realistic, 0)
    testthat::expect_true(is.na(durability$aspirational))
    testthat::expect_equal(durability$realistic, 0)
    testthat::expect_equal(durability$denominator_status, "undefined")
    testthat::expect_false(durability$validation_status == "valid")
    testthat::expect_equal(json, original_json)
    restored <- read_session_for_restore(path)$input_values
    testthat::expect_true(is.na(restored$p1_initial_remission_aspirational))
    testthat::expect_equal(restored$p1_initial_remission_realistic, 0)
    testthat::expect_true(is.na(restored$p1_sustained_remission_1_aspirational))
    testthat::expect_equal(restored$p1_sustained_remission_1_realistic, 0)
  })
})

testthat::test_that("monitoring JSON arrays and multiselect choices retain unchanged behavior", {
  with_temporary_directory(function(directory) {
    input <- make_mock_input()
    input$p3_immediate_monitoring <- character(0)
    input$p3_long_term_monitoring <- character(0)
    path <- file.path(directory, "monitoring.json")
    write_session_json(make_session(input = input), path)
    json <- jsonlite::read_json(path)
    for (field in c("immediate_monitoring", "long_term_monitoring")) {
      for (id in 1:3) {
        testthat::expect_true(is.list(json$products[[id]]$delivery[[field]]))
        testthat::expect_length(json$products[[id]]$delivery[[field]], c(2L, 1L, 0L)[[id]])
      }
    }
    restored <- read_session_for_restore(path)
    for (id in 1:3) for (field in c("minimum_setting", "immediate_monitoring", "long_term_monitoring")) {
      name <- paste0("p", id, "_", field)
      testthat::expect_equal(restored$input_values[[name]], input[[name]])
    }
  })
})

testthat::test_that("genuine schema 1.0 and 1.1 records remain exact archived history and custom K remaps only for editing", {
  with_temporary_directory(function(directory) {
    for (schema in c("1.0.0", "1.1.0")) {
      legacy <- legacy_session_fixture()
      legacy$metadata$schema_version <- schema
      path <- file.path(directory, paste0(schema, ".json"))
      write_session_json(legacy, path)
      original <- jsonlite::read_json(path)
      restored <- read_session_for_restore(path)
      testthat::expect_equal(restored$legacy_session, original)
      testthat::expect_equal(restored$input_values$product_components_3, c("F", "L"))
      testthat::expect_equal(restored$input_values$custom_component_name_1, "Legacy expert component")
      testthat::expect_true(is.na(restored$input_values$p1_initial_remission_aspirational))
      testthat::expect_false("p1_remission_duration_category" %in% names(restored$input_values))
      testthat::expect_true(is.na(restored$input_values$p1_sustained_remission_1_aspirational))
      rebuilt <- assemble_session_data(restored$input_values, restored$n_products, restored$started_at,
                                       APP_CONFIG, legacy_session = restored$legacy_session)
      testthat::expect_equal(rebuilt$legacy_session, original)
      testthat::expect_equal(unlist(rebuilt$legacy_session$products[[3]]$component_codes), c("F", "K"))
      testthat::expect_equal(rebuilt$legacy_session$products[[1]]$deep_dive$probability_estimates[[1]]$p50_percent, 50)
      testthat::expect_false("K" %in% session_to_tables(rebuilt)$component_catalogue$component_code)
      saved <- file.path(directory, paste0(schema, "-resaved.json"))
      write_session_json(rebuilt, saved)
      testthat::expect_equal(read_session_for_restore(saved)$legacy_session, original)
    }
  })
})

testthat::test_that("genuine schema 1.2 through 1.4 history retains Q3, labels, percentiles and retired ART without reinterpretation", {
  with_temporary_directory(function(directory) {
    for (schema in c("1.2.0", "1.3.0", "1.4.0")) {
      previous <- previous_revised_session_fixture()
      previous$metadata$schema_version <- schema
      if (schema != "1.4.0") for (id in 1:5) {
        previous$products[[id]]$delivery$minimum_setting <- "hospital"
        previous$products[[id]]$delivery$immediate_monitoring <- "overnight"
        previous$products[[id]]$delivery$long_term_monitoring <- "enhanced"
      }
      path <- file.path(directory, paste0(schema, ".json"))
      write_session_json(previous, path)
      original <- jsonlite::read_json(path)
      restored <- read_session_for_restore(path)
      testthat::expect_equal(restored$legacy_session, original)
      testthat::expect_equal(restored$n_products, 5L)
      testthat::expect_equal(restored$input_values$product_components_3, c("F", "J"))
      testthat::expect_equal(restored$input_values$product_components_2, c("G", "L"))
      testthat::expect_false(any(grepl("^product_label_|assessment_point|^component_expertise$|prob_", names(restored$input_values))))
      testthat::expect_true(is.na(restored$input_values$p1_initial_remission_aspirational))
      testthat::expect_false("p1_remission_duration_category" %in% names(restored$input_values))
      testthat::expect_true(is.na(restored$input_values$p1_sustained_remission_1_aspirational))
      testthat::expect_equal(restored$input_values$p1_eligibility_age, "")
      testthat::expect_false("p1_inpatient_days" %in% names(restored$input_values))
      rebuilt <- assemble_session_data(restored$input_values, restored$n_products, restored$started_at,
                                       APP_CONFIG, legacy_session = restored$legacy_session)
      testthat::expect_equal(rebuilt$legacy_session, original)
      testthat::expect_equal(rebuilt$legacy_session$expert_profile$component_expertise, original$expert_profile$component_expertise)
      testthat::expect_equal(rebuilt$legacy_session$products[[1]]$short_label, "Complete product 1")
      testthat::expect_equal(rebuilt$legacy_session$products[[1]]$deep_dive$outcome_definition$assessment_point_value, 12)
      testthat::expect_true("K" %in% unlist(rebuilt$legacy_session$products[[3]]$component_codes))
      testthat::expect_false("K" %in% rebuilt$products[[3]]$component_codes)
      resaved <- file.path(directory, paste0(schema, "-resaved.json"))
      write_session_json(rebuilt, resaved)
      testthat::expect_equal(read_session_for_restore(resaved)$legacy_session, original)
    }
  })
})

testthat::test_that("genuine schema 2.0 recovery preserves remission losses as history and leaves new percentages unanswered", {
  with_temporary_directory(function(directory) {
    fixture <- dget(file.path(project_root, "tests", "fixtures", "schema-2.0-session.R"))
    previous <- fixture$session
    previous$legacy_session <- previous_revised_session_fixture()
    testthat::expect_false(is_legacy_session(previous))
    path <- file.path(directory, "schema-2.0.json")
    write_session_json(previous, path)
    original <- jsonlite::read_json(path)
    restored <- read_session_for_restore(path)
    testthat::expect_equal(restored$legacy_session, original)
    testthat::expect_equal(restored$n_products, 5L)
    retired <- grep("_inpatient_days$|_estimate_both$|_remission_duration_category$|_regimen_duration_(value|unit)$", names(fixture$input_values), value = TRUE)
    for (name in setdiff(names(fixture$input_values), c("interview_date", retired))) {
      remission_loss <- grepl("_failure_remission_", name, fixed = TRUE)
      restored_name <- if (remission_loss) sub("_failure_remission_", "_sustained_remission_", name, fixed = TRUE) else name
      expected_value <- if (remission_loss) NA_real_ else fixture$input_values[[name]]
      testthat::expect_equal(restored$input_values[[restored_name]], expected_value, info = name)
    }
    testthat::expect_false(any(grepl("_inpatient_days$", names(restored$input_values))))
    testthat::expect_false(any(grepl("remission_duration_category|regimen_duration|failure_remission", names(restored$input_values))))
    rebuilt <- assemble_session_data(restored$input_values, restored$n_products, restored$started_at,
                                     APP_CONFIG, legacy_session = restored$legacy_session)
    testthat::expect_equal(rebuilt$metadata$schema_version, APP_CONFIG$schema_version)
    testthat::expect_equal(rebuilt$legacy_session, original)
    testthat::expect_equal(rebuilt$legacy_session$products[[1]]$regimen$inpatient_days, "2 to 3")
    testthat::expect_equal(rebuilt$legacy_session$legacy_session, original$legacy_session)
    testthat::expect_equal(rebuilt$products[[1]]$outcome_assessments[[1]]$initial_success$realistic, 41)
    testthat::expect_false("inpatient_days" %in% names(rebuilt$products[[1]]$regimen))
    testthat::expect_false("inpatient_days" %in% names(session_to_tables(rebuilt)$regimen))
    validation <- validate_session_data(rebuilt)
    testthat::expect_length(validation$errors, 0L)
    testthat::expect_true(any(grepl("multiple of 5", validation$warnings, fixed = TRUE)))
    saved <- file.path(directory, "schema-2.3.json")
    write_session_json(rebuilt, saved)
    recovered <- read_session_for_restore(saved)
    testthat::expect_equal(recovered$legacy_session, original)
    testthat::expect_equal(recovered$input_values$p1_initial_remission_realistic, 41)
    testthat::expect_equal(recovered$input_values$p1_administration_timing_A,
                           fixture$input_values$p1_administration_timing_A)
    migrated_direct <- as_revised_session_data(previous)
    testthat::expect_equal(migrated_direct$legacy_session, previous)
    testthat::expect_equal(excel_test_json_source(list(products = migrated_direct$products)),
      excel_test_json_source(list(products = rebuilt$products)))
  })
})

testthat::test_that("older sessions without a viral-load field restore blank definitions and clear existing text", {
  with_temporary_directory(function(directory) {
    old <- make_session()
    for (id in seq_along(old$products)) {
      old$products[[id]]$viral_load_threshold <- NULL
      old$products[[id]]$input_state[[paste0("p", id, "_viral_load_threshold")]] <- NULL
    }
    path <- file.path(directory, "before-viral-load-question.json")
    write_session_json(old, path)
    restored <- read_session_for_restore(path)
    testthat::expect_length(restored$notes, 0L)
    testthat::expect_false(any(grepl("_estimate_both$", names(restored$input_values))))
    existing <- make_mock_input(5)
    for (name in names(restored$input_values)) existing[[name]] <- restored$input_values[[name]]
    rebuilt <- assemble_session_data(existing, restored$n_products, restored$started_at,
      APP_CONFIG, legacy_session = restored$legacy_session)
    for (id in 1:5) testthat::expect_equal(restored$input_values[[paste0("p", id, "_viral_load_threshold")]], "")
    for (id in 1:3) {
      testthat::expect_equal(rebuilt$products[[id]]$viral_load_threshold, "")
      testthat::expect_equal(rebuilt$products[[id]]$input_state[[paste0("p", id, "_viral_load_threshold")]], "")
      testthat::expect_equal(rebuilt$products[[id]]$outcome_assessments, old$products[[id]]$outcome_assessments)
    }
    testthat::expect_true(all(session_to_tables(rebuilt)$outcome_definitions$viral_load_threshold == ""))
    testthat::expect_equal(validate_session_data(rebuilt)$status, "ready")
  })
})

testthat::test_that("older remission loss and sustained-count records remain exact history without populating new percentages", {
  with_temporary_directory(function(directory) {
    for (schema in c("2.0.0", "2.1.0", "2.2.0")) {
      previous <- if (schema == "2.2.0") previous_sustained_count_session_fixture() else previous_scenario_session_fixture()
      previous$metadata$schema_version <- schema
      field <- if (schema == "2.2.0") "conditional_sustained_control" else "conditional_failure"
      draft <- if (schema == "2.2.0") "sustained_remission_" else "failure_remission_"
      remission <- which(vapply(previous$products[[1]]$outcome_assessments, function(item) item$outcome == "remission", logical(1)))
      historical_rows <- previous$products[[1]]$outcome_assessments[[remission]][[field]]
      historical_rows[[1]]$aspirational <- 0
      historical_rows[[1]]$realistic <- 100
      historical_rows[[2]]$aspirational <- 13
      historical_rows[[2]]$realistic <- NA_real_
      historical_rows[[3]]$aspirational <- 7.5
      previous$products[[1]]$outcome_assessments[[remission]][[field]] <- historical_rows
      for (row in historical_rows) for (scenario in c("aspirational", "realistic")) {
        previous$products[[1]]$input_state[[paste0("p1_", draft, row$followup_years, "_", scenario)]] <- row[[scenario]]
      }
      previous$products[[2]]$input_state[[paste0("p2_", draft, "1_aspirational")]] <- 13
      previous$products[[2]]$input_state[[paste0("p2_", draft, "1_realistic")]] <- NA_real_
      path <- file.path(directory, paste0("migration-", schema, ".json"))
      write_session_json(previous, path)
      original <- jsonlite::read_json(path)
      restored <- read_session_for_restore(path)
      testthat::expect_equal(restored$legacy_session, original)
      values <- restored$input_values
      testthat::expect_true(is.na(values$p1_sustained_remission_1_aspirational))
      testthat::expect_true(is.na(values$p1_sustained_remission_1_realistic))
      testthat::expect_true(is.na(values$p1_sustained_remission_2_aspirational))
      testthat::expect_true(is.na(values$p1_sustained_remission_2_realistic))
      testthat::expect_true(is.na(values$p1_sustained_remission_5_aspirational))
      testthat::expect_true(is.na(values$p2_sustained_remission_1_aspirational))
      testthat::expect_true(is.na(values$p2_sustained_remission_1_realistic))
      testthat::expect_equal(values$p2_failure_eradication_1_aspirational,
        previous$products[[2]]$input_state$p2_failure_eradication_1_aspirational)
      testthat::expect_false(any(grepl("failure_remission|remission_duration_category|regimen_duration", names(values))))
      rebuilt <- assemble_session_data(values, restored$n_products, restored$started_at,
        APP_CONFIG, legacy_session = restored$legacy_session)
      testthat::expect_equal(rebuilt$legacy_session$products[[1]]$regimen$duration_value,
        original$products[[1]]$regimen$duration_value)
      testthat::expect_equal(rebuilt$legacy_session$products[[1]]$remission_duration_category,
        original$products[[1]]$remission_duration_category)
      history <- rebuilt$products[[1]]$historical_durability
      testthat::expect_equal(history$source_schema_version, schema)
      testthat::expect_equal(history$outcome_assessments, original$products[[1]]$outcome_assessments[remission])
      table <- session_to_tables(rebuilt)$durability_estimates
      historical_row <- table[table$product_id == 1L & table$followup_years == 2L & table$is_historical, ]
      testthat::expect_equal(historical_row$aspirational, 13)
      testthat::expect_true(is.na(historical_row$realistic))
      testthat::expect_equal(historical_row$unit, "number_of_individuals")
      testthat::expect_true(is.na(rebuilt$products[[1]]$outcome_assessments[[1]]$conditional_sustained_control[[3]]$aspirational))
      testthat::expect_length(validate_session_data(rebuilt)$errors, 0L)
      alternate <- make_session(5, utils::modifyList(values, list(product_outcome_2 = "R")))
      testthat::expect_true(is.na(alternate$products[[2]]$outcome_assessments[[1]]$conditional_sustained_control[[1]]$aspirational))
      resaved <- file.path(directory, paste0("migrated-", schema, ".json"))
      write_session_json(rebuilt, resaved)
      again <- read_session_for_restore(resaved)
      testthat::expect_equal(again$legacy_session, original)
      testthat::expect_equal(again$input_values, values)
      testthat::expect_equal(excel_test_json_source(list(products = as_revised_session_data(previous)$products)),
        excel_test_json_source(list(products = rebuilt$products)))
    }
  })
})

testthat::test_that("direct saves and ZIP exports preserve original historical JSON, CSV values and workbook meanings", {
  with_temporary_directory(function(directory) {
    for (schema in c("2.0.0", "2.1.0")) {
      previous <- previous_scenario_session_fixture()
      previous$metadata$schema_version <- schema
      old_path <- file.path(directory, paste0("original-", schema, ".json"))
      write_session_json(previous, old_path)
      original <- jsonlite::read_json(old_path)
      saved <- save_session_bundle(previous, directory, APP_CONFIG)
      archive <- file.path(directory, paste0("direct-", schema, ".zip"))
      create_export_zip(previous, archive, APP_CONFIG)
      extracted <- file.path(directory, paste0("direct-", schema))
      zip::unzip(archive, exdir = extracted)
      for (bundle_directory in c(saved, extracted)) {
        workbook_path <- file.path(bundle_directory, interview_workbook_filename(previous))
        testthat::expect_true(file.exists(workbook_path))
        workbook <- readxl::read_excel(workbook_path, sheet = "Product 1", col_names = FALSE, col_types = "list")
        workbook_text <- unlist(lapply(workbook, function(column) lapply(column, as.character)), use.names = FALSE)
        testthat::expect_true(any(grepl("Probability of Losing the Intended Cure Outcome Over Time", workbook_text, fixed = TRUE)))
        testthat::expect_false(any(grepl("Probability of Sustained ART-Free Viral Control Over Time", workbook_text, fixed = TRUE)))
        json <- jsonlite::read_json(file.path(bundle_directory, "session.json"))
        csv <- utils::read.csv(file.path(bundle_directory, "durability_estimates.csv"), stringsAsFactors = FALSE)
        testthat::expect_equal(json$metadata$schema_version, schema)
        testthat::expect_equal(json, original)
        testthat::expect_equal(json$products[[1]]$outcome_assessments[[1]]$conditional_failure[[1]]$aspirational, 2)
        selected <- csv$product_id == 1L & csv$followup_years == 1L & csv$outcome == "remission"
        testthat::expect_equal(csv$aspirational[selected], 2)
        testthat::expect_equal(csv$estimate_type[selected], "cumulative_failure")
        testthat::expect_true(all(csv$is_historical[selected]))
        testthat::expect_true(file.exists(file.path(bundle_directory, session_consolidated_filename(previous))))
      }
    }
  })
})

testthat::test_that("saved retired dual-outcome history is archived while independent estimates remain editable", {
  with_temporary_directory(function(directory) {
    input <- make_mock_input()
    input$p1_initial_eradication_aspirational <- 95
    input$p1_initial_remission_aspirational <- 65
    previous <- make_session(input = input)
    previous$products[[1]]$estimate_both <- TRUE
    previous$products[[1]]$outcome_assessments <- lapply(c("eradication", "remission"), function(outcome) {
      collect_outcome_assessment(input, 1L, outcome)
    })
    testthat::expect_true(requires_session_archive(previous))
    path <- file.path(directory, "dual-outcome.json")
    write_session_json(previous, path)
    original <- jsonlite::read_json(path)
    restored <- read_session_for_restore(path)
    testthat::expect_equal(restored$legacy_session, original)
    testthat::expect_false(any(grepl("_estimate_both$", names(restored$input_values))))
    testthat::expect_equal(restored$input_values$p1_initial_eradication_aspirational, 95)
    testthat::expect_equal(restored$input_values$p1_initial_remission_aspirational, 65)
    rebuilt <- assemble_session_data(restored$input_values, restored$n_products, restored$started_at,
      APP_CONFIG, legacy_session = restored$legacy_session)
    testthat::expect_equal(rebuilt$legacy_session, original)
    testthat::expect_false("estimate_both" %in% names(rebuilt$products[[1]]))
    testthat::expect_length(rebuilt$products[[1]]$outcome_assessments, 1L)
    testthat::expect_equal(rebuilt$products[[1]]$outcome_assessments[[1]]$initial_success$aspirational, 65)
    testthat::expect_equal(as_revised_session_data(previous)$products, rebuilt$products)
    alternate <- make_session(input = utils::modifyList(restored$input_values, list(product_outcome_1 = "E")))
    testthat::expect_equal(alternate$products[[1]]$outcome_assessments[[1]]$initial_success$aspirational, 95)
    saved <- file.path(directory, "dual-outcome-resaved.json")
    write_session_json(rebuilt, saved)
    testthat::expect_equal(read_session_for_restore(saved)$legacy_session, original)
    testthat::expect_false(any(session_to_tables(rebuilt)$initial_success_estimates$product_id == 1L &
      session_to_tables(rebuilt)$initial_success_estimates$outcome == "eradication"))
  })
})

expect_empty_product_inputs <- function(values, id) {
  prefix <- paste0("p", id, "_")
  testthat::expect_length(values[[paste0("product_components_", id)]], 0L)
  testthat::expect_equal(values[[paste0("product_outcome_", id)]], "")
  testthat::expect_equal(values[[paste0("product_availability_", id)]], "")
  testthat::expect_false(paste0(prefix, "estimate_both") %in% names(values))
  for (field in c("minimum_setting", "immediate_monitoring", "long_term_monitoring")) testthat::expect_length(values[[paste0(prefix, field)]], 0L)
  for (field in c("immediate_monitoring_other", "long_term_monitoring_other", "viral_load_threshold", "inpatient_admissions", "outpatient_visits", paste0("eligibility_", c("age", "viral_suppression", "cd4", "early_treatment", "pregnancy")), paste0("administrations_", LETTERS[1:14]), paste0("administration_timing_", LETTERS[1:14]))) {
    testthat::expect_equal(values[[paste0(prefix, field)]], "", info = paste(prefix, field))
  }
  for (field in grep(paste0("^", prefix, "(initial|failure|sustained)_"), names(values), value = TRUE)) testthat::expect_true(is.na(values[[field]]), info = field)
  testthat::expect_false(any(grepl("remission_duration_category|regimen_duration", names(values))))
}

testthat::test_that("restore clears omitted optional and core products instead of carrying an earlier interview", {
  smaller <- make_session(3)
  values <- session_to_input_values(smaller)
  for (id in 4:5) expect_empty_product_inputs(values, id)
  previous <- make_mock_input(5)
  for (name in names(values)) previous[[name]] <- values[[name]]
  expanded <- make_session(5, previous)
  testthat::expect_equal(expanded$products[1:3], smaller$products)
  for (id in 4:5) {
    testthat::expect_length(expanded$products[[id]]$component_codes, 0L)
    testthat::expect_length(expanded$products[[id]]$outcome_assessments, 0L)
  }
  with_temporary_directory(function(directory) {
    legacy <- legacy_session_fixture()
    legacy$products <- legacy$products[1]
    legacy$metadata$product_count <- 1L
    path <- file.path(directory, "one-product.json")
    write_session_json(legacy, path)
    restored <- read_session_for_restore(path)
    testthat::expect_equal(restored$n_products, 3L)
    testthat::expect_length(restored$legacy_session$products, 1L)
    for (id in 2:5) expect_empty_product_inputs(restored$input_values, id)
  })
})

testthat::test_that("legacy refinement code relocation never rewrites expert prose", {
  legacy <- legacy_session_fixture()
  legacy$component_review$component_refinements <- list(
    list(component = "K", recommendation = "K mechanism merits refinement"),
    list(component = "K mechanism", recommendation = "Free description mentioning K remains verbatim")
  )
  values <- session_to_input_values(legacy)
  testthat::expect_equal(values$refinement_component_1, "L")
  testthat::expect_equal(values$refinement_description_1, "K mechanism merits refinement")
  testthat::expect_equal(values$refinement_component_2, "K mechanism")
})

testthat::test_that("Box destination and rejected malformed files retain existing safeguards", {
  with_temporary_directory(function(directory) {
    requested <- file.path(directory, "Interview_files")
    testthat::expect_equal(interview_directory_status(requested)$status, "creatable")
    testthat::expect_equal(ensure_interview_directory(requested), normalizePath(requested, winslash = "/"))
    unavailable <- file.path(tempfile(pattern = "missing_parent_"), "Interview_files")
    testthat::expect_error(ensure_interview_directory(unavailable), "WashU Box parent folder is unavailable", fixed = TRUE)
    path <- file.path(directory, "broken.json")
    writeLines("{not valid JSON", path)
    testthat::expect_error(read_session_for_restore(path))
    testthat::expect_equal(readLines(path), "{not valid JSON")
    invalid <- make_session()
    invalid$products[[2]]$product_id <- 1L
    write_session_json(invalid, path)
    testthat::expect_error(read_session_for_restore(path), "product", fixed = TRUE)
  })
})
