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
    restored_input$p1_initial_remission_aspirational <- 0
    restored_input$p1_initial_remission_realistic <- NA_real_
    restored_input$p1_sustained_remission_1_aspirational <- 0
    restored_input$p1_sustained_remission_1_realistic <- NA_real_
    restored_input$p1_viral_load_threshold <- "Below 50 copies/mL, with assay qualifications"
    restored_input$p2_viral_load_threshold <- "Below 200 copies/mL (inactive draft)"
    restored_input$p1_eligibility_cd4 <- "No relevant restriction"
    restored_input$p1_administrations_A <- "Not applicable"
    restored_input$p1_administration_timing_A <- "Every 2 weeks for 6 weeks"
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
      testthat::expect_equal(messages$p1_initial_remission_aspirational, list(value = 0))
      testthat::expect_equal(messages$p1_initial_remission_realistic, list(value = NULL))
      testthat::expect_equal(messages$p1_sustained_remission_1_aspirational, list(value = 0))
      testthat::expect_equal(messages$p1_sustained_remission_1_realistic, list(value = NULL))
      testthat::expect_equal(messages$p5_initial_remission_aspirational, list(value = NULL))
      testthat::expect_false(any(grepl("remission_duration_category|regimen_duration", ls(messages))))
      testthat::expect_equal(messages$p1_viral_load_threshold$value, restored_input$p1_viral_load_threshold)
      testthat::expect_equal(messages$p2_viral_load_threshold$value, restored_input$p2_viral_load_threshold)
      testthat::expect_equal(messages$p5_viral_load_threshold$value, "")
      testthat::expect_false(any(grepl("_estimate_both$", ls(messages))))
      testthat::expect_equal(messages$p1_eligibility_cd4$value, "No relevant restriction")
      testthat::expect_equal(messages$p1_administrations_A$value, "Not applicable")
      testthat::expect_equal(messages$p1_administration_timing_A$value, "Every 2 weeks for 6 weeks")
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
    })
  })
})
