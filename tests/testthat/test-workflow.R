conditional_ancestors_for_text <- function(node, text, conditions = character(0)) {
  if (inherits(node, "shiny.tag")) {
    condition <- node$attribs[["data-display-if"]]
    if (!is.null(condition)) conditions <- c(conditions, condition)
    return(do.call(c, lapply(node$children, conditional_ancestors_for_text,
                             text = text, conditions = conditions)))
  }
  if (is.character(node)) return(if (any(grepl(text, node, fixed = TRUE))) list(conditions) else list())
  if (is.list(node)) return(do.call(c, lapply(node, conditional_ancestors_for_text,
                                            text = text, conditions = conditions)))
  list()
}

testthat::test_that("application constructs all active sections and removes retired questions", {
  loaded <- load_test_app()
  testthat::expect_s3_class(loaded$app, "shiny.appobj")
  html <- htmltools::renderTags(loaded$environment$ui)$html
  for (id in 1:5) {
    for (field in c("minimum_setting", "outpatient_visits_pessimistic", "eligibility_other", "initial_eradication_p20", "sustained_remission_20_p80", "viral_load_threshold")) {
      testthat::expect_match(html, paste0('id="p', id, '_', field, '"'), fixed = TRUE)
    }
  }
  for (retired in c('id="component_expertise"', 'id="other_component_expertise"', "Q3.", 'id="product_label_', "assessment_point_", "_remission_success_type", "_remission_success_duration", "_biological_eligibility", "_prob_eradication_p", "_prob_remission_p", "P95", "Contemporary ART")) {
    testthat::expect_false(grepl(retired, html, fixed = TRUE), info = retired)
  }
  for (tab in c("start", "profile", "components", "products", "review")) testthat::expect_match(html, paste0('data-value="', tab, '"'), fixed = TRUE)
  testthat::expect_match(html, 'id="restore_json"', fixed = TRUE)
  testthat::expect_match(html, 'id="download_excel"', fixed = TRUE)
  testthat::expect_match(html, 'id="download_consolidated_csv"', fixed = TRUE)
  testthat::expect_match(html, "Download interview Excel workbook", fixed = TRUE)
  testthat::expect_match(html, "Do not include routine or long-term surveillance visits", fixed = TRUE)
  testthat::expect_false(grepl('id="p1_inpatient_days"', html, fixed = TRUE))
  testthat::expect_false(grepl("Total inpatient days across the regimen", html, fixed = TRUE))
  testthat::expect_false(grepl("Total in-person days across the regimen", html, fixed = TRUE))
})

testthat::test_that("catalogue and formal viral control definition match the revised scientific wording", {
  loaded <- load_test_app()
  library <- loaded$environment$COMPONENT_LIBRARY
  testthat::expect_equal(library$code, LETTERS[1:10])
  testthat::expect_equal(library$component[library$code == "B"], "Vectored Immunotherapy")
  testthat::expect_equal(library$scope[library$code == "B"], "Gene or vector-based delivery of broadly neutralizing antibodies (bNAbs).")
  definition <- loaded$environment$WORKING_TERMS[["ART-free viral control"]]
  testthat::expect_equal(definition, "Sustained control of plasma HIV RNA without antiretroviral therapy.")
  html <- htmltools::renderTags(loaded$environment$ui)$html
  for (code in LETTERS[12:14]) testthat::expect_match(html, paste("Additional component", code), fixed = TRUE)
  testthat::expect_equal(unname(loaded$environment$OUTCOME_CHOICES), c("E", "R", "U"))
  testthat::expect_equal(names(loaded$environment$OUTCOME_CHOICES),
                        c("Eradication of HIV", "ART-free viral control", "Unable to judge / uncertain"))
  testthat::expect_match(html, "ART-free viral control", fixed = TRUE)
  testthat::expect_false(grepl("ART-free viral remission", html, fixed = TRUE))
  testthat::expect_false(grepl("ART-Free Viral Remission", html, fixed = TRUE))
  testthat::expect_false(grepl("estimate_both", html, fixed = TRUE))
  testthat::expect_false(grepl("This product could produce either eradication or remission", html, fixed = TRUE))
})

testthat::test_that("six numbered product subsections appear in the specified sequence", {
  loaded <- load_test_app()
  html <- htmltools::renderTags(loaded$environment$ui)$html
  product <- htmltools::renderTags(loaded$environment$product_editor_ui(1L))$html
  headers <- c("3.1 Components", "3.2 Intended Outcome and Efficacy/Durability", "3.3 Clinical Eligibility",
               "3.4 Clinical Availability", "3.5 Delivery Setting and Monitoring", "3.6 Regimen Characterization")
  positions <- vapply(headers, function(header) regexpr(header, product, fixed = TRUE)[[1]], integer(1))
  testthat::expect_true(all(positions > 0))
  testthat::expect_true(all(diff(positions) > 0))
  testthat::expect_equal(length(gregexpr('class="product-question-title"', product, fixed = TRUE)[[1]]), 6L)
  testthat::expect_equal(length(gregexpr('class="component-grid"', html, fixed = TRUE)[[1]]), 1L)
})

testthat::test_that("outcome blocks explain distinct denominators and follow-up counts for each selected outcome", {
  loaded <- load_test_app()
  html <- htmltools::renderTags(loaded$environment$product_editor_ui(1L))$html
  for (wording in c("3.2.2 Probability of Initially Achieving the Intended Cure Outcome", "3.2.3 Probability of Losing the Intended Cure Outcome Over Time", "3.2.4 Probability of Sustained ART-Free Viral Control Over Time", "3.2.3 length of ART free control", "100 treated recipients", "100 initial responders", "total number who have lost the outcome by that time", "P20 — Pessimistic (%)", "P50 — Realistic (median) (%)", "P80 — Optimistic (%)")) {
    testthat::expect_match(html, wording, fixed = TRUE)
  }
  for (outcome in c("eradication", "remission")) {
    for (scenario in ESTIMATE_PERCENTILES) {
      testthat::expect_match(html, paste0('id="p1_initial_', outcome, '_', scenario, '"'), fixed = TRUE)
      measure <- if (outcome == "remission") "sustained_" else "failure_"
      for (year in c(1, 2, 5, 10, 20)) testthat::expect_match(html, paste0('id="p1_', measure, outcome, '_', year, '_', scenario, '"'), fixed = TRUE)
    }
  }
  testthat::expect_match(html, "input.product_outcome_1 == &#39;E&#39;", fixed = TRUE)
  testthat::expect_match(html, "input.product_outcome_1 == &#39;R&#39;", fixed = TRUE)
  testthat::expect_match(html, 'type="range"', fixed = TRUE)
  testthat::expect_match(html, 'min="0"', fixed = TRUE)
  testthat::expect_match(html, 'max="100"', fixed = TRUE)
  testthat::expect_match(html, 'step="5"', fixed = TRUE)
  testthat::expect_equal(length(gregexpr('data-answered="false"', html, fixed = TRUE)[[1]]), 36L)
  testthat::expect_equal(length(gregexpr('aria-valuetext="Unanswered"', html, fixed = TRUE)[[1]]), 51L)
  testthat::expect_false(grepl("P5 —", html, fixed = TRUE))
})

testthat::test_that("viral load threshold is free text, conditional only on viral control, and precedes probabilities", {
  loaded <- load_test_app()
  heading <- "3.2.1 Viral Load Threshold for ART-Free Viral Control"
  question <- "At what plasma HIV RNA level (copies/mL) would you define ART-free viral control for this product?"
  for (id in 1:5) {
    product <- loaded$environment$product_editor_ui(id)
    html <- htmltools::renderTags(product)$html
    testthat::expect_equal(conditional_ancestors_for_text(product, heading),
                          list(paste0("input.product_outcome_", id, " == 'R'")))
    testthat::expect_equal(conditional_ancestors_for_text(product, question),
                          list(paste0("input.product_outcome_", id, " == 'R'")))
    testthat::expect_match(html, paste0('id="p', id, '_viral_load_threshold" type="text"'), fixed = TRUE)
    headings <- c(heading, "3.2.2 Probability of Initially Achieving the Intended Cure Outcome",
                  "3.2.3 Probability of Losing the Intended Cure Outcome Over Time")
    positions <- vapply(headings, function(text) regexpr(text, html, fixed = TRUE)[[1]], integer(1))
    testthat::expect_true(all(positions > 0L) && all(diff(positions) > 0L))
    for (outcome in c("E", "R")) {
      condition <- loaded$environment$product_outcome_condition(id, outcome)
      testthat::expect_equal(condition, paste0("input.product_outcome_", id, " == '", outcome, "'"))
    }
  }
})

testthat::test_that("sustained-control wording and labels appear only in the viral-control outcome block", {
  loaded <- load_test_app()
  heading <- "3.2.4 Probability of Sustained ART-Free Viral Control Over Time"
  copy <- c(
    "Based on your P50 (Realistic/median) estimate in Section 3.2.2, ",
    "30 out of 100 treated individuals", "30 initial responders",
    "For these estimates, follow-up time is measured from initial confirmation of viral control.",
    "All three percentiles use the same P50 initial-responder population.",
    "A 20% chance that the underlying value is at or below this estimate.",
    "Each estimate represents the percentage of initial responders who have maintained uninterrupted ART-free viral control through that time point, not the percentage who lose control during that particular year."
  )
  for (id in 1:5) {
    product <- loaded$environment$product_editor_ui(id)
    testthat::expect_equal(conditional_ancestors_for_text(product, heading),
      list(paste0("input.product_outcome_", id, " == 'R'")))
    remission <- htmltools::renderTags(loaded$environment$outcome_assessment_ui(id, "remission", "ART-free viral control"))$html
    question <- htmltools::renderTags(loaded$environment$remission_denominator_question_ui(30))$html
    for (text in copy) testthat::expect_match(question, text, fixed = TRUE)
    testthat::expect_match(remission, "P20 — Pessimistic (%)", fixed = TRUE)
    testthat::expect_match(remission, "P50 — Realistic (median) (%)", fixed = TRUE)
    testthat::expect_match(remission, 'data-unit="percentage"', fixed = TRUE)
    testthat::expect_match(remission, paste0('id="remission_denominator_question_', id, '"'), fixed = TRUE)
    testthat::expect_false(grepl("loss of ART-free viral control|failure_remission|Probability of Losing", remission))
    eradication <- htmltools::renderTags(loaded$environment$outcome_assessment_ui(id, "eradication", "HIV eradication"))$html
    testthat::expect_match(eradication, "Probability of Losing the Intended Cure Outcome Over Time", fixed = TRUE)
    testthat::expect_false(grepl("sustained_remission|Probability of Sustained", eradication))
  }
})

testthat::test_that("categorical clinical eligibility and component administration text remain alongside scenario encounters", {
  loaded <- load_test_app()
  html <- htmltools::renderTags(loaded$environment$product_editor_ui(1L))$html
  for (removed in c("remission_duration_category", "regimen_duration_value", "regimen_duration_unit", "Expected Length of ART-Free Viral Control", "Total Regimen Duration")) {
    testthat::expect_false(grepl(removed, html, fixed = TRUE), info = removed)
  }
  for (domain in c("age", "viral_suppression")) {
    testthat::expect_match(html, paste0('type="checkbox" name="p1_eligibility_', domain, '"'), fixed = TRUE)
  }
  testthat::expect_match(html, 'type="radio" name="p1_eligibility_pregnancy"', fixed = TRUE)
  testthat::expect_match(html, 'textarea id="p1_eligibility_other"', fixed = TRUE)
  testthat::expect_match(html, "Would people who are pregnant or desire pregnancy be eligible?", fixed = TRUE)
  testthat::expect_match(html, "Who is likely to be eligible?", fixed = TRUE)
  testthat::expect_false(grepl("eligibility_cd4|eligibility_early_treatment|No relevant restriction", html))
  testthat::expect_match(html, 'id="p1_administrations_A" type="text"', fixed = TRUE)
  for (field in c("inpatient_admissions", "outpatient_visits")) for (scenario in SCENARIO_RESPONSE_KEYS)
    testthat::expect_match(html, paste0('id="p1_', field, '_', scenario, '"'), fixed = TRUE)
})

testthat::test_that("unchanged delivery and monitoring choices remain multiselect with Other dependencies", {
  loaded <- load_test_app()
  html <- htmltools::renderTags(loaded$environment$product_editor_ui(1L))$html
  choices <- list(minimum_setting = MINIMUM_SETTING_CHOICES, immediate_monitoring = IMMEDIATE_MONITORING_CHOICES)
  for (field in names(choices)) {
    checkbox <- paste0('<input type="checkbox" name="p1_', field, '"')
    testthat::expect_equal(length(gregexpr(checkbox, html, fixed = TRUE)[[1]]), length(choices[[field]]))
    for (code in unname(choices[[field]])) testthat::expect_match(html, paste0(checkbox, ' value="', code, '"'), fixed = TRUE)
  }
  for (field in "immediate_monitoring") testthat::expect_match(html, paste0("input.p1_", field, ".indexOf(&#39;other&#39;)"), fixed = TRUE)
  testthat::expect_equal(choice_label("routine", LONG_TERM_MONITORING_CHOICES), "Routine HIV follow-up")
  testthat::expect_match(html, "How frequent is follow-up required?", fixed = TRUE)
  testthat::expect_false(grepl("Routine HIV follow-up only", html, fixed = TRUE))
  for (code in c("A", "J", "L", "N")) {
    testthat::expect_match(html, paste0("input.product_components_1.indexOf(&#39;", code, "&#39;)"), fixed = TRUE)
    testthat::expect_match(html, paste0('id="p1_administrations_', code, '"'), fixed = TRUE)
    testthat::expect_match(html, paste0('id="p1_administration_timing_', code, '"'), fixed = TRUE)
  }
  testthat::expect_false(grepl('id="p1_administrations_K"', html, fixed = TRUE))
})

testthat::test_that("polished five-paragraph opening and Q4-Q6 conditions match the requested workflow", {
  loaded <- load_test_app()
  q6 <- conditional_ancestors_for_text(loaded$environment$ui, "Q6.")
  testthat::expect_length(q6, 1L)
  testthat::expect_length(q6[[1]], 0L)
  q5 <- conditional_ancestors_for_text(loaded$environment$ui, "Q5.")
  testthat::expect_equal(q5[[1]], "input.missing_components == 'yes'")
  opening <- loaded$environment$OPENING_SCRIPT
  testthat::expect_length(opening, 5L)
  testthat::expect_match(opening[[2]], "We seek to examine how the characteristics and implementation", fixed = TRUE)
  testthat::expect_equal(opening[[1]], "Thank you for taking part in our study.")
  testthat::expect_match(opening[[3]], "define plausible future HIV cure products and characterize key areas of uncertainty", fixed = TRUE)
  testthat::expect_match(opening[[4]], "do not expect certainty or consensus", fixed = TRUE)
  testthat::expect_match(opening[[4]], "project the long-term impacts of future HIV cure products", fixed = TRUE)
  testthat::expect_match(opening[[5]], "revise an answer, skip any question, or stop at any time", fixed = TRUE)
  testthat::expect_match(opening[[5]], "proprietary, confidential, trade-secret", fixed = TRUE)
})

testthat::test_that("core and optional products stay capped and removing/readding preserves live drafts", {
  with_temporary_directory(function(directory) {
    loaded <- load_test_app()
    loaded$environment$APP_CONFIG$local_data_directory <- directory
    shiny::testServer(loaded$environment$server, {
      session$flushReact()
      testthat::expect_equal(n_products(), 3L)
      testthat::expect_equal(active_product(), 1L)
      do.call(session$setInputs, make_mock_input(5))
      session$setInputs(select_product_3 = 1, add_product = 1)
      testthat::expect_equal(n_products(), 4L)
      testthat::expect_equal(active_product(), 4L)
      session$setInputs(add_product = 2)
      testthat::expect_equal(n_products(), 5L)
      testthat::expect_equal(active_product(), 5L)
      before <- current_session()$products[[5]]
      session$setInputs(add_product = 3)
      testthat::expect_equal(n_products(), 5L)
      session$setInputs(remove_product = 1)
      testthat::expect_equal(n_products(), 4L)
      testthat::expect_equal(active_product(), 4L)
      session$setInputs(add_product = 4)
      testthat::expect_equal(current_session()$products[[5]], before)
      session$setInputs(select_product_2 = 1)
      testthat::expect_equal(active_product(), 2L)
    })
  })
})

testthat::test_that("section/product switching and outcome editing preserve independent response drafts", {
  with_temporary_directory(function(directory) {
    loaded <- load_test_app()
    loaded$environment$APP_CONFIG$local_data_directory <- directory
    shiny::testServer(loaded$environment$server, {
      session$flushReact()
      autosave_input <- make_mock_input()
      autosave_input$p1_inpatient_admissions_pessimistic <- list(type = "numeric", value = 0, category = NULL)
      autosave_input$p1_outpatient_visits_realistic <- list(type = "category", value = NULL, category = "more_than_10")
      autosave_input$p1_treatment_duration_pessimistic <- list(type = "category", value = NULL, category = "above_12_months")
      autosave_input$p1_treatment_duration_realistic <- list(type = "numeric", value = 1, category = NULL)
      autosave_input$p1_treatment_duration_optimistic <- list(type = "category", value = NULL, category = "below_1_month")
      autosave_input$p1_followup_frequency_optimistic <- unanswered_scenario_response()
      do.call(session$setInputs, autosave_input)
      before <- current_session()
      for (tab in c("start", "profile", "components", "products", "review", "products")) session$setInputs(main_nav = tab)
      for (id in c(2, 3, 1)) do.call(session$setInputs, stats::setNames(list(id), paste0("select_product_", id)))
      testthat::expect_equal(active_product(), 1L)
      testthat::expect_equal(current_session()$products, before$products)
      review <- output$review_products$html
      testthat::expect_match(review, "Sustained ART-free viral control at 1 year(s)", fixed = TRUE)
      for (percentile in c("P20", "P50", "P80")) testthat::expect_match(review, paste0(percentile, " (%): "), fixed = TRUE)
      testthat::expect_match(review, "40 initial responders under the P50 initial-success estimate", fixed = TRUE)
      testthat::expect_match(review, "Loss by 1 year(s), out of 100 initial responders", fixed = TRUE)
      testthat::expect_false(grepl("Expected Length of ART-Free Viral Control|remission duration|Total Regimen Duration", review))
      session$setInputs(p1_initial_remission_p80 = 90, p1_administrations_A = "Three courses",
                        p1_eligibility_other = "Consider at least 350 cells/uL",
                        p1_immediate_monitoring = c("same_day", "overnight"))
      after <- current_session()
      testthat::expect_equal(after$products[[1]]$outcome_assessments[[1]]$initial_success$p80, 90)
      testthat::expect_equal(after$products[[1]]$eligibility$other, "Consider at least 350 cells/uL")
      testthat::expect_equal(after$products[[2]], before$products[[2]])
      testthat::expect_equal(after$products[[3]], before$products[[3]])
      session$setInputs(product_outcome_1 = "U")
      testthat::expect_length(current_session()$products[[1]]$outcome_assessments, 0L)
      session$setInputs(product_outcome_1 = "R")
      testthat::expect_equal(current_session()$products[[1]]$outcome_assessments[[1]]$initial_success$p80, 90)
      testthat::expect_match(output$product_ribbon$html, "P1", fixed = TRUE)
      testthat::expect_match(output$product_components_ui_1$html, "Expert-added component", fixed = TRUE)
      testthat::expect_false(grepl('value="K"', output$product_components_ui_1$html, fixed = TRUE))
    })
  })
})

testthat::test_that("server manual save and local autosave use revised data while keeping navigation permissive", {
  with_temporary_directory(function(directory) {
    loaded <- load_test_app()
    loaded$environment$APP_CONFIG$local_data_directory <- directory
    loaded$environment$APP_CONFIG$interview_directory <- directory
    previous <- Sys.getenv(APP_CONFIG$interview_directory_envvar, unset = NA_character_)
    Sys.unsetenv(APP_CONFIG$interview_directory_envvar)
    on.exit({
      if (is.na(previous)) Sys.unsetenv(APP_CONFIG$interview_directory_envvar)
      else do.call(Sys.setenv, stats::setNames(list(previous), APP_CONFIG$interview_directory_envvar))
    }, add = TRUE)
    shiny::testServer(loaded$environment$server, {
      session$flushReact()
      autosave_input <- make_mock_input()
      autosave_input$p1_inpatient_admissions_pessimistic <- list(type = "numeric", value = 0, category = NULL)
      autosave_input$p1_outpatient_visits_realistic <- list(type = "category", value = NULL, category = "more_than_10")
      autosave_input$p1_treatment_duration_pessimistic <- list(type = "category", value = NULL, category = "above_12_months")
      autosave_input$p1_treatment_duration_realistic <- list(type = "numeric", value = 1, category = NULL)
      autosave_input$p1_treatment_duration_optimistic <- list(type = "category", value = NULL, category = "below_1_month")
      do.call(session$setInputs, autosave_input)
      session$setInputs(select_product_1 = 1, next_product = 1)
      testthat::expect_equal(active_product(), 2L)
      session$setInputs(next_product = 2)
      testthat::expect_equal(active_product(), 3L)
      session$setInputs(main_nav = "review", save_checkpoint = 1)
      testthat::expect_true(file.exists(file.path(last_saved(), "session.json")))
      testthat::expect_true(file.exists(file.path(last_saved(), interview_workbook_filename(current_session()))))
      saved <- jsonlite::read_json(file.path(last_saved(), "session.json"))
      testthat::expect_equal(saved$products[[1]]$regimen$outpatient_visits$realistic, autosave_input$p1_outpatient_visits_realistic)
      testthat::expect_equal(saved$products[[1]]$regimen$inpatient_admissions$pessimistic, autosave_input$p1_inpatient_admissions_pessimistic)
      for (scenario in SCENARIO_RESPONSE_KEYS) testthat::expect_equal(saved$products[[1]]$regimen$treatment_duration[[scenario]],
        autosave_input[[paste0("p1_treatment_duration_", scenario)]])
      testthat::expect_equal(current_validation()$status, "ready")
      session$setInputs(p1_followup_frequency_optimistic = unanswered_scenario_response(),
        p1_treatment_duration_optimistic = unanswered_scenario_response())
      session$elapse(loaded$environment$APP_CONFIG$autosave_seconds * 1000 + 1)
      session$flushReact()
      autosave <- file.path(directory, "autosave", "EXP-TEST-001_autosave.json")
      testthat::expect_true(file.exists(autosave))
      testthat::expect_equal(read_session_for_restore(autosave)$input_values$p1_initial_remission_p50, 40)
      autosave_values <- read_session_for_restore(autosave)$input_values
      testthat::expect_equal(autosave_values$p1_inpatient_admissions_pessimistic, autosave_input$p1_inpatient_admissions_pessimistic)
      testthat::expect_equal(autosave_values$p1_outpatient_visits_realistic, autosave_input$p1_outpatient_visits_realistic)
      testthat::expect_equal(autosave_values$p1_followup_frequency_optimistic, unanswered_scenario_response())
      for (scenario in c("pessimistic", "realistic")) testthat::expect_equal(
        autosave_values[[paste0("p1_treatment_duration_", scenario)]], autosave_input[[paste0("p1_treatment_duration_", scenario)]])
      testthat::expect_equal(autosave_values$p1_treatment_duration_optimistic, unanswered_scenario_response())
      session$setInputs(p1_initial_remission_p50 = 95, main_nav = "products")
      testthat::expect_equal(current_validation()$status, "warnings")
      session$setInputs(save_checkpoint = 2)
      testthat::expect_true(file.exists(file.path(last_saved(), "session.json")))
    })
  })
})

testthat::test_that("P50 updates only its product denominator without rescaling percentile drafts", {
  with_temporary_directory(function(directory) {
    loaded <- load_test_app()
    loaded$environment$APP_CONFIG$local_data_directory <- directory
    shiny::testServer(loaded$environment$server, {
      session$flushReact()
      do.call(session$setInputs, make_mock_input())
      before <- current_session()
      session$setInputs(p1_initial_remission_p50 = 70)
      after <- current_session()
      first <- after$products[[1]]$outcome_assessments[[1]]
      testthat::expect_equal(first$durability_measurement$denominator, 70)
      testthat::expect_equal(first$conditional_sustained_control,
                            before$products[[1]]$outcome_assessments[[1]]$conditional_sustained_control)
      testthat::expect_equal(after$products[[2]], before$products[[2]])
      testthat::expect_match(output$remission_denominator_question_1$html, "70 initial responders", fixed = TRUE)
      session$setInputs(p1_initial_remission_p50 = 0)
      testthat::expect_equal(current_session()$products[[1]]$outcome_assessments[[1]]$durability_measurement$denominator_status, "undefined")
      testthat::expect_equal(current_session()$products[[1]]$outcome_assessments[[1]]$conditional_sustained_control,
                            first$conditional_sustained_control)
      session$setInputs(main_nav = "review")
      testthat::expect_match(output$review_products$html, "percentages are undefined", fixed = TRUE)
    })
  })
})

testthat::test_that("review preserves distinct archived judgments and their percentage meaning", {
  with_temporary_directory(function(directory) {
    loaded <- load_test_app()
    loaded$environment$APP_CONFIG$local_data_directory <- directory
    source <- make_session()
    original <- previous_percentage_session_fixture()$products[[1]]$outcome_assessments[[1]]
    original$conditional_sustained_control[[1]]$aspirational <- 40
    archive <- list(source_schema_version = "2.3.0", session_code = source$metadata$session_code,
                    outcome_assessments = list(original))
    source$products[[1]]$historical_outcome_assessments <- archive
    archive$outcome_assessments[[1]]$conditional_sustained_control[[1]]$aspirational <- 50
    source$products[[1]]$historical_durability <- archive
    source$products[[1]]$historical_eligibility <- list(source_schema_version = "2.3.0",
      session_code = source$metadata$session_code, eligibility = list(cd4 = "Original CD4 qualification"))
    shiny::testServer(loaded$environment$server, {
      session$flushReact()
      do.call(session$setInputs, make_mock_input())
      legacy_session(source)
      session$flushReact()
      review <- output$review_products$html
      testthat::expect_match(review, "Aspirational (%): 40", fixed = TRUE)
      testthat::expect_match(review, "Aspirational (%): 50", fixed = TRUE)
      testthat::expect_match(review, "Original sustained-control denominator:", fixed = TRUE)
      testthat::expect_match(review, "Original CD4 qualification", fixed = TRUE)
      testthat::expect_false(grepl("Original sustained count out of 100 initial responders", review, fixed = TRUE))
    })
  })
})
