duration_numeric <- function(value) list(type = "numeric", value = value, category = NULL)
duration_category <- function(category) list(type = "category", value = NULL, category = category)

testthat::test_that("treatment duration appears directly after the unchanged regimen definition for every product", {
  loaded <- load_test_app()
  definition <- paste0("For this section, a regimen refers to the complete prescribed treatment course, ",
    "including all required components, doses, treatment cycles or rounds, and treatment-related clinical encounters needed to complete the product.")
  for (id in 1:5) {
    editor <- loaded$environment$product_editor_ui(id)
    children <- editor$children
    position <- which(vapply(children, function(child) inherits(child, "shiny.tag") &&
      identical(child$name, "p") && identical(child$children, list(definition)), logical(1)))
    testthat::expect_length(position, 1L)
    testthat::expect_equal(children[[position + 1L]]$children, list("Total Duration of Treatment"))
    controls <- children[[position + 2L]]
    html <- htmltools::renderTags(controls)$html
    testthat::expect_equal(length(controls$children[[1]]), 3L)
    for (scenario in SCENARIO_RESPONSE_KEYS) {
      testthat::expect_match(html, paste0('id="p', id, '_treatment_duration_', scenario, '"'), fixed = TRUE)
      testthat::expect_match(html, SCENARIO_RESPONSE_LABELS[[scenario]], fixed = TRUE)
    }
    for (attribute in c('min="1"', 'max="12"', 'step="1"', 'data-response-type="unanswered"',
                        'data-category="below_1_month"', 'data-category="above_12_months"')) {
      testthat::expect_equal(length(gregexpr(attribute, html, fixed = TRUE)[[1]]), 3L, info = attribute)
    }
    testthat::expect_equal(length(gregexpr('type="checkbox"', html, fixed = TRUE)[[1]]), 6L)
    testthat::expect_match(html, "&lt;1 month", fixed = TRUE)
    testthat::expect_match(html, "&gt;12 months", fixed = TRUE)
    testthat::expect_false(grepl("<p|data-display-if", html))
    testthat::expect_equal(children[[position + 3L]]$children, list("Component-specific administrations and schedules"))
  }
})

testthat::test_that("duration answers start unanswered and stay independent across scenarios and products", {
  input <- make_mock_input(5)
  ids <- unlist(lapply(1:5, function(id) paste0("p", id, "_treatment_duration_", SCENARIO_RESPONSE_KEYS)))
  input[ids] <- NULL
  blank <- make_session(5, input)
  for (product in blank$products) testthat::expect_equal(product$regimen$treatment_duration,
    setNames(rep(list(unanswered_scenario_response()), 3L), SCENARIO_RESPONSE_KEYS))
  input$p1_treatment_duration_pessimistic <- duration_category("below_1_month")
  input$p1_treatment_duration_realistic <- duration_numeric(12)
  input$p1_treatment_duration_optimistic <- duration_category("above_12_months")
  answered <- make_session(5, input)
  testthat::expect_equal(answered$products[[1]]$regimen$treatment_duration, list(
    pessimistic = duration_category("below_1_month"), realistic = duration_numeric(12),
    optimistic = duration_category("above_12_months")))
  testthat::expect_equal(answered$products[2:5], blank$products[2:5])
  for (field in setdiff(names(blank$products[[1]]$regimen), "treatment_duration"))
    testthat::expect_equal(answered$products[[1]]$regimen[[field]], blank$products[[1]]$regimen[[field]])
  testthat::expect_length(validate_session_data(answered)$errors, 0L)
})

testthat::test_that("duration validation accepts only exclusive whole months or its two boundary categories", {
  for (value in 1:12) testthat::expect_length(validate_scenario_response(duration_numeric(value), "treatment_duration"), 0L)
  for (category in c("below_1_month", "above_12_months"))
    testthat::expect_length(validate_scenario_response(duration_category(category), "treatment_duration"), 0L)
  testthat::expect_length(validate_scenario_response(unanswered_scenario_response(), "treatment_duration"), 0L)
  invalid <- c(lapply(c(0, 13, -1, 1.5, Inf, NA_real_), duration_numeric), list(
    duration_category("more_than_12"),
    list(type = "numeric", value = 6, category = "below_1_month"),
    list(type = "category", value = 6, category = "above_12_months")))
  for (response in invalid) {
    testthat::expect_gt(length(validate_scenario_response(response, "treatment_duration")), 0L)
    input <- make_mock_input()
    input$p1_treatment_duration_realistic <- response
    testthat::expect_true(any(grepl("treatment_duration / realistic", validate_session_data(make_session(input = input))$errors, fixed = TRUE)))
  }
})

testthat::test_that("duration JSON save and reopen retains all four states and accepts earlier saves", {
  with_temporary_directory(function(directory) {
    input <- make_mock_input(5)
    cases <- list(duration_category("below_1_month"), duration_numeric(1), duration_numeric(12),
      duration_category("above_12_months"), unanswered_scenario_response())
    for (id in 1:5) for (index in seq_along(SCENARIO_RESPONSE_KEYS)) {
      input[[paste0("p", id, "_treatment_duration_", SCENARIO_RESPONSE_KEYS[[index]])]] <-
        cases[[(id + index - 2L) %% length(cases) + 1L]]
    }
    original <- make_session(5, input)
    path <- file.path(directory, "durations.json")
    write_session_json(original, path)
    restored <- read_session_for_restore(path)
    testthat::expect_null(restored$legacy_session)
    rebuilt <- assemble_session_data(restored$input_values, restored$n_products, restored$started_at,
      APP_CONFIG, legacy_session = restored$legacy_session)
    testthat::expect_equal(rebuilt$products, original$products)
    for (id in 1:5) {
      original$products[[id]]$regimen$treatment_duration <- NULL
      duration_ids <- paste0("p", id, "_treatment_duration_", SCENARIO_RESPONSE_KEYS)
      original$products[[id]]$input_state[duration_ids] <- NULL
    }
    # Pre-addition schema 2.5 saves need no migration or invented estimate.
    write_session_json(original, path)
    restored <- read_session_for_restore(path)
    testthat::expect_null(restored$legacy_session)
    rebuilt <- assemble_session_data(restored$input_values, restored$n_products, restored$started_at,
      APP_CONFIG, legacy_session = restored$legacy_session)
    for (id in 1:5) {
      testthat::expect_equal(rebuilt$products[[id]]$regimen$treatment_duration,
        setNames(rep(list(unanswered_scenario_response()), 3L), SCENARIO_RESPONSE_KEYS))
      rebuilt$products[[id]]$regimen$treatment_duration <- NULL
      duration_ids <- paste0("p", id, "_treatment_duration_", SCENARIO_RESPONSE_KEYS)
      rebuilt$products[[id]]$input_state[duration_ids] <- NULL
    }
    testthat::expect_equal(rebuilt$products, original$products)
  })
})
