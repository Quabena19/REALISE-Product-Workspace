testthat::test_that("the session model preserves products and priority selections", {
  data <- assemble_session_data(
    input = make_mock_input(),
    n_products = 3L,
    started_at = "2026-09-16T12:00:00Z",
    config = APP_CONFIG
  )

  testthat::expect_equal(data$metadata$session_code, "EXP-TEST-001")
  testthat::expect_length(data$products, 3L)
  testthat::expect_equal(data$products[[1]]$component_codes, c("A", "F"))
  testthat::expect_true(data$products[[1]]$prioritized)
  testthat::expect_equal(
    data$products[[1]]$deep_dive$probability_estimates[[1]]$validation_status,
    "valid"
  )
  testthat::expect_equal(
    data$products[[1]]$deep_dive$outcome_definition$remission_hiv_rna_threshold_text,
    "<50 copies/mL or below the assay limit of detection"
  )
})

testthat::test_that("session validation catches labels, components, and priority overflow", {
  input <- make_mock_input()
  input$product_label_1 <- ""
  input$product_components_2 <- character(0)
  input$product_label_4 <- "Fourth product"
  input$product_components_4 <- "J"
  input$product_outcome_4 <- "R"
  input$product_availability_4 <- "11-20"
  input$product_setting_4 <- "B"
  input$product_priority_4 <- TRUE

  data <- assemble_session_data(
    input = input,
    n_products = 4L,
    started_at = "2026-09-16T12:00:00Z",
    config = APP_CONFIG
  )
  result <- validate_session_data(data, APP_CONFIG)

  testthat::expect_equal(result$status, "errors")
  testthat::expect_true(any(grepl("Product 1: short label", result$errors, fixed = TRUE)))
  testthat::expect_true(any(grepl("Product 2: select", result$errors, fixed = TRUE)))
  testthat::expect_true(any(grepl("No more than", result$errors, fixed = TRUE)))
})

testthat::test_that("normalized tables use one row per product and estimate", {
  data <- assemble_session_data(
    input = make_mock_input(),
    n_products = 3L,
    started_at = "2026-09-16T12:00:00Z",
    config = APP_CONFIG
  )
  tables <- session_to_tables(data)

  testthat::expect_equal(nrow(tables$products), 3L)
  testthat::expect_equal(nrow(tables$probability_estimates), 4L)
  testthat::expect_equal(nrow(tables$remission_duration_estimates), 6L)
  testthat::expect_equal(nrow(tables$rebound_and_disengagement), 2L)
  testthat::expect_equal(
    tables$outcome_definitions$remission_hiv_rna_threshold_text[[1]],
    "<50 copies/mL or below the assay limit of detection"
  )
  testthat::expect_true(all(c("p5_percent", "p50_percent", "p95_percent") %in%
    names(tables$probability_estimates)))
  testthat::expect_equal(nrow(tables$monitoring_schedule), 18L)
})
