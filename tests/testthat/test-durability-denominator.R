testthat::test_that("the live remission question tracks only its own P50 denominator without changing percentages", {
  with_temporary_directory(function(directory) {
    loaded <- load_test_app()
    loaded$environment$APP_CONFIG$local_data_directory <- directory
    shiny::testServer(loaded$environment$server, {
      input_values <- make_mock_input()
      input_values$product_outcome_2 <- "R"
      input_values$p1_initial_remission_p80 <- 90
      input_values$p1_initial_remission_p50 <- 30
      input_values$p2_initial_remission_p80 <- 80
      input_values$p2_initial_remission_p50 <- 70
      do.call(session$setInputs, input_values)
      testthat::expect_match(output$remission_denominator_question_1$html, "30 initial responders", fixed = TRUE)
      testthat::expect_match(output$remission_denominator_question_2$html, "70 initial responders", fixed = TRUE)
      percentages <- current_session()$products[[1]]$outcome_assessments[[1]]$conditional_sustained_control
      other <- current_session()$products[[2]]
      session$setInputs(p1_initial_remission_p80 = 95)
      testthat::expect_match(output$remission_denominator_question_1$html, "30 initial responders", fixed = TRUE)
      session$setInputs(p1_initial_remission_p50 = 70)
      testthat::expect_match(output$remission_denominator_question_1$html, "70 initial responders", fixed = TRUE)
      testthat::expect_equal(current_session()$products[[1]]$outcome_assessments[[1]]$conditional_sustained_control, percentages)
      testthat::expect_equal(current_session()$products[[2]], other)
      session$setInputs(p1_initial_remission_p50 = NA_real_)
      testthat::expect_match(output$remission_denominator_question_1$html, "A denominator is required", fixed = TRUE)
      session$setInputs(p1_initial_remission_p50 = 0)
      testthat::expect_match(output$remission_denominator_question_1$html, "percentages are undefined", fixed = TRUE)
      testthat::expect_equal(current_session()$products[[1]]$outcome_assessments[[1]]$conditional_sustained_control, percentages)
      session$setInputs(p1_initial_remission_p50 = 30.5)
      testthat::expect_match(output$remission_denominator_question_1$html, "A valid denominator is required", fixed = TRUE)
      testthat::expect_equal(current_session()$products[[1]]$outcome_assessments[[1]]$conditional_sustained_control, percentages)
    })
  })
})
