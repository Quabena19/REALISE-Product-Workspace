treatment_duration_export_fixture <- function() {
  data <- make_session()
  data$products <- data$products[1:2]
  data$metadata$product_count <- 2L
  numeric <- function(value) list(type = "numeric", value = value, category = NULL)
  category <- function(value) list(type = "category", value = NULL, category = value)
  data$products[[1]]$regimen$treatment_duration <- list(
    pessimistic = category("below_1_month"), realistic = numeric(6), optimistic = category("above_12_months"))
  data$products[[2]]$regimen$treatment_duration <- list(
    pessimistic = numeric(1), realistic = unanswered_scenario_response(), optimistic = numeric(12))
  data
}

treatment_duration_export_rows <- function(rows) {
  field <- if ("question_id" %in% names(rows)) rows$question_id else rows$question_or_field_id
  rows[!is.na(field) & field == "regimen.treatment_duration", , drop = FALSE]
}

treatment_duration_workbook_block <- function(data, id) {
  blocks <- interview_workbook_sections(data)[[paste0("Product ", id)]]$blocks
  Filter(function(block) identical(block$title, "3.6 Total Duration of Treatment"), blocks)
}

testthat::test_that("treatment duration exports keep independent typed scenarios and month boundaries", {
  data <- treatment_duration_export_fixture()
  original <- serialize(data, NULL)
  normalized <- treatment_duration_export_rows(session_to_tables(data)$scenario_responses)
  testthat::expect_equal(nrow(normalized), 6L)
  testthat::expect_equal(normalized$scenario, rep(SCENARIO_RESPONSE_KEYS, 2L))
  testthat::expect_equal(normalized$product_id, rep(1:2, each = 3L))
  testthat::expect_equal(normalized$response_type, c("category", "numeric", "category", "numeric", "unanswered", "numeric"))
  testthat::expect_equal(normalized$response_value, c(NA_real_, 6, NA_real_, 1, NA_real_, 12))
  testthat::expect_equal(normalized$category, c("below_1_month", NA, "above_12_months", NA, NA, NA))
  testthat::expect_equal(normalized$response_status, c(rep("recorded", 4L), "unanswered", "recorded"))
  testthat::expect_true(all(normalized$unit == "months"))
  testthat::expect_true(all(normalized$subsection == "3.6"))
  testthat::expect_false(any(normalized$is_historical))

  consolidated <- treatment_duration_export_rows(session_to_consolidated_rows(data))
  testthat::expect_equal(nrow(consolidated), 6L)
  testthat::expect_equal(consolidated$scenario, normalized$scenario)
  testthat::expect_equal(consolidated$response_value, as.character(normalized$response_value))
  for (field in c("response_type", "category", "category_label", "response_status"))
    testthat::expect_equal(consolidated[[field]], normalized[[field]], info = field)
  testthat::expect_true(all(is.na(consolidated$percentile)))
  testthat::expect_true(all(consolidated$response_unit == "months"))

  labels <- SCENARIO_RESPONSE_QUESTIONS$treatment_duration$categories
  block <- treatment_duration_workbook_block(data, 1L)
  testthat::expect_length(block, 1L)
  testthat::expect_equal(block[[1]]$rows, list(
    list("Pessimistic", unname(labels[["below_1_month"]]), "months", "category"),
    list("Realistic", 6, "months", "numeric"),
    list("Optimistic", unname(labels[["above_12_months"]]), "months", "category")))
  block <- treatment_duration_workbook_block(data, 2L)[[1]]
  testthat::expect_equal(block$rows[[2]], list("Realistic", "Unanswered", "months", "unanswered"))
  titles <- vapply(interview_workbook_sections(data)[["Product 1"]]$blocks, function(block) block$title, character(1))
  testthat::expect_true(match("3.6 Total Duration of Treatment", titles) < match("3.6 Regimen and Component Administration", titles))
  testthat::expect_equal(serialize(data, NULL), original)
})

testthat::test_that("saved final CSV and Excel files retain every treatment duration response category", {
  with_temporary_directory(function(directory) {
    data <- treatment_duration_export_fixture()
    original <- serialize(data, NULL)
    saved <- save_interview_files(data, config = APP_CONFIG, root_directory = directory)
    normalized <- utils::read.csv(file.path(saved, "scenario_responses.csv"), stringsAsFactors = FALSE,
      na.strings = "", fileEncoding = "UTF-8")
    normalized <- treatment_duration_export_rows(normalized)
    testthat::expect_equal(nrow(normalized), 6L)
    testthat::expect_equal(normalized$response_type, c("category", "numeric", "category", "numeric", "unanswered", "numeric"))
    testthat::expect_equal(normalized$response_value, c(NA_real_, 6, NA_real_, 1, NA_real_, 12))
    testthat::expect_equal(normalized$category, c("below_1_month", NA, "above_12_months", NA, NA, NA))

    regimen <- utils::read.csv(file.path(saved, "regimen.csv"), stringsAsFactors = FALSE,
      na.strings = "", fileEncoding = "UTF-8")
    regimen <- treatment_duration_export_rows(regimen)
    testthat::expect_equal(nrow(regimen), 6L)
    for (field in c("product_id", "scenario", "unit", "response_type", "response_value", "category", "category_label", "response_status"))
      testthat::expect_equal(regimen[[field]], normalized[[field]], info = field)

    consolidated <- utils::read.csv(file.path(saved, session_consolidated_filename(data)), colClasses = "character",
      stringsAsFactors = FALSE, na.strings = "", fileEncoding = "UTF-8")
    consolidated <- treatment_duration_export_rows(consolidated)
    testthat::expect_equal(nrow(consolidated), 6L)
    testthat::expect_equal(consolidated$response_type, normalized$response_type)
    testthat::expect_equal(consolidated$response_value, as.character(normalized$response_value))
    testthat::expect_equal(consolidated$category, normalized$category)
    testthat::expect_equal(consolidated$response_status, normalized$response_status)

    path <- file.path(saved, interview_workbook_filename(data))
    for (id in 1:2) {
      grid <- suppressMessages(readxl::read_excel(path, sheet = paste0("Product ", id), col_names = FALSE,
        col_types = "list", trim_ws = FALSE, .name_repair = "minimal"))
      title <- which(vapply(grid[[1]], function(value) identical(value, "3.6 Total Duration of Treatment"), logical(1)))
      testthat::expect_length(title, 1L)
      expected <- treatment_duration_workbook_block(data, id)[[1]]$rows
      for (index in seq_along(expected)) for (column in 1:4)
        testthat::expect_equal(grid[[column]][[title + index + 1L]], expected[[index]][[column]])
    }
    chunks <- suppressMessages(readxl::read_excel(path, sheet = "Recorded data", skip = 2L,
      col_types = "text", trim_ws = FALSE))
    source <- jsonlite::fromJSON(paste(chunks$JSON, collapse = ""), simplifyVector = FALSE)
    testthat::expect_equal(source, excel_test_json_source(data))
    json <- jsonlite::read_json(file.path(saved, "session.json"))
    for (id in 1:2) testthat::expect_equal(json$products[[id]]$regimen$treatment_duration,
      excel_test_json_source(data)$products[[id]]$regimen$treatment_duration)
    testthat::expect_equal(serialize(data, NULL), original)
  })
})

testthat::test_that("preexisting records have unanswered treatment durations without interpreting retired answers", {
  data <- make_session()
  data$products <- data$products[1L]
  data$metadata$product_count <- 1L
  data$products[[1]]$regimen$treatment_duration <- NULL
  data$products[[1]]$regimen$duration_value <- 8
  data$products[[1]]$regimen$duration_unit <- "weeks"
  original <- serialize(data, NULL)
  rows <- treatment_duration_export_rows(session_to_consolidated_rows(data))
  testthat::expect_equal(nrow(rows), 3L)
  testthat::expect_true(all(rows$response_type == "unanswered"))
  testthat::expect_true(all(rows$response_status == "unanswered"))
  testthat::expect_true(all(is.na(rows$response_value)))
  testthat::expect_true(all(is.na(rows$category)))
  block <- treatment_duration_workbook_block(data, 1L)[[1]]
  testthat::expect_true(all(vapply(block$rows, function(row) identical(row[[2]], "Unanswered"), logical(1))))
  testthat::expect_equal(serialize(data, NULL), original)

  historical <- previous_scenario_session_fixture()
  original <- serialize(historical, NULL)
  testthat::expect_equal(nrow(treatment_duration_export_rows(session_to_consolidated_rows(historical))), 0L)
  testthat::expect_length(treatment_duration_workbook_block(historical, 1L), 0L)
  testthat::expect_equal(serialize(historical, NULL), original)
})

testthat::test_that("invalid treatment durations are excluded from numeric and categorical observations", {
  data <- treatment_duration_export_fixture()
  for (index in seq_along(SCENARIO_RESPONSE_KEYS)) {
    scenario <- SCENARIO_RESPONSE_KEYS[[index]]
    data$products[[1]]$regimen$treatment_duration[[scenario]] <- list(type = "numeric",
      value = c(0, 13, 1.5)[[index]], category = NULL)
  }
  data$products[[2]]$regimen$treatment_duration$pessimistic <- list(type = "category", value = NULL, category = "unknown")
  data$products[[2]]$regimen$treatment_duration$realistic <- list(type = "category", value = 6, category = "below_1_month")
  rows <- treatment_duration_export_rows(session_to_consolidated_rows(data))
  testthat::expect_equal(rows$response_type, c(rep("invalid", 5L), "numeric"))
  testthat::expect_true(all(rows$response_status[1:5] == "invalid"))
  testthat::expect_true(all(is.na(rows$response_value[1:5])))
  testthat::expect_true(all(is.na(rows$category[1:5])))
  block <- treatment_duration_workbook_block(data, 1L)[[1]]
  testthat::expect_true(all(vapply(block$rows, function(row) identical(row[[4]], "invalid"), logical(1))))
})
