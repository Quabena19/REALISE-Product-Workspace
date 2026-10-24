excel_test_grid <- function(path, sheet) {
  suppressMessages(readxl::read_excel(path, sheet = sheet, col_names = FALSE,
    col_types = "list", trim_ws = FALSE, .name_repair = "minimal"))
}

excel_test_text <- function(grid) {
  # Windows Excel/XML readers may expose line breaks as CRLF. Source JSON below
  # is compared exactly; display text uses the same logical newline convention.
  unlist(lapply(grid, function(column) lapply(column, function(value) {
    gsub("\r\n", "\n", as.character(value), fixed = TRUE)
  })), use.names = FALSE)
}

excel_test_has_pair <- function(grid, aspirational, realistic) {
  if (ncol(grid) < 3L) return(FALSE)
  any(vapply(seq_len(nrow(grid)), function(row) {
    identical(grid[[2]][[row]], aspirational) && identical(grid[[3]][[row]], realistic)
  }, logical(1)))
}

excel_test_source <- function(path) {
  chunks <- suppressMessages(readxl::read_excel(path, sheet = "Recorded data",
    skip = 2L, col_types = "text", trim_ws = FALSE))
  jsonlite::fromJSON(paste(chunks$JSON, collapse = ""), simplifyVector = FALSE)
}

excel_test_xml <- function(path, directory) {
  zip::unzip(path, exdir = directory)
  files <- list.files(file.path(directory, "xl", "worksheets"), pattern = "^sheet[0-9]+\\.xml$", full.names = TRUE)
  list(
    workbook = paste(readLines(file.path(directory, "xl", "workbook.xml"), warn = FALSE), collapse = ""),
    styles = paste(readLines(file.path(directory, "xl", "styles.xml"), warn = FALSE), collapse = ""),
    sheets = vapply(files, function(file) paste(readLines(file, warn = FALSE), collapse = ""), character(1))
  )
}

testthat::test_that("Excel filenames use the interview code and dynamic worksheets follow actual product records", {
  with_temporary_directory(function(directory) {
    testthat::expect_equal(interview_workbook_filename(make_session()), "REALISE_Interview_EXP-TEST-001.xlsx")
    data <- make_session(5)
    data$closing <- NULL
    for (count in c(0L, 1L, 3L, 5L)) {
      data$products <- make_session(5)$products[seq_len(count)]
      sections <- interview_workbook_sections(data)
      expected <- c("Section 0 & 1", "Section 2", paste0("Product ", seq_len(count)), "Closing")
      if (count == 0L) expected <- c("Section 0 & 1", "Section 2", "Closing")
      testthat::expect_equal(names(sections), expected)
      path <- file.path(directory, paste0("count-", count, ".xlsx"))
      write_interview_workbook(data, path)
      testthat::expect_equal(readxl::excel_sheets(path), c(expected, "Recorded data"))
    }
    data$products <- list(collect_product(list(), 2L), collect_product(list(), 5L))
    testthat::expect_equal(names(interview_workbook_sections(data)),
      c("Section 0 & 1", "Section 2", "Product 2", "Product 5", "Closing"))
    data$closing <- list(most_uncertain_or_changeable_judgments = "", missing_characteristics_or_model_inputs = NA_character_, additional_comments_or_revisions = "")
    testthat::expect_true("Closing" %in% names(interview_workbook_sections(data)))
    data$closing$additional_comments_or_revisions <- "No"
    testthat::expect_true("Closing" %in% names(interview_workbook_sections(data)))
    data$metadata$session_code <- "../A:B?C"
    testthat::expect_false(grepl("[/\\\\:*?<>|]", interview_workbook_filename(data)))
    data$metadata$session_code <- ""
    testthat::expect_equal(interview_workbook_filename(data), "REALISE_Interview_session.xlsx")
    partial <- list(metadata = list(schema_version = APP_CONFIG$schema_version,
      session_code = "PARTIAL-RECORD"), products = list(list(product_id = 1L)))
    partial_path <- file.path(directory, "shallow-partial.xlsx")
    write_interview_workbook(partial, partial_path)
    testthat::expect_equal(readxl::excel_sheets(partial_path),
      c("Section 0 & 1", "Section 2", "Product 1", "Closing", "Recorded data"))
    testthat::expect_true("Unanswered" %in% excel_test_text(excel_test_grid(partial_path, "Product 1")))
    partial_metadata <- excel_test_text(excel_test_grid(partial_path, "Section 0 & 1"))
    testthat::expect_true("not_evaluated" %in% partial_metadata)
    testthat::expect_true(any(grepl("incomplete saved record", partial_metadata, fixed = TRUE)))
    testthat::expect_equal(excel_test_source(partial_path), excel_test_json_source(partial))
  })
})

testthat::test_that("Excel sections present questionnaire order, catalogue provenance, and product-specific relationships", {
  with_temporary_directory(function(directory) {
    data <- make_session()
    sections <- interview_workbook_sections(data)
    for (id in 1:3) {
      section <- sections[[paste0("Product ", id)]]
      titles <- vapply(section$blocks, function(block) block$title, character(1))
      headers <- c("3.1 Product Construction", "3.2 Intended Cure Outcome and Probabilities",
        "3.3 Clinical Eligibility", "3.5 Delivery and Monitoring", "3.6 Regimen and Component Administration")
      positions <- vapply(headers, function(header) {
        matches <- which(titles == header)
        if (length(matches)) matches[[1]] else NA_integer_
      }, integer(1))
      testthat::expect_false(anyNA(positions))
      testthat::expect_true(all(diff(positions) > 0L))
    }
    path <- file.path(directory, "sections.xlsx")
    write_interview_workbook(data, path)
    profile <- excel_test_text(excel_test_grid(path, "Section 0 & 1"))
    for (value in c(data$metadata$session_code, data$metadata$facilitator_initials,
                    data$opening$financial_interests_details, data$expert_profile$other_expertise,
                    data$expert_profile$countries_or_regions)) {
      testthat::expect_true(value %in% profile, info = value)
    }
    components <- excel_test_text(excel_test_grid(path, "Section 2"))
    testthat::expect_true(any(grepl("predefined|standard", components, ignore.case = TRUE)))
    testthat::expect_true(any(grepl("expert.*(provided|added|response)", components, ignore.case = TRUE)))
    testthat::expect_true(data$component_review$expert_added_components[[1]]$component %in% components)
    testthat::expect_true(data$component_review$expert_added_components[[1]]$scope %in% components)
    testthat::expect_true(data$component_review$component_refinements[[1]]$recommendation %in% components)
    for (id in 1:3) {
      text <- excel_test_text(excel_test_grid(path, paste0("Product ", id)))
      product <- data$products[[id]]
      for (value in c(product$eligibility$other, product$delivery$immediate_monitoring_other))
        testthat::expect_true(value %in% text, info = value)
      for (scenario in SCENARIO_RESPONSE_LABELS) testthat::expect_true(scenario %in% text)
      for (row in product$regimen$component_administrations) {
        testthat::expect_true(row$number %in% text)
        testthat::expect_true(row$administration_timing %in% text)
        testthat::expect_true(any(grepl(row$component_code, text, fixed = TRUE)))
      }
      other_products <- setdiff(1:3, id)
      for (other in other_products) testthat::expect_false(data$products[[other]]$eligibility$other %in% text)
    }
  })
})

testthat::test_that("Excel rejects mixed-session product records and duplicate product identifiers", {
  data <- make_session()
  data$products[[1]]$session_code <- data$metadata$session_code
  testthat::expect_length(interview_workbook_sections(data), 6L)
  data$products[[1]]$session_code <- "FOREIGN-SESSION"
  testthat::expect_error(interview_workbook_sections(data), "different interview session", fixed = TRUE)
  data <- make_session()
  data$products[[1]]$regimen$component_administrations[[1]]$product_id <- 2L
  testthat::expect_error(interview_workbook_sections(data), "different product", fixed = TRUE)
  data <- make_session()
  data$products[[2]]$product_id <- 1L
  testthat::expect_error(interview_workbook_sections(data), "Duplicate product", fixed = TRUE)
})

testthat::test_that("Excel preserves typed adjacent scenario estimates, unanswered values, and complete literal text", {
  with_temporary_directory(function(directory) {
    input <- make_mock_input()
    input$p1_initial_remission_p20 <- 83
    input$p1_initial_remission_p50 <- 17
    input$p1_sustained_remission_1_p20 <- 0
    input$p1_sustained_remission_1_p50 <- NA_real_
    input$p1_inpatient_admissions_pessimistic <- list(type = "category", value = NULL, category = "more_than_10")
    input$p1_outpatient_visits_optimistic <- list(type = "numeric", value = 0, category = NULL)
    data <- make_session(input = input)
    literal <- "  =SUM(A1:A2)\nSecond line with commas, quotes \"retained\", and Unicode \u03b1  "
    data$products[[1]]$eligibility$other <- literal
    data$products[[1]]$eligibility$cd4 <- "+1+2"
    data$products[[1]]$eligibility$pregnancy <- "@sample"
    data$closing$additional_comments_or_revisions <- "-10+5"
    original <- serialize(data, NULL)
    tables_before <- session_to_tables(data)
    path <- file.path(directory, "typed-values.xlsx")
    write_interview_workbook(data, path)
    grid <- excel_test_grid(path, "Product 1")
    text <- excel_test_text(grid)
    testthat::expect_true(excel_test_has_pair(grid, 83, 17))
    testthat::expect_true(excel_test_has_pair(grid, 0, "Unanswered"))
    for (value in c(literal, "+1+2", "@sample", "More than 10", "0")) testthat::expect_true(value %in% text, info = value)
    testthat::expect_true("-10+5" %in% excel_test_text(excel_test_grid(path, "Closing")))
    validation_text <- excel_test_text(excel_test_grid(path, "Section 0 & 1"))
    testthat::expect_true("Current instrument validation" %in% validation_text)
    testthat::expect_true(any(grepl("83 is not a multiple of 5", validation_text, fixed = TRUE)))
    testthat::expect_equal(serialize(data, NULL), original)
    testthat::expect_equal(session_to_tables(data), tables_before)
    xml <- excel_test_xml(path, file.path(directory, "xml"))
    testthat::expect_false(any(grepl("<f(?:[ >])", xml$sheets, perl = TRUE)))
    testthat::expect_match(xml$styles, 'wrapText="1"', fixed = TRUE)
    testthat::expect_true(any(grepl('state="frozen"', xml$sheets, fixed = TRUE)))
    testthat::expect_true(any(grepl("<col ", xml$sheets, fixed = TRUE)))
    testthat::expect_true(grepl('name="Recorded data"[^>]*state="hidden"', xml$workbook))
    testthat::expect_equal(excel_test_source(path), excel_test_json_source(data))
  })
})

testthat::test_that("Excel keeps current sustained control and historical cumulative loss values distinct", {
  with_temporary_directory(function(directory) {
    data <- make_session()
    path <- file.path(directory, "current.xlsx")
    write_interview_workbook(data, path)
    current <- excel_test_grid(path, "Product 1")
    testthat::expect_true(any(grepl("Probability of Sustained ART-Free Viral Control Over Time", excel_test_text(current), fixed = TRUE)))
    testthat::expect_true(excel_test_has_pair(current, 75, 85))
    testthat::expect_true("P20 - Pessimistic (%)" %in% excel_test_text(current))
    testthat::expect_true("P50 - Realistic (median) (%)" %in% excel_test_text(current))
    testthat::expect_true(any(grepl("40 initial responders", excel_test_text(current), fixed = TRUE)))
    for (schema in c("2.0.0", "2.1.0", "2.2.0")) {
      old <- if (schema == "2.2.0") previous_sustained_count_session_fixture() else previous_scenario_session_fixture()
      old$metadata$schema_version <- schema
      original <- serialize(old, NULL)
      path <- file.path(directory, paste0("historic-", schema, ".xlsx"))
      write_interview_workbook(old, path)
      historical <- excel_test_grid(path, "Product 1")
      text <- excel_test_text(historical)
      expected_title <- if (schema == "2.2.0") "Sustained ART-Free Viral Control Over Time (historical counts)" else "Probability of Losing the Intended Cure Outcome Over Time"
      testthat::expect_true(any(grepl(expected_title, text, fixed = TRUE)))
      testthat::expect_false("Aspirational (%)" %in% text)
      testthat::expect_true(excel_test_has_pair(historical, if (schema == "2.2.0") 98 else 2, if (schema == "2.2.0") 88 else 12))
      testthat::expect_equal(excel_test_source(path), excel_test_json_source(old))
      testthat::expect_equal(serialize(old, NULL), original)
      old_metadata <- excel_test_text(excel_test_grid(path, "Section 0 & 1"))
      testthat::expect_false("Current instrument validation" %in% old_metadata)
      restored <- as_revised_session_data(old)
      restored_path <- file.path(directory, paste0("restored-", schema, ".xlsx"))
      write_interview_workbook(restored, restored_path)
      restored_metadata <- excel_test_text(excel_test_grid(restored_path, "Section 0 & 1"))
      testthat::expect_false(any(grepl("converted as 100 minus the recorded cumulative loss", restored_metadata, fixed = TRUE)))
      restored_product <- excel_test_grid(restored_path, "Product 1")
      testthat::expect_true(excel_test_has_pair(restored_product, if (schema == "2.2.0") 98 else 2, if (schema == "2.2.0") 88 else 12))
      testthat::expect_equal(excel_test_source(restored_path)$legacy_session, excel_test_json_source(old))
    }
  })
})

testthat::test_that("Excel percent tables use the same product-specific P50 denominator for all three percentiles", {
  with_temporary_directory(function(directory) {
    input <- make_mock_input()
    input$product_outcome_2 <- "R"
    input$p1_initial_remission_p20 <- 90
    input$p1_initial_remission_p50 <- 30
    input$p2_initial_remission_p20 <- 80
    input$p2_initial_remission_p50 <- 70
    data <- make_session(input = input)
    path <- file.path(directory, "percentage-denominators.xlsx")
    write_interview_workbook(data, path)
    for (id in 1:2) {
      section <- interview_workbook_sections(data)[[paste0("Product ", id)]]
      blocks <- section$blocks[vapply(section$blocks, function(block) grepl("3.2.4", block$title, fixed = TRUE), logical(1))]
      testthat::expect_length(blocks, 1L)
      testthat::expect_equal(blocks[[1]]$columns[2:3], c("P20 - Pessimistic (%)", "P50 - Realistic (median) (%)"))
      text <- excel_test_text(excel_test_grid(path, paste0("Product ", id)))
      testthat::expect_true(any(grepl(paste(c(30, 70)[[id]], "initial responders"), text, fixed = TRUE)))
      testthat::expect_false(any(grepl(paste(c(90, 80)[[id]], "initial responders"), text, fixed = TRUE)))
    }
  })
})

testthat::test_that("hidden Excel source retains inactive drafts, retired fields, archived sessions, and long text losslessly", {
  with_temporary_directory(function(directory) {
    data <- make_session()
    data$products[[1]]$input_state$p1_administrations_G <- "Inactive administration text"
    data$products[[1]]$input_state$p1_initial_eradication_aspirational <- 96.25
    data$products[[1]]$input_state$p1_sustained_remission_2_realistic <- NA_real_
    data$products[[1]]$unknown_saved_field <- list("Future recorded data", FALSE, 0)
    data$legacy_session <- previous_scenario_session_fixture()
    data$legacy_session$metadata$session_code <- "ARCHIVE-OTHER-SESSION"
    data$legacy_session$closing$additional_comments_or_revisions <- "Archived interview comments"
    data$closing$additional_comments_or_revisions <- paste(rep("Long text with \u03b1 and line breaks\n", 1500), collapse = "")
    path <- file.path(directory, "lossless-source.xlsx")
    write_interview_workbook(data, path)
    restored <- excel_test_source(path)
    testthat::expect_equal(restored, excel_test_json_source(data))
    testthat::expect_equal(restored$products[[1]]$input_state$p1_initial_eradication_aspirational, 96.25)
    testthat::expect_null(restored$products[[1]]$input_state$p1_sustained_remission_2_realistic)
    testthat::expect_equal(restored$legacy_session$products[[1]]$regimen$duration_value,
      data$legacy_session$products[[1]]$regimen$duration_value)
    testthat::expect_equal(restored$legacy_session$products[[1]]$remission_duration_category,
      data$legacy_session$products[[1]]$remission_duration_category)
    product <- excel_test_text(excel_test_grid(path, "Product 1"))
    testthat::expect_false("ARCHIVE-OTHER-SESSION" %in% product)
    testthat::expect_false("Archived interview comments" %in% product)
    testthat::expect_false("Inactive administration text" %in% product)
    metadata <- excel_test_text(excel_test_grid(path, "Section 0 & 1"))
    testthat::expect_false("Recovery of historical ART-free viral-control estimates" %in% metadata)
  })
})

testthat::test_that("scenario workbook rows retain numeric, category, unanswered and explicit zero responses", {
  with_temporary_directory(function(directory) {
    data <- make_session()
    numeric <- function(value) list(type = "numeric", value = value, category = NULL)
    category <- function(value) list(type = "category", value = NULL, category = value)
    data$products[[1]]$art_free_control_length <- list(pessimistic = category("less_than_1"),
      realistic = numeric(7), optimistic = category("more_than_20"))
    data$products[[1]]$delivery$followup_frequency <- list(pessimistic = numeric(1),
      realistic = unanswered_scenario_response(), optimistic = category("more_than_12"))
    data$products[[1]]$regimen$inpatient_admissions <- list(pessimistic = category("more_than_10"),
      realistic = numeric(2), optimistic = numeric(0))
    data$products[[1]]$regimen$outpatient_visits <- list(pessimistic = numeric(10),
      realistic = numeric(4), optimistic = unanswered_scenario_response())
    original <- serialize(data, NULL)
    sections <- interview_workbook_sections(data)
    titles <- vapply(sections[["Product 1"]]$blocks, function(block) block$title, character(1))
    testthat::expect_true(match("3.2.3 length of ART free control", titles) <
      match("3.2.4 Probability of Sustained ART-Free Viral Control Over Time", titles))
    eradication_titles <- vapply(sections[["Product 2"]]$blocks, function(block) block$title, character(1))
    testthat::expect_false("3.2.3 length of ART free control" %in% eradication_titles)
    shallow <- data
    shallow$products[[1]]$outcome_assessments <- NULL
    shallow_titles <- vapply(interview_workbook_sections(shallow)[["Product 1"]]$blocks, function(block) block$title, character(1))
    testthat::expect_true("3.2.3 length of ART free control" %in% shallow_titles)
    path <- file.path(directory, "scenario-responses.xlsx")
    write_interview_workbook(data, path)
    grid <- excel_test_grid(path, "Product 1")
    text <- excel_test_text(grid)
    for (value in c("Pessimistic", "Realistic", "Optimistic", "Less than 1 year", "More than 20 years",
        "More than 12 months", "More than 10", "Unanswered", "numeric", "category", "unanswered"))
      testthat::expect_true(value %in% text, info = value)
    testthat::expect_true(excel_test_has_pair(grid, 0, "admissions"))
    testthat::expect_true(excel_test_has_pair(grid, 7, "years"))
    testthat::expect_equal(excel_test_source(path), excel_test_json_source(data))
    testthat::expect_equal(serialize(data, NULL), original)
  })
})

testthat::test_that("schema 2.4 workbook keeps percentile and eligibility meanings with readable retired questions", {
  with_temporary_directory(function(directory) {
    old <- make_session()
    old$metadata$schema_version <- "2.4.0"
    old$products[[1]]$delivery$long_term_monitoring <- c("enhanced", "other")
    old$products[[1]]$delivery$long_term_monitoring_other <- "Original monitoring text, retained exactly"
    old$products[[1]]$regimen$inpatient_admissions <- "2 planned, another if needed"
    old$products[[1]]$regimen$outpatient_visits <- "20 plus visits as needed"
    for (id in seq_along(old$products)) {
      old$products[[id]]$art_free_control_length <- NULL
      old$products[[id]]$delivery$followup_frequency <- NULL
    }
    original <- serialize(old, NULL)
    path <- file.path(directory, "schema-2.4.xlsx")
    write_interview_workbook(old, path)
    text <- excel_test_text(excel_test_grid(path, "Product 1"))
    for (value in c("3.2.3 Probability of Sustained ART-Free Viral Control Over Time", "P20 - Pessimistic (%)",
        "3.3 Clinical Eligibility", "Original monitoring text, retained exactly", "2 planned, another if needed",
        "20 plus visits as needed")) testthat::expect_true(value %in% text, info = value)
    testthat::expect_false("3.2.3 length of ART free control" %in% text)
    testthat::expect_equal(excel_test_source(path), excel_test_json_source(old))
    testthat::expect_equal(serialize(old, NULL), original)
    restored <- as_revised_session_data(old)
    path <- file.path(directory, "restored-schema-2.4.xlsx")
    write_interview_workbook(restored, path)
    restored_text <- excel_test_text(excel_test_grid(path, "Product 1"))
    for (value in c("Historical long-term monitoring from schema 2.4.0", "Original monitoring text, retained exactly",
        "Historical treatment-related healthcare encounters from schema 2.4.0", "2 planned, another if needed",
        "20 plus visits as needed")) testthat::expect_true(value %in% restored_text, info = value)
    testthat::expect_equal(excel_test_source(path)$legacy_session, excel_test_json_source(old))
  })
})
