testthat::test_that("session export creates JSON, CSV tables, and validation report", {
  testthat::skip_if_not_installed("jsonlite")

  data <- assemble_session_data(
    input = make_mock_input(),
    n_products = 3L,
    started_at = "2026-09-16T12:00:00Z",
    config = APP_CONFIG
  )
  export_root <- tempfile(pattern = "realise_test_export_")
  dir.create(export_root)
  on.exit(unlink(export_root, recursive = TRUE, force = TRUE), add = TRUE)

  session_directory <- save_session_bundle(data, export_root, APP_CONFIG)
  expected_files <- c(
    "session.json",
    "session.csv",
    "products.csv",
    "conditions.csv",
    "outcome_definitions.csv",
    "probability_estimates.csv",
    "remission_duration_estimates.csv",
    "monitoring_schedule.csv",
    "validation_report.txt"
  )
  testthat::expect_true(all(file.exists(file.path(session_directory, expected_files))))

  product_table <- utils::read.csv(
    file.path(session_directory, "products.csv"),
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  testthat::expect_equal(nrow(product_table), 3L)

  json_data <- jsonlite::read_json(file.path(session_directory, "session.json"))
  testthat::expect_equal(json_data$metadata$session_code, "EXP-TEST-001")
})

testthat::test_that("interview save writes a complete timestamped folder", {
  testthat::skip_if_not_installed("jsonlite")

  data <- assemble_session_data(
    input = make_mock_input(),
    n_products = 3L,
    started_at = "2026-09-17T12:00:00Z",
    config = APP_CONFIG
  )
  output_root <- tempfile(pattern = "realise_box_test_")
  dir.create(output_root)
  on.exit(unlink(output_root, recursive = TRUE, force = TRUE), add = TRUE)

  session_directory <- save_interview_files(
    data,
    config = APP_CONFIG,
    root_directory = output_root
  )
  expected_files <- c(
    "session.json",
    paste0(names(session_to_tables(data)), ".csv"),
    "validation_report.txt"
  )

  testthat::expect_true(dir.exists(session_directory))
  testthat::expect_match(basename(session_directory), "^r0001_draft_")
  testthat::expect_match(basename(dirname(session_directory)), "^EXP-TEST-001_")
  testthat::expect_true(all(file.exists(file.path(session_directory, expected_files))))
})

testthat::test_that("Box destination is never silently redirected", {
  available_root <- tempfile(pattern = "realise_parent_")
  dir.create(available_root)
  on.exit(unlink(available_root, recursive = TRUE, force = TRUE), add = TRUE)

  requested <- file.path(available_root, "Interview_files")
  status <- interview_directory_status(requested)
  testthat::expect_equal(status$status, "creatable")
  testthat::expect_equal(
    ensure_interview_directory(requested),
    normalizePath(requested, winslash = "/")
  )

  unavailable <- file.path(tempfile(pattern = "missing_parent_"), "Interview_files")
  testthat::expect_equal(interview_directory_status(unavailable)$status, "unavailable")
  testthat::expect_error(
    ensure_interview_directory(unavailable),
    "WashU Box parent folder is unavailable",
    fixed = TRUE
  )
})
