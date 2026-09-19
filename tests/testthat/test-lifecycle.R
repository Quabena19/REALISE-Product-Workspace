fixture_session <- function() assemble_session_data(make_mock_input(), 3L, "2026-09-18T12:00:00Z")

testthat::test_that("all CSV schemas contain stable linkage including empty tables", {
  data <- fixture_session()
  columns <- c("session_uuid", "session_code", "facilitator_id", "interview_date", "app_version",
               "instrument_version", "schema_version", "record_status", "save_revision", "save_id")
  for (table in session_to_tables(data)) {
    testthat::expect_true(all(columns %in% names(table)))
    testthat::expect_true(all(table$session_uuid == data$metadata$session_uuid))
  }
})

testthat::test_that("serialization preserves blank numerics, free text, custom components and inactive draft inputs", {
  input <- make_mock_input()
  input$custom_component_name_2 <- "Custom L"
  input$product_components_1 <- c("A", "L")
  input$p4_remission_threshold <- "inactive draft"
  input$p1_condition_open <- "Scientific rationale with Unicode: β, ≤50"
  data <- assemble_session_data(input, 3L, "2026-09-18T12:00:00Z")
  path <- tempfile(fileext = ".json")
  on.exit(unlink(path))
  write_session_json(data, path)
  restored <- read_interview(path)
  testthat::expect_equal(restored$inputs, capture_inputs(input))
  testthat::expect_equal(restored$identity$session_uuid, data$metadata$session_uuid)
  testthat::expect_equal(restored$inputs$p4_remission_threshold, "inactive draft")
  testthat::expect_true(is.na(restored$inputs$p5_prob_remission_p50))
  roundtrip <- assemble_session_data(restored$inputs, 3L, data$metadata$session_started_at_utc,
                                    identity = restored$identity)
  testthat::expect_equal(roundtrip$products, data$products)
})

testthat::test_that("legacy v0.3 JSON reconstructs scientific fields without inference", {
  data <- fixture_session()
  data$metadata$schema_version <- "1.1.0"
  data$metadata$app_version <- "0.3.0"
  data$metadata$session_uuid <- NULL
  data$workspace <- NULL
  path <- tempfile(fileext = ".json")
  on.exit(unlink(path))
  write_session_json(data, path)
  restored <- read_interview(path)
  testthat::expect_true(restored$legacy)
  testthat::expect_true(valid_uuid(restored$identity$session_uuid))
  testthat::expect_equal(restored$inputs$p1_remission_threshold,
                        "<50 copies/mL or below the assay limit of detection")
  testthat::expect_equal(restored$inputs$p1_duration_p95_type, "permanent")
  testthat::expect_equal(restored$inputs$product_components_1, c("A", "F"))
})

testthat::test_that("finalization preserves missing values and requires explicit review", {
  data <- fixture_session()
  testthat::expect_error(prepare_revision(data, "final"), "Confirm")
  testthat::expect_error(prepare_revision(data, "final", acknowledged = TRUE), "Document")
  final <- prepare_revision(data, "final", "Expert declined remaining questions.", TRUE)
  testthat::expect_equal(final$metadata$record_status, "final")
  testthat::expect_equal(final$metadata$save_revision, 1L)
  bad <- data
  bad$products[[1]]$short_label <- ""
  testthat::expect_error(prepare_revision(bad, "final", "Explained", TRUE), "Resolve")
  testthat::expect_equal(prepare_revision(bad, "draft")$metadata$record_status, "draft")
  revised <- prepare_revision(final, "draft")
  testthat::expect_equal(revised$metadata$parent_save_id, final$metadata$save_id)
  testthat::expect_equal(revised$metadata$save_revision, 2L)
  revised$metadata$session_code <- "DIFFERENT"
  testthat::expect_error(prepare_revision(revised), "already assigned")
})

testthat::test_that("inapplicable scientific values are absent from canonical exports but recoverable", {
  input <- make_mock_input()
  input$product_outcome_1 <- "E"
  data <- assemble_session_data(input, 3L, "2026-09-18T12:00:00Z")
  testthat::expect_null(data$products[[1]]$deep_dive$remission_duration_estimates)
  testthat::expect_equal(data$products[[1]]$deep_dive$outcome_definition$remission_hiv_rna_threshold_text, "")
  testthat::expect_equal(data$workspace$inputs$p1_remission_threshold, input$p1_remission_threshold)
})

testthat::test_that("autosaves rotate by UUID and a failed write does not destroy recovery", {
  root <- tempfile("recovery_"); dir.create(root)
  on.exit(unlink(root, recursive = TRUE))
  data <- fixture_session()
  for (i in 1:5) last <- write_autosave(data, root, keep = 3L)
  testthat::expect_length(list.files(dirname(last), pattern = "\\.json$"), 3L)
  testthat::expect_equal(read_interview(last)$identity$session_uuid, data$metadata$session_uuid)
  blocker <- file.path(root, "not_a_directory")
  writeLines("blocker", blocker)
  testthat::expect_error(suppressWarnings(write_autosave(data, blocker)))
  testthat::expect_true(file.exists(last))
  other <- fixture_session()
  testthat::expect_false(identical(dirname(last), dirname(write_autosave(other, root))))
})

testthat::test_that("invalid JSON, schema, and product identities fail safely", {
  path <- tempfile(fileext = ".json")
  on.exit(unlink(path))
  writeLines("{broken", path)
  testthat::expect_error(read_interview(path))
  data <- fixture_session(); data$metadata$schema_version <- "99.0"
  write_session_json(data, path)
  testthat::expect_error(read_interview(path), "Unsupported schema")
  data <- fixture_session(); data$products[[2]]$product_id <- 1L
  write_session_json(data, path)
  testthat::expect_error(read_interview(path), "Product IDs")
})

testthat::test_that("QC pools only unambiguous complete finals and never rewrites sources", {
  root <- tempfile("bundles_"); dir.create(root)
  out <- tempfile("qc_")
  on.exit(unlink(c(root, out), recursive = TRUE))
  data <- prepare_revision(fixture_session(), "final", "Expert declined remaining questions.", TRUE)
  path <- save_session_bundle(data, root)
  testthat::expect_true(verify_bundle(path))
  result <- aggregate_interviews(root, out)
  testthat::expect_length(result$included, 1L)
  pooled <- utils::read.csv(file.path(out, "master_products.csv"))
  testthat::expect_equal(nrow(pooled), 3L)
  testthat::expect_equal(unique(pooled$session_uuid), data$metadata$session_uuid)
  # A second final is never resolved by filename order or timestamp.
  second <- prepare_revision(data, "final", "Correction reviewed.", TRUE)
  save_session_bundle(second, root)
  out2 <- tempfile("qc_ambiguous_"); on.exit(unlink(out2, recursive = TRUE), add = TRUE)
  ambiguous <- aggregate_interviews(root, out2)
  testthat::expect_length(ambiguous$included, 0L)
  testthat::expect_true("multiple_finals" %in% ambiguous$issues$issue)
  # Partial synchronization and corrupt files are quarantined.
  writeLines("changed", file.path(path, "products.csv"))
  testthat::expect_error(verify_bundle(path), "checksum")
})
