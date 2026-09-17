if (!requireNamespace("testthat", quietly = TRUE)) {
  stop("Package 'testthat' is required to run the automated tests.", call. = FALSE)
}

project_root <- normalizePath(".", winslash = "/", mustWork = TRUE)
Sys.setenv(REALISE_PROJECT_ROOT = project_root)

testthat::test_dir(
  file.path(project_root, "tests", "testthat"),
  reporter = "summary",
  stop_on_failure = TRUE,
  stop_on_warning = FALSE
)
