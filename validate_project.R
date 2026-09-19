project_root <- normalizePath(".", winslash = "/", mustWork = TRUE)
source(file.path("R", "runtime.R"))
require_study_runtime()

required_files <- c(
  "app.R",
  "config.R",
  "install_packages.R",
  "run_app.R",
  file.path("R", "constants.R"),
  file.path("R", "helpers.R"),
  file.path("R", "data_model.R"),
  file.path("R", "export_helpers.R"),
  file.path("R", "ui_helpers.R"),
  file.path("www", "styles.css"),
  file.path("www", "app.js")
)

missing_files <- required_files[!file.exists(file.path(project_root, required_files))]
if (length(missing_files) > 0L) {
  stop("Missing required project files: ", paste(missing_files, collapse = ", "), call. = FALSE)
}

r_files <- c(list.files(project_root, pattern = "\\.[Rr]$", full.names = TRUE),
             list.files(file.path(project_root, "R"), pattern = "\\.[Rr]$", full.names = TRUE),
             list.files(file.path(project_root, "tests"), pattern = "\\.[Rr]$", full.names = TRUE, recursive = TRUE))
for (file in r_files) {
  parse(file = file, keep.source = TRUE)
}
message("R syntax check passed for ", length(r_files), " files.")

required_packages <- c("shiny", "jsonlite", "zip", "uuid", "testthat")
missing_packages <- required_packages[!vapply(
  required_packages,
  requireNamespace,
  quietly = TRUE,
  FUN.VALUE = logical(1)
)]
if (length(missing_packages) > 0L) {
  stop(
    "Missing packages: ", paste(missing_packages, collapse = ", "),
    ". Run source('install_packages.R') and repeat validation.",
    call. = FALSE
  )
}

if (!"zipr" %in% getNamespaceExports("zip")) {
  stop("The installed 'zip' package does not export zipr().", call. = FALSE)
}

Sys.setenv(REALISE_PROJECT_ROOT = project_root)
testthat::test_dir(
  file.path(project_root, "tests", "testthat"),
  reporter = "summary",
  stop_on_failure = TRUE,
  stop_on_warning = FALSE
)

app_result <- source(file.path(project_root, "app.R"), local = new.env(parent = globalenv()))
if (!inherits(app_result$value, "shiny.appobj")) {
  stop("app.R did not create a Shiny application object.", call. = FALSE)
}

message("All REALISE Product Workspace validation checks passed.")
