command_arguments <- commandArgs(trailingOnly = FALSE)
file_argument <- grep("^--file=", command_arguments, value = TRUE)

if (length(file_argument) == 1L) {
  script_path <- sub("^--file=", "", file_argument)
  project_directory <- dirname(normalizePath(script_path, mustWork = TRUE))
  setwd(project_directory)
}

source(file.path("R", "runtime.R"))
require_study_runtime()

shiny::runApp(
  appDir = ".",
  host = "127.0.0.1",
  launch.browser = TRUE
)
