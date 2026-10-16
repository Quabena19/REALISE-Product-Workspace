minimum_versions <- c(
  shiny = "1.8.0",
  jsonlite = "1.8.8",
  zip = "2.3.1",
  openxlsx = "4.2.5",
  readxl = "1.4.3",
  testthat = "3.2.1"
)

needs_install <- vapply(names(minimum_versions), function(package) {
  if (!requireNamespace(package, quietly = TRUE)) {
    return(TRUE)
  }
  utils::compareVersion(as.character(utils::packageVersion(package)), minimum_versions[[package]]) < 0L
}, logical(1))

packages_to_install <- names(minimum_versions)[needs_install]
if (length(packages_to_install) > 0L) {
  install.packages(
    packages_to_install,
    repos = "https://cloud.r-project.org",
    dependencies = TRUE
  )
}

message("Required packages are installed at or above the minimum versions.")
