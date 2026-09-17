minimum_versions <- c(
  shiny = "1.8.0",
  jsonlite = "1.8.8",
  zip = "2.3.1",
  testthat = "3.2.1"
)

installed <- installed.packages()
needs_install <- vapply(names(minimum_versions), function(package) {
  if (!package %in% rownames(installed)) {
    return(TRUE)
  }
  utils::compareVersion(installed[package, "Version"], minimum_versions[[package]]) < 0L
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
