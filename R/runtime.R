# Uses only base/recommended R: startup can explain a missing package before loading it.
realise_library <- function(project = getwd()) {
  # Match the restored Windows renv layout without loading any packages.
  if (.Platform$OS.type == "windows") {
    r_version <- strsplit(as.character(getRversion()), ".", fixed = TRUE)[[1L]]
    return(file.path(project, "renv", "library", "windows",
                     paste0("R-", paste(r_version[1:2], collapse = ".")), R.version$platform))
  }
  file.path(project, "renv", "library", paste0("R-", getRversion()), R.version$platform)
}

use_realise_library <- function(project = getwd()) {
  lib <- realise_library(project)
  if (dir.exists(lib)) .libPaths(c(lib, .Library))
  invisible(lib)
}

runtime_report <- function(project = getwd()) {
  baseline <- read.dcf(file.path(project, "BASELINE.dcf"))
  target <- unname(baseline[1L, "R-Version"])
  problems <- character()
  if (!identical(as.character(getRversion()), target)) {
    problems <- c(problems, paste0(
      "This release requires R ", target, "; this computer is running R ", getRversion(), ".\n",
      "Install/select R ", target, " (do not uninstall another project's R):\n",
      "https://cran.r-project.org/bin/windows/base/old/", target, "/\n",
      "Then restart R/RStudio and run source('install_packages.R')."
    ))
  }
  expected <- utils::read.csv(file.path(project, "package-versions.csv"), stringsAsFactors = FALSE)
  installed <- utils::installed.packages(lib.loc = realise_library(project))
  actual <- installed[match(expected$package, installed[, "Package"]), "Version"]
  bad <- is.na(actual) | actual != expected$version
  if (any(bad)) problems <- c(problems, paste0(
    "Project packages do not match the study baseline:\n",
    paste(paste0(expected$package[bad], ": required ", expected$version[bad],
                 "; installed ", ifelse(is.na(actual[bad]), "not installed", actual[bad])), collapse = "\n"),
    "\nRun source('install_packages.R') BEFORE an interview to restore these exact versions."
  ))
  loaded <- intersect(expected$package, loadedNamespaces())
  for (package in loaded) {
    target_package <- expected$version[expected$package == package]
    if (as.character(getNamespaceVersion(package)) != target_package)
      problems <- c(problems, paste0(package, " is already loaded at a different version. Restart R/RStudio before launching the study app."))
  }
  list(ok = length(problems) == 0L, problems = problems, r_version = target)
}

require_study_runtime <- function(project = getwd()) {
  use_realise_library(project)
  result <- runtime_report(project)
  if (!result$ok) stop(paste(result$problems, collapse = "\n\n"), call. = FALSE)
  invisible(result)
}
