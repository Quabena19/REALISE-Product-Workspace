testthat::test_that("the R version baseline is explicit and package manifest matches the lock", {
  baseline <- read.dcf(file.path(project_root, "BASELINE.dcf"))
  lock <- jsonlite::read_json(file.path(project_root, "renv.lock"))
  manifest <- utils::read.csv(file.path(project_root, "package-versions.csv"), colClasses = "character")
  testthat::expect_identical(unname(baseline[1, "R-Version"]), lock$R$Version)
  testthat::expect_identical(anyDuplicated(manifest$package), 0L)
  testthat::expect_equal(nrow(manifest), length(lock$Packages))
  testthat::expect_setequal(manifest$package, names(lock$Packages))
  for (i in seq_len(nrow(manifest)))
    testthat::expect_equal(manifest$version[i], lock$Packages[[manifest$package[i]]]$Version)
})

testthat::test_that("the validated R 4.6.1 runtime is accepted", {
  e <- new.env(parent = globalenv())
  sys.source(file.path(project_root, "R/runtime.R"), envir = e)
  e$getRversion <- function() numeric_version("4.6.1")
  result <- e$runtime_report(project_root)
  testthat::expect_identical(result$r_version, "4.6.1")
  testthat::expect_true(result$ok, info = paste(result$problems, collapse = "\n"))
  testthat::expect_length(result$problems, 0L)
})

testthat::test_that("the project library uses the restored layout", {
  e <- new.env(parent = globalenv())
  sys.source(file.path(project_root, "R/runtime.R"), envir = e)
  e$getRversion <- function() numeric_version("4.6.1")
  expected <- if (.Platform$OS.type == "windows") {
    file.path(project_root, "renv", "library", "windows", "R-4.6", R.version$platform)
  } else {
    file.path(project_root, "renv", "library", "R-4.6.1", R.version$platform)
  }
  testthat::expect_identical(e$realise_library(project_root), expected)
  testthat::expect_true(dir.exists(expected))
})

testthat::test_that("a wrong R version produces an exact upgrade/select prompt", {
  e <- new.env(parent = globalenv())
  sys.source(file.path(project_root, "R/runtime.R"), envir = e)
  for (version in c("4.5.3", "4.6.0")) {
    e$getRversion <- function() numeric_version(version)
    result <- e$runtime_report(project_root)
    testthat::expect_false(result$ok)
    testthat::expect_match(result$problems[1], "requires R 4.6.1", fixed = TRUE)
    testthat::expect_match(result$problems[1], paste("running R", version), fixed = TRUE)
    testthat::expect_match(result$problems[1], "Install/select R 4.6.1", fixed = TRUE)
    testthat::expect_match(result$problems[1], "source('install_packages.R')", fixed = TRUE)
  }
})
