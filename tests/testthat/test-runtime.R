testthat::test_that("the R version baseline is explicit and package manifest matches the lock", {
  baseline <- read.dcf(file.path(project_root, "BASELINE.dcf"))
  lock <- jsonlite::read_json(file.path(project_root, "renv.lock"))
  manifest <- utils::read.csv(file.path(project_root, "package-versions.csv"), colClasses = "character")
  testthat::expect_equal(baseline[1, "R-Version"], lock$R$Version)
  testthat::expect_setequal(manifest$package, names(lock$Packages))
  for (i in seq_len(nrow(manifest)))
    testthat::expect_equal(manifest$version[i], lock$Packages[[manifest$package[i]]]$Version)
})

testthat::test_that("a wrong R version produces an exact upgrade/select prompt", {
  e <- new.env(parent = globalenv())
  sys.source(file.path(project_root, "R/runtime.R"), envir = e)
  e$getRversion <- function() numeric_version("4.5.3")
  result <- e$runtime_report(project_root)
  testthat::expect_false(result$ok)
  testthat::expect_match(result$problems[1], "requires R 4.6.1", fixed = TRUE)
  testthat::expect_match(result$problems[1], "running R 4.5.3", fixed = TRUE)
})
