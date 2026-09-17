testthat::test_that("probability percentile validation detects valid and invalid order", {
  valid <- validate_probability_triplet(10, 50, 90)
  testthat::expect_equal(valid$status, "valid")

  reversed <- validate_probability_triplet(60, 50, 90)
  testthat::expect_equal(reversed$status, "invalid")

  out_of_range <- validate_probability_triplet(-1, 50, 101)
  testthat::expect_equal(out_of_range$status, "invalid")

  incomplete <- validate_probability_triplet(10, NA, 90)
  testthat::expect_equal(incomplete$status, "incomplete")
})

testthat::test_that("duration normalization handles units and permanent duration", {
  testthat::expect_equal(duration_to_months(52, "weeks", "numeric"), 12)
  testthat::expect_equal(duration_to_months(2, "years", "numeric"), 24)
  testthat::expect_true(is.infinite(duration_to_months(1, "years", "permanent")))
  testthat::expect_true(is.na(duration_to_months(1, "years", "unable")))
})

testthat::test_that("duration triplets are compared on a common scale", {
  coherent <- list(
    p5 = list(type = "numeric", value = 12, unit = "months"),
    p50 = list(type = "numeric", value = 3, unit = "years"),
    p95 = list(type = "permanent", value = NA, unit = "years")
  )
  testthat::expect_equal(validate_duration_triplet(coherent)$status, "valid")

  incoherent <- list(
    p5 = list(type = "numeric", value = 5, unit = "years"),
    p50 = list(type = "numeric", value = 12, unit = "months"),
    p95 = list(type = "permanent", value = NA, unit = "years")
  )
  testthat::expect_equal(validate_duration_triplet(incoherent)$status, "invalid")

  unable <- list(
    p5 = list(type = "unable", value = NA, unit = "months"),
    p50 = list(type = "unable", value = NA, unit = "months"),
    p95 = list(type = "unable", value = NA, unit = "months")
  )
  testthat::expect_equal(validate_duration_triplet(unable)$status, "valid")

  blank <- list(
    p5 = list(type = "", value = NA, unit = "months"),
    p50 = list(type = "", value = NA, unit = "months"),
    p95 = list(type = "", value = NA, unit = "months")
  )
  testthat::expect_equal(validate_duration_triplet(blank)$status, "missing")
})
