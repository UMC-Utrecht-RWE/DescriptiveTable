# Tests for weighted standardized differences
library(testthat)

test_that("binary ASD uses custom group names and the named group column", {
  data <- data.frame(
    arm = rep(c("usual care", "new treatment"), each = 4),
    response = c(0, 0, 1, 1, 0, 1, 1, 1),
    wt = c(3, 1, 1, 1, 1, 1, 2, 2)
  )

  result <- wtd.stddiff.binary(
    data,
    gcol = 1,
    vcol = 2,
    var = "response",
    group = "arm",
    use_weights = "wt",
    group_names = c("usual care", "new treatment")
  )

  expect_equal(result[1, "p.c"], 1 / 3)
  expect_equal(result[1, "p.t"], 5 / 6)
  expect_equal(
    result[1, "stddiff"],
    abs(5 / 6 - 1 / 3) /
      sqrt(((5 / 6) * (1 - 5 / 6) + (1 / 3) * (1 - 1 / 3)) / 2)
  )
})

test_that("binary ASD correctly uses dynamic group and group_names in sapply filtering", {
  # Test that sapply with group_names correctly filters data for different group labels
  # Ensure binary outcomes are 0 and 1 so they convert correctly to proportions
  data <- data.frame(
    grp = rep(c("GroupA", "GroupB"), each = 5),
    outcome = c(0, 1, 0, 1, 1, 1, 1, 0, 1, 0),
    weight = c(1, 1, 1, 1, 1, 2, 1, 1, 1, 1)
  )

  result <- wtd.stddiff.binary(
    data,
    gcol = 1,
    vcol = 2,
    var = "outcome",
    group = "grp",
    use_weights = "weight",
    group_names = c("GroupA", "GroupB")
  )

  expect_equal(result[1, "p.c"], 0.6)
  expect_equal(result[1, "p.t"], 4 / 6, tolerance = 1e-6)
  expect_true(result[1, "stddiff"] >= 0)
})
