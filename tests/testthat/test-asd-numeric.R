# Tests for the ASD of numeric variables
#
# Functions under test:
#   R/compute_asd.R
#   R/asd_helper.R
#   R/wtd_stdiff_functions.R
#
# Run with devtools::test(), or devtools::load_all() before sourcing this file
library(testthat)
library(data.table)

groups <- c("CONTROL", "EXPOSED")

# Cohort same age spread in both groups, with EXPOSED being 5 yearse older
cohort <- data.table(
  group = rep(groups, each = 10),
  age = c(30:39, 35:44),
  w = c(1:10, 10:1),
  one = 1
)

metadata <- data.table(
  var = "age",
  type = "NUM1",
  expectedCat = NA,
  label = "Age",
  parent = NA_character_,
  parent_cat = NA_character_,
  header = NA_character_
)

asd <- function(...) {
  out <- compute_asd(copy(cohort), metadata, "1", group_names = groups, ...)
  as.numeric(out$asd_1)
}

test_that("unweighted ASD is the mean difference over the pooled SD", {
  expect_equal(asd(), 5 / sd(1:10), tolerance = 1e-3)
})

test_that("weights of 1 give the unweighted ASD", {
  expect_equal(asd(use_weights = "one"), asd(), tolerance = 1e-3)
})

# Weighted means 36 and 38; weighted variance 330 / 54 in both groups
test_that("weighted ASD uses weighted means and variances", {
  expect_equal(asd(use_weights = "w"), 2 / sqrt(330 / 54), tolerance = 1e-6)
})
