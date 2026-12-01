# The worked example on open data runs end to end, and its R estimates agree
# with the Python reference that produced the numbers in the README

library("testthat")

test_that("the groundnut example runs and agrees with the Python reference", {
  # testthat runs each file from the tests folder, the scripts from the
  # use-case folder
  if (basename(getwd()) == "tests") {
    old = setwd("..")
    on.exit(setwd(old), add = TRUE)
  }
  skip_if_not(file.exists("data/groundnut-tza-rankings.csv"))
  source("script/02-groundnut-tanzania.R", local = new.env())
  r = read.csv("output/groundnut-tanzania-R/reliability-overall.csv")
  py = read.csv("tests/reference-python/reliability-overall.csv")
  m = merge(r, py, by = c("season", "genotype"), suffixes = c("_r", "_py"))
  expect_equal(nrow(m), nrow(py))
  # point estimates come from the same likelihood, so they should match
  expect_lt(max(abs(m$reliability_r - m$reliability_py)), 0.005)
  k = merge(read.csv("output/groundnut-tanzania-R/kendall-tau.csv"),
            read.csv("tests/reference-python/kendall-tau.csv"), by = "trait")
  expect_lt(max(abs(k$kendall_tau.x - k$kendall_tau.y)), 0.005)
})
