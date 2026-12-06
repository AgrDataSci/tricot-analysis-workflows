# Run the tests of this use case from the use-case folder
#   Rscript tests/run-tests.R

library("PlackettLuce")
library("gosset")

source("script/helper/functions.R")
source("script/helper/simulate-data.R")
source("tests/make-reference.R")

# testthat runs from tests/, so the reference check needs the use-case folder
usecase_root = getwd()

for (f in c("tests/test-does-this-variety-fit-the-product-profile.R",
            "tests/test-open-data.R")) {
  testthat::test_file(f, reporter = "summary", stop_on_failure = TRUE)
}

# Show the open-data results in the log, since the tree exists only in R
tree = "output/groundnut-tanzania-R/tree.txt"
if (file.exists(tree)) {
  cat(readLines(tree), sep = "\n")
  print(read.csv("output/groundnut-tanzania-R/tree-summary.csv"))
  if (file.exists("output/groundnut-tanzania-R/node-rules.csv")) {
    print(read.csv("output/groundnut-tanzania-R/node-rules.csv"))
    print(head(read.csv("output/groundnut-tanzania-R/regret.csv"), 8))
  }
  g = read.csv("output/groundnut-tanzania-R/gate-and-index.csv")
  print(head(g[g$tpp_id == "TPP00420", ], 6))
  r = read.csv("output/groundnut-tanzania-R/reliability-overall.csv")
  print(head(r[r$season == "pooled", ][order(-r$reliability[r$season == "pooled"]), ], 6))
}
