# Run the tests of this use case from the use-case folder
#   Rscript tests/run-tests.R

library("PlackettLuce")
library("gosset")

source("script/helper/functions.R")
source("script/helper/simulate-data.R")

for (f in c("tests/test-does-this-variety-fit-the-product-profile.R",
            "tests/test-open-data.R")) {
  testthat::test_file(f, reporter = "summary", stop_on_failure = TRUE)
}
