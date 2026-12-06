# Write the reference outputs that the Python translation is checked against
#   Rscript tests/make-reference.R
#
# The R workflow is the source of truth. This script writes the synthetic
# data and every deterministic output of the R functions to files, which
# tests/test_python_parity.py reads. Run it after any change to the R
# functions or the simulation, and commit the files it writes. The R test
# "the committed reference matches the R workflow" fails until you do.

source("script/helper/functions.R")
source("script/helper/simulate-data.R")

items = c("item_A", "item_B", "item_C")
input = c("overall_pos", "overall_neg")

reference_outputs = function(dat) {
  rk = build_rankings(dat, items, input)
  mod = PlackettLuce::PlackettLuce(rk$rankings)
  list(worth_table = worth_table(mod, ref = "Check"),
       model_adequacy = model_adequacy(mod),
       rankings = data.frame(item = names(rk$n_per_item),
                             n_per_item = as.integer(rk$n_per_item),
                             n_valid = rk$n_valid,
                             n_rows = rk$n_rows))
}

if (sys.nframe() == 0L) {
  dat = simulate_tricot()
  utils::write.csv(dat, "data/synthetic-tricot.csv", row.names = FALSE)
  ref = reference_outputs(dat)
  dir.create("tests/reference", showWarnings = FALSE)
  for (n in names(ref)) {
    x = ref[[n]]
    num = vapply(x, is.double, logical(1))
    x[num] = lapply(x[num], signif, digits = 12)
    utils::write.csv(x, file.path("tests/reference", paste0(gsub("_", "-", n), ".csv")),
                     row.names = FALSE)
  }
  writeLines(c(paste("R", getRversion()),
               paste("PlackettLuce", utils::packageVersion("PlackettLuce")),
               paste("gosset", utils::packageVersion("gosset")),
               paste("qvcalc", utils::packageVersion("qvcalc"))),
             "tests/reference/versions.txt")
}
