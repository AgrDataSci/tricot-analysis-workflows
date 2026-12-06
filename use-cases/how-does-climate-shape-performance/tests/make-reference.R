# Write the reference outputs that the Python translation is checked against
#   Rscript tests/make-reference.R
#
# The R workflow is the source of truth. This script writes the synthetic
# trial and its daily climate, rounded to two decimals so the files stay
# small, and the outputs of the R functions on those same rounded values, to
# files that tests/test_python_parity.py reads. Run it after any change to
# the R functions or the simulation, and commit the files it writes. The R
# test "the committed reference matches the R workflow" fails until you do.

# pltree() looks up plfit() on the search path, so attach PlackettLuce
library("PlackettLuce")

source("script/helper/functions.R")
source("script/helper/simulate-data.R")

REF_DATA = list("synthetic-trial.csv" = "trial")

reference_inputs = function() {
  sim = simulate_climate_trial()
  sim$temp = round(sim$temp, 2)
  sim$rain = round(sim$rain, 2)
  sim$trial$planting = as.character(sim$trial$planting)
  sim
}

reference_outputs = function(sim) {
  dat = sim$trial
  planting = as.Date(dat$planting)
  R = gosset::rank_tricot(dat, c("item_A", "item_B", "item_C"),
                          c("overall_pos", "overall_neg"), validate.rankings = TRUE)
  window = phenology_window(sim$temp, planting, tbase = 10, degree_days = 900)
  ci = climate_indices(sim$temp, sim$rain, planting, window)
  keep = stats::complete.cases(ci)
  tree = fit_climate_tree(R[keep, ], ci[keep, ])
  worth = t(stats::coef(tree, ref = "Check", log = TRUE))
  colnames(worth) = paste0("node_", partykit::nodeids(tree, terminal = TRUE))
  windows = list(gdd_to_flowering = window,
                 fixed_30_days = rep(30, nrow(dat)),
                 fixed_90_days = rep(90, nrow(dat)))
  q = function(p) vapply(ci[keep, ], stats::quantile, numeric(1), probs = p)
  target = rbind(typical = q(0.5), warm = q(0.75), q(0.5), q(0.5))
  target[3, "maxDT"] = max(ci$maxDT, na.rm = TRUE) + 3
  target[4, "Rtotal"] = 3 * max(ci$Rtotal, na.rm = TRUE)
  list(climate_indices = data.frame(window = window, ci),
       split_variables = data.frame(variable = split_variables(tree)),
       worth_by_node = data.frame(item = rownames(worth), worth, row.names = NULL),
       window_sensitivity = window_sensitivity(R, windows, sim$temp, sim$rain, planting),
       extrapolation = extrapolation_check(ci[keep, ], as.data.frame(target)))
}

write_reference = function(x, name) {
  num = vapply(x, is.double, logical(1))
  x[num] = lapply(x[num], signif, digits = 12)
  utils::write.csv(x, file.path("tests/reference", paste0(name, ".csv")),
                   row.names = FALSE)
}

write_climate = function(sim) {
  dates = dimnames(sim$temp)[[2]]
  out = list(tmax = sim$temp[, , "tmax"], tmin = sim$temp[, , "tmin"], rain = sim$rain)
  for (n in names(out)) {
    x = as.data.frame(out[[n]])
    names(x) = dates
    utils::write.csv(x, gzfile(file.path("data", paste0("synthetic-", n, ".csv.gz"))),
                     row.names = FALSE)
  }
}

if (sys.nframe() == 0L) {
  sim = reference_inputs()
  utils::write.csv(sim$trial, "data/synthetic-trial.csv", row.names = FALSE)
  write_climate(sim)
  dir.create("tests/reference", showWarnings = FALSE)
  ref = reference_outputs(sim)
  for (n in names(ref)) write_reference(ref[[n]], gsub("_", "-", n))
  writeLines(c(paste("R", getRversion()),
               paste("PlackettLuce", utils::packageVersion("PlackettLuce")),
               paste("partykit", utils::packageVersion("partykit")),
               paste("climatrends", utils::packageVersion("climatrends"))),
             "tests/reference/versions.txt")
}
