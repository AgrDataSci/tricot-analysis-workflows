# Write the reference outputs that the Python translation is checked against
#   Rscript tests/make-reference.R
#
# The R workflow is the source of truth. This script writes the synthetic
# concept test, the attribute table and the outputs of the R functions to
# files that tests/test_python_parity.py reads. Run it after any change to
# the R functions or the simulation, and commit the files it writes. The R
# test "the committed reference matches the R workflow" fails until you do.

source("script/helper/functions.R")
source("script/helper/simulate-data.R")

REF_DATA = list("synthetic-concept-test.csv" = "data",
                "concept-features.csv" = "features")

ref_form = ~ price + cooking + packaging + biofortified

ref_newdata = function() {
  data.frame(concept = c("New 1", "New 2"),
             price = c(1, 2),
             cooking = factor(c("short", "short"), levels = c("short", "long")),
             packaging = factor(c("branded", "sack"), levels = c("sack", "branded")),
             biofortified = factor(c("yes", "yes"), levels = c("no", "yes")))
}

reference_inputs = function() simulate_concept_test()

reference_outputs = function(sim) {
  rk = build_rankings(sim$data, c("item_A", "item_B", "item_C"),
                      c("overall_pos", "overall_neg"))
  R = rk$rankings
  group = sim$data$group[rk$valid]
  mod = fit_attribute_model(R, ref_form, sim$features)
  bg = attribute_effects_by_group(R, group, ref_form, sim$features)
  list(attribute_effects = attribute_effects(mod),
       adequacy = attribute_adequacy(R, mod),
       effects_by_group = bg$effects,
       group_test = bg$test,
       predicted = predict_concepts(mod, sim$features, ref_newdata(),
                                    reference = "Concept D"))
}

write_reference = function(x, name) {
  num = vapply(x, is.double, logical(1))
  x[num] = lapply(x[num], signif, digits = 12)
  utils::write.csv(x, file.path("tests/reference", paste0(name, ".csv")),
                   row.names = FALSE)
}

if (sys.nframe() == 0L) {
  sim = reference_inputs()
  utils::write.csv(sim$data, "data/synthetic-concept-test.csv", row.names = FALSE)
  utils::write.csv(sim$features, "data/concept-features.csv", row.names = FALSE)
  dir.create("tests/reference", showWarnings = FALSE)
  ref = reference_outputs(sim)
  for (n in names(ref)) write_reference(ref[[n]], gsub("_", "-", n))
  writeLines(c(paste("R", getRversion()),
               paste("PlackettLuce", utils::packageVersion("PlackettLuce")),
               paste("gosset", utils::packageVersion("gosset"))),
             "tests/reference/versions.txt")
}
