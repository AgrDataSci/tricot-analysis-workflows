# Write the reference outputs that the Python translation is checked against
#   Rscript tests/make-reference.R
#
# The R workflow is the source of truth. This script writes the synthetic
# data, the bootstrap resamples R draws, and the outputs of the R functions
# to files that tests/test_python_parity.py reads. The Python functions take
# the same resamples, so intervals and the selection agree exactly. Run it
# after any change to the R functions or the simulation, and commit the
# files it writes. The R test "the committed reference matches the R
# workflow" fails until you do.

source("script/helper/functions.R")
source("script/helper/simulate-data.R")

ref_items = c("item_A", "item_B", "item_C")

ref_traits = list(overall = c("overall_pos", "overall_neg"),
                  yield = c("yield_pos", "yield_neg"),
                  taste = c("taste_pos", "taste_neg"),
                  colour = c("colour_pos", "colour_neg"),
                  drought = c("drought_pos", "drought_neg"))

ref_nboot = 50

# the resamples trait_association() draws with set.seed(seed), 1-based
reference_draws = function(n, nboot = ref_nboot, seed = 1) {
  set.seed(seed)
  d = vapply(seq_len(nboot), function(b) sample.int(n, n, replace = TRUE),
             integer(n))
  as.data.frame(t(d))
}

reference_outputs = function(dat) {
  tr = build_trait_rankings(dat, ref_items, ref_traits)
  rk = row_kendall_all(tr$rankings)
  tau = average_tau(rk)
  assoc = trait_association(rk, "overall", nboot = ref_nboot)
  sel = backward_selection(rk, "overall", nboot = ref_nboot)
  list(n_valid = data.frame(trait = names(tr$n_valid),
                            n_valid = as.integer(tr$n_valid),
                            n_rows = tr$n_rows),
       average_tau = data.frame(trait = rownames(tau), tau, row.names = NULL,
                                check.names = FALSE),
       partial = data.frame(trait = rownames(tau), tau_to_partial(tau),
                            row.names = NULL, check.names = FALSE),
       trait_association = assoc,
       backward_selection = sel$selected,
       removed = data.frame(step = seq_along(sel$removed),
                            trait = sel$removed))
}

write_reference = function(x, name) {
  num = vapply(x, is.double, logical(1))
  x[num] = lapply(x[num], signif, digits = 12)
  utils::write.csv(x, file.path("tests/reference", paste0(name, ".csv")),
                   row.names = FALSE)
}

if (sys.nframe() == 0L) {
  dat = simulate_tricot()
  utils::write.csv(dat, "data/synthetic-tricot.csv", row.names = FALSE)
  dir.create("tests/reference", showWarnings = FALSE)
  ref = reference_outputs(dat)
  for (n in names(ref)) write_reference(ref[[n]], gsub("_", "-", n))
  utils::write.csv(reference_draws(nrow(dat)),
                   gzfile("tests/reference/draws.csv.gz"), row.names = FALSE)
  writeLines(c(paste("R", getRversion()),
               paste("PlackettLuce", utils::packageVersion("PlackettLuce")),
               paste("gosset", utils::packageVersion("gosset"))),
             "tests/reference/versions.txt")
}
