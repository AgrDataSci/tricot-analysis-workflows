# Write the reference outputs that the Python translation is checked against
#   Rscript tests/make-reference.R
#
# The R workflow is the source of truth. This script writes the synthetic
# station and on-farm trials, the split halves and resamples R draws, and
# the outputs of the R functions, to files that tests/test_python_parity.py
# reads. Run it after any change to the R functions or the simulation, and
# commit the files it writes. The R test "the committed reference matches
# the R workflow" fails until you do.

source("script/helper/functions.R")
source("script/helper/simulate-data.R")

REF_DATA = list("synthetic-station.csv" = "station", "synthetic-farm.csv" = "farm")
REF_DRAWS = c("splits", "boot")
ref_nsplit = 20
ref_nboot = 200

reference_inputs = function() {
  sim = simulate_trials()
  R = gosset::rank_tricot(sim$farm, c("item_A", "item_B", "item_C"),
                          c("overall_pos", "overall_neg"), validate.rankings = TRUE)
  n = nrow(R)
  # the halves on_farm_reliability() draws, TRUE for the first half
  set.seed(1)
  splits = t(vapply(seq_len(ref_nsplit), function(s) sample(n) <= n / 2, logical(n)))
  # the resamples agreement() draws over the genotypes in common
  g = length(unique(sim$station$genotype))
  set.seed(1)
  boot = t(vapply(seq_len(ref_nboot), function(b) sample.int(g, g, replace = TRUE),
                  integer(g)))
  list(station = sim$station, farm = sim$farm, R = R,
       splits = splits * 1L, boot = boot)
}

reference_outputs = function(inp) {
  st = station_heritability(inp$station)
  wf = on_farm_worth(inp$R)
  ag = agreement(st$blup, wf, top = 5, nboot = ref_nboot)
  re = as.data.frame(lme4::ranef(st$model, condVar = TRUE))
  list(components = cbind(st$components, H2 = st$H2),
       ranef = data.frame(grpvar = re$grpvar, grp = as.character(re$grp),
                          condval = re$condval, condsd = re$condsd),
       worth = wf,
       reliability = on_farm_reliability(inp$R, nsplit = ref_nsplit),
       agreement = ag$summary,
       agreement_table = ag$table)
}

write_reference = function(x, name) {
  num = vapply(x, is.double, logical(1))
  x[num] = lapply(x[num], signif, digits = 12)
  utils::write.csv(x, file.path("tests/reference", paste0(name, ".csv")),
                   row.names = FALSE)
}

if (sys.nframe() == 0L) {
  inp = reference_inputs()
  utils::write.csv(inp$station, "data/synthetic-station.csv", row.names = FALSE)
  utils::write.csv(inp$farm, "data/synthetic-farm.csv", row.names = FALSE)
  dir.create("tests/reference", showWarnings = FALSE)
  for (n in REF_DRAWS) {
    utils::write.csv(inp[[n]], gzfile(file.path("tests/reference",
                                                paste0("draws-", n, ".csv.gz"))),
                     row.names = FALSE)
  }
  ref = reference_outputs(inp)
  for (n in names(ref)) write_reference(ref[[n]], gsub("_", "-", n))
  writeLines(c(paste("R", getRversion()),
               paste("PlackettLuce", utils::packageVersion("PlackettLuce")),
               paste("lme4", utils::packageVersion("lme4"))),
             "tests/reference/versions.txt")
}
