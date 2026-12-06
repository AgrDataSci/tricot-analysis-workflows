# Write the reference outputs that the Python translation is checked against
#   Rscript tests/make-reference.R
#
# The R workflow is the source of truth. This script writes the synthetic
# lab and consumer data, the normal draws covariate_sensitivity() takes, and
# the outputs of the R functions, to files that tests/test_python_parity.py
# reads. Run it after any change to the R functions or the simulation, and
# commit the files it writes. The R test "the committed reference matches
# the R workflow" fails until you do.

source("script/helper/functions.R")
source("script/helper/simulate-data.R")

REF_DATA = list("synthetic-lab.csv" = "lab", "synthetic-consumers.csv" = "consumers")
REF_DRAWS = c("noise")
ref_ndraw = 10
ref_traits_all = c("hardness", "cohesiveness", "springiness", "colour_l",
                   "soluble", "gumminess", "chewiness")
ref_traits = c("hardness", "cohesiveness", "springiness", "colour_l", "soluble")

reference_inputs = function() {
  sim = simulate_trait_study()
  R = gosset::rank_tricot(sim$consumers, c("option_a", "option_b", "option_c"),
                          c("best_taste", "worst_taste"), validate.rankings = TRUE)
  te = trait_estimates(sim$lab, ref_traits, region = "region")
  # rnorm(n, mean, sd) is mean + sd * a standard normal draw
  set.seed(1)
  noise = t(vapply(seq_len(ref_ndraw), function(b) stats::rnorm(nrow(te$estimates)),
                   numeric(nrow(te$estimates))))
  list(lab = sim$lab, consumers = sim$consumers, R = R, noise = noise)
}

reference_outputs = function(inp) {
  te_all = trait_estimates(inp$lab, ref_traits_all, region = "region")
  cc = suppressWarnings(collinearity_check(covariate_table(te_all, "blue")))
  te = trait_estimates(inp$lab, ref_traits, region = "region")
  cov = covariate_table(te, "blue")[c("genotype", ref_traits)]
  mod = fit_trait_model(inp$R, cov, ref_traits)
  mod_blup = fit_trait_model(inp$R, covariate_table(te, "blup")[c("genotype", ref_traits)],
                             ref_traits)
  list(estimates = te_all$estimates,
       repeatability = te_all$repeatability,
       vif = data.frame(trait = names(cc$vif), vif = unname(cc$vif)),
       pairs = cc$pairs,
       effects = trait_effects(mod),
       effects_blup = trait_effects(mod_blup),
       adequacy = trait_model_adequacy(inp$R, mod),
       sensitivity = covariate_sensitivity(inp$R, te, ref_traits, ndraw = ref_ndraw))
}

write_reference = function(x, name) {
  num = vapply(x, is.double, logical(1))
  x[num] = lapply(x[num], signif, digits = 12)
  utils::write.csv(x, file.path("tests/reference", paste0(name, ".csv")),
                   row.names = FALSE)
}

if (sys.nframe() == 0L) {
  inp = reference_inputs()
  utils::write.csv(inp$lab, "data/synthetic-lab.csv", row.names = FALSE)
  utils::write.csv(inp$consumers, "data/synthetic-consumers.csv", row.names = FALSE)
  dir.create("tests/reference", showWarnings = FALSE)
  utils::write.csv(inp$noise, gzfile("tests/reference/draws-noise.csv.gz"), row.names = FALSE)
  ref = reference_outputs(inp)
  for (n in names(ref)) write_reference(ref[[n]], gsub("_", "-", n))
  writeLines(c(paste("R", getRversion()),
               paste("PlackettLuce", utils::packageVersion("PlackettLuce")),
               paste("lme4", utils::packageVersion("lme4"))),
             "tests/reference/versions.txt")
}
