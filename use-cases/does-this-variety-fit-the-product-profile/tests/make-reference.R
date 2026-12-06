# Write the reference outputs that the Python translation is checked against
#   Rscript tests/make-reference.R
#
# The R workflow is the source of truth. This script writes the synthetic
# trial and the outputs of the R functions, on the synthetic trial and on
# the groundnut data of Tanzania already in data/, to files that
# tests/test_python_parity.py reads. Run it after any change to the R
# functions or the simulation, and commit the files it writes. The R test
# "the committed reference matches the R workflow" fails until you do.

library("PlackettLuce")
library("gosset")

source("script/helper/functions.R")
source("script/helper/simulate-data.R")

REF_DATA = list("synthetic-rankings.csv" = "rankings",
                "synthetic-tpp.csv" = "tpp",
                "synthetic-trait-map.csv" = "tmap")

ref_gn_traits = c("grain_color", "marketability", "grain_size", "yield_rank",
                  "haulm_yield", "pod_yield_rank", "oil_content", "maturity",
                  "drought_tolerance", "harvest_labour", "shelling", "vigor",
                  "disease_resistance", "germination", "flowering")

reference_inputs = function() simulate_profile_trial()

reference_outputs = function(sim) {
  dat = sim$rankings
  traits = unique(sim$tmap$tricot_trait)
  kt = trait_kendall(dat, traits)
  rel = do.call(rbind, lapply(c(traits, "overall_performance"), function(tr) {
    cbind(trait = tr, trait_reliability(trait_matrix(dat, tr), ref = sim$check))
  }))
  w = profile_weights(sim$tpp, sim$tmap, kt)

  # groundnut in Tanzania, open data
  gn = utils::read.csv("data/groundnut-tza-rankings.csv", stringsAsFactors = FALSE)
  gtpp = utils::read.csv("data/tpp-groundnut-eaf.csv", stringsAsFactors = FALSE)
  gmap = utils::read.csv("data/tpp-trait-map.csv", stringsAsFactors = FALSE)
  gkt = trait_kendall(gn, ref_gn_traits)
  grel = do.call(rbind, lapply(unique(gmap$tricot_trait), function(tr) {
    cbind(trait = tr, trait_reliability(trait_matrix(gn, tr), ref = "Mnanje 2009"))
  }))
  gw = profile_weights(gtpp, gmap, gkt)

  mo = trait_matrix(gn, "overall_performance")
  reg = utils::read.csv("data/site-regions.csv", stringsAsFactors = FALSE)
  zone = stats::setNames(reg$zone, reg$site_id)
  season = tapply(gn$season, gn$site_id, `[`, 1)
  ids = rownames(mo)[zone[rownames(mo)] %in% c("Central", "Southern highlands", "Southern",
                                                "Western", "Lake", "Eastern")]
  G = PlackettLuce::group(as_rankings(mo[ids, ]), index = seq_along(ids))
  cov = data.frame(G = G, season = factor(season[ids]), zone = factor(zone[ids]))
  tree = do.call(PlackettLuce::pltree,
                 list(G ~ season + zone, data = cov, npseudo = 0.5, alpha = 0.05,
                      bonferroni = TRUE, minsize = ceiling(0.1 * length(ids))))

  list(kendall = kt, reliability = rel, weights = w,
       gate = profile_gate(rel[rel$trait != "overall_performance", ], w),
       gn_kendall = gkt, gn_reliability = grel, gn_weights = gw,
       gn_gate = profile_gate(grel, gw),
       gn_tree = data.frame(n_sites = length(ids),
                            terminal_nodes = length(partykit::nodeids(tree, terminal = TRUE))))
}

write_reference = function(x, name) {
  num = vapply(x, is.double, logical(1))
  x[num] = lapply(x[num], signif, digits = 12)
  utils::write.csv(x, file.path("tests/reference", paste0(name, ".csv")),
                   row.names = FALSE)
}

if (sys.nframe() == 0L) {
  sim = reference_inputs()
  utils::write.csv(sim$rankings, "data/synthetic-rankings.csv", row.names = FALSE)
  utils::write.csv(sim$tpp, "data/synthetic-tpp.csv", row.names = FALSE)
  utils::write.csv(sim$tmap, "data/synthetic-trait-map.csv", row.names = FALSE)
  dir.create("tests/reference", showWarnings = FALSE)
  ref = reference_outputs(sim)
  for (n in names(ref)) write_reference(ref[[n]], gsub("_", "-", n))
  writeLines(c(paste("R", getRversion()),
               paste("PlackettLuce", utils::packageVersion("PlackettLuce")),
               paste("gosset", utils::packageVersion("gosset"))),
             "tests/reference/versions.txt")
}
