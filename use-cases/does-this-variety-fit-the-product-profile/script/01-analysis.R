# Does this variety fit the product profile?
# Status: draft. Runs on synthetic data in the continuous integration.
# Decision record: decisions/product-profile.md
#
# Scientific intent
#   Turn farmer rankings into a selection decision against a target product
#   profile (TPP) from GloMIP. The profile says which traits are essential
#   and which are nice to have. The rankings say, for each trait, how likely
#   farmers are to prefer an entry over the check. A gate removes entries
#   that farmers clearly rank below the check on an essential trait. An index
#   then ranks what is left, once with weights from the profile and once with
#   weights from what drives farmers' overall choice.
# Assumptions
#   Farmer-ranked traits map onto profile traits (data/tpp-trait-map.csv).
#   A ranking says better or worse than the check, not whether a threshold in
#   the profile (days to maturity, 100-seed weight) is met.
# Alternatives
#   Economic weights from the profile when they are filled in. A gate at
#   1.96 standard errors. Measured traits from station trials for the
#   thresholds, combined with the rankings.
# Limits
#   Rankings do not establish adoption or market share. The index is relative
#   to the check, so a weak check makes every entry look good.

library("PlackettLuce")
library("gosset")

source("script/helper/functions.R")
source("script/helper/simulate-data.R")

dir.create("output", showWarnings = FALSE)

# 1. Data ------------------------------------------------------------------
sim = simulate_profile_trial()
dat = sim$rankings
check = sim$check

# 2. Which traits drive overall preference ---------------------------------
traits = unique(sim$tmap$tricot_trait)
kt = trait_kendall(dat, traits)
print(kt)

# 3. Probability of being preferred over the check, trait by trait ---------
rel = do.call(rbind, lapply(c(traits, "overall_performance"), function(tr) {
  cbind(trait = tr, trait_reliability(trait_matrix(dat, tr), ref = check))
}))

# 4. Weights, gate and index -----------------------------------------------
w = profile_weights(sim$tpp, sim$tmap, kt)
print(w)
gate = profile_gate(rel[rel$trait != "overall_performance", ], w)
print(gate)

# 5. Outputs ---------------------------------------------------------------
write.csv(kt, "output/kendall-tau.csv", row.names = FALSE)
write.csv(rel, "output/reliability-traits.csv", row.names = FALSE)
write.csv(w, "output/weights.csv", row.names = FALSE)
write.csv(gate, "output/gate-and-index.csv", row.names = FALSE)

writeLines(capture.output(sessionInfo()), "output/session-info-01-analysis.txt")
