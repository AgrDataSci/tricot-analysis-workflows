# Do the leading varieties change across environments? An example on okra
# Status: example on public data
# Decision record: decisions/gxe-among-leaders.md
#
# Scientific intent
#   Run the workflow on four farmer-managed okra tricot trials of the World
#   Vegetable Center in Benin and Mali (tricot-data, CC0 1.0,
#   https://doi.org/10.5281/zenodo.17112491). Farmers planted through the
#   year, so the question is whether the okra varieties that lead
#   establishment in one season still lead in the other.
# Data
#   data/okra-rankings.csv and data/okra-participants.csv, written by
#   script/helper/prepare-okra-data.R. Germination, plant survival and
#   vigour at the vegetative stage. Environments are country by season of
#   planting, a coarse choice explained in that script.
# Assumptions
#   As in script/01-analysis.R. The top set of each trait comes from the
#   pooled model of that trait, among the varieties ranked in all four
#   environments.
# Limits
#   Season, country and trial are partly confounded (see the design table
#   this script writes), so a change between environments can also be a
#   change between trials. The permutation within trials can only move
#   farmers between seasons inside the Benin trial that spans both.
#   Results describe these trials, not okra in general. No tree is fitted
#   because the environments are categories set from the planting date; see
#   how-does-climate-shape-performance for trees on climate covariates.

library("PlackettLuce")

source("script/helper/functions.R")

dir.create("output", showWarnings = FALSE)

# 1. Read data ------------------------------------------------------------
dat = read.csv("data/okra-rankings.csv")
participants = read.csv("data/okra-participants.csv")

env_by_id = stats::setNames(participants$environment, participants$id)
trial_by_id = stats::setNames(participants$trial, participants$id)

traits = c("germination", "plant_survival", "vigor")
nperm = 199

# 2. Design -----------------------------------------------------------------
design = as.data.frame.matrix(table(participants$trial, participants$environment))
design = cbind(trial = rownames(design), design)
utils::write.csv(design, "output/okra-design.csv", row.names = FALSE)

# 3. Tests by trait ---------------------------------------------------------
tops = list()
by_trait = do.call("rbind", lapply(traits, function(tr) {
  b = build_rankings(dat, tr)
  env = env_by_id[b$id]
  cand = tested_everywhere(b$rankings, env)
  t2 = top_set(b$rankings, cand, 2)
  t3 = top_set(b$rankings, cand, 3)
  tops[[tr]] <<- t3
  out = rbind(
    cbind(permutation = "free", top_set_test(b$rankings, b$id, env_by_id, top = t2, nperm = nperm)),
    cbind(permutation = "within trial", top_set_test(b$rankings, b$id, env_by_id, top = t2,
                                                     strata_by_id = trial_by_id, nperm = nperm)),
    cbind(permutation = "free", top_set_test(b$rankings, b$id, env_by_id, top = t3, nperm = nperm)),
    cbind(permutation = "free", top_set_test(b$rankings, b$id, env_by_id, top = NULL,
                                             candidates = cand, nperm = nperm)),
    cbind(permutation = "free", all_varieties_test(b$rankings, b$id, env_by_id, nperm = nperm)))
  cbind(trait = tr, out)
}))
# Holm across the three traits for each fixed top set, on the chi-squared
# P-value (one ranking per farmer)
fixed = by_trait$permutation == "free" & by_trait$rule != "leaders of each environment"
by_trait$p_holm = NA
by_trait$p_holm[fixed] = stats::ave(by_trait$p_chisq[fixed], by_trait$rule[fixed],
                                    FUN = function(p) stats::p.adjust(p, "holm"))
utils::write.csv(by_trait, "output/okra-tests-by-trait.csv", row.names = FALSE)

# 4. All three traits together ---------------------------------------------
all_tr = build_rankings(dat, traits)
cand = tested_everywhere(all_tr$rankings, env_by_id[all_tr$id])
t2_all = top_set(all_tr$rankings, cand, 2)
pooled = rbind(
  cbind(permutation = "free", top_set_test(all_tr$rankings, all_tr$id, env_by_id,
                                           top = t2_all, nperm = nperm)),
  cbind(permutation = "within trial", top_set_test(all_tr$rankings, all_tr$id, env_by_id,
                                                   top = t2_all, strata_by_id = trial_by_id,
                                                   nperm = nperm)),
  cbind(permutation = "free", all_varieties_test(all_tr$rankings, all_tr$id, env_by_id,
                                                 nperm = nperm)))
pooled$p_chisq = NA
utils::write.csv(pooled, "output/okra-tests-all-traits.csv", row.names = FALSE)

# 5. Order of the first three by environment --------------------------------
lbe = do.call("rbind", lapply(traits, function(tr) {
  b = build_rankings(dat, tr)
  cbind(trait = tr, leaders_by_environment(b$rankings, env_by_id[b$id], tops[[tr]])$worth)
}))
utils::write.csv(lbe, "output/okra-leaders-by-environment.csv", row.names = FALSE)

# 6. Power on the design of plant survival ----------------------------------
b = build_rankings(dat, "plant_survival")
env = env_by_id[b$id]
power = do.call("rbind", lapply(c(0.3, 0.5), function(tau) {
  do.call("rbind", lapply(c(0, 2, 5), function(k) {
    power_summary(power_top_set(b$rankings, env, k_true = k, tau = tau, nsim = 40,
                                seed = 2026 + k + 10 * tau))
  }))
}))
utils::write.csv(power, "output/okra-power.csv", row.names = FALSE)

print(design)
print(by_trait[, c("trait", "permutation", "rule", "top_set", "n_participants", "deviance",
                   "df", "p_chisq", "p_holm", "p_permutation")])
print(pooled[, c("permutation", "rule", "top_set", "deviance", "df", "p_permutation")])
print(lbe)
print(power)
