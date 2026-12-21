# Do the leading varieties change across environments?
# Status: tested-on-synthetic-data
# Decision record: decisions/gxe-among-leaders.md
#
# Scientific intent
#   Ask whether the varieties a programme would recommend change places
#   between environments (seasons, sites, climate clusters), rather than
#   whether any variety does. The test keeps every ranking and lets all
#   other varieties differ freely between environments, so it reacts only
#   to changes of order within the top set.
# Assumptions
#   Environments are set before looking at the rankings. The top set comes
#   from the pooled model, or is re-chosen from each environment inside the
#   permutations. Participants are independent of each other.
# Alternatives
#   A test over all varieties, run here beside it. A Bayesian hierarchical
#   model that estimates the size of G x E as a standard deviation. A tree
#   whose splits are tested on the top set only, also run here.
# Limits
#   A test on two or three varieties has little power. The simulation at
#   the end measures it on the design of the data. A result that is not
#   significant does not show that the leaders keep their order. Rankings
#   do not show adoption, and environments that overlap with trials can
#   carry trial effects.

library("PlackettLuce")

source("script/helper/functions.R")
source("script/helper/simulate-data.R")

dir.create("output", showWarnings = FALSE)

# 1. Read data ------------------------------------------------------------
# Synthetic data in which Variety 01 and Variety 02 swap places in E3. To
# use your own data, read a long table with columns id, trial,
# environment, trait, item and rank, and a table of participants with id,
# trial, environment and the covariates for the tree.
dat = simulate_tricot(scenario = "leaders")
participants = attr(dat, "participants")

env_by_id = stats::setNames(participants$environment, participants$id)
trial_by_id = stats::setNames(participants$trial, participants$id)

traits = sort(unique(dat$trait))
nperm = 99

# 2. Check design and metadata --------------------------------------------
# Environments must hold enough participants, and the leaders must be
# tested in every environment. A trial that sits in one environment only
# cannot be separated from it.
design = as.data.frame.matrix(table(participants$trial, participants$environment))
design = cbind(trial = rownames(design), design)
utils::write.csv(design, "output/design-trial-by-environment.csv", row.names = FALSE)

ov = build_rankings(dat, "overall")
cand = tested_everywhere(ov$rankings, env_by_id[ov$id])
cat("Varieties ranked in every environment:", paste(cand, collapse = ", "), "\n")

# 3. Top sets --------------------------------------------------------------
# Fixed from the pooled model of the overall ranking before any test.
top2 = top_set(ov$rankings, cand, 2)
top3 = top_set(ov$rankings, cand, 3)

# 4. Tests by trait --------------------------------------------------------
# One ranking per participant, so the chi-squared P-value holds for a
# fixed top set. Holm's adjustment runs across traits for each test. The
# rule "leaders" re-chooses its set, so only its permutation P-value holds.
by_trait = do.call("rbind", lapply(traits, function(tr) {
  b = build_rankings(dat, tr)
  out = rbind(top_set_test(b$rankings, b$id, env_by_id, top = top2, nperm = 0),
              top_set_test(b$rankings, b$id, env_by_id, top = top3, nperm = 0),
              top_set_test(b$rankings, b$id, env_by_id, top = NULL, nperm = nperm),
              all_varieties_test(b$rankings, b$id, env_by_id, nperm = 0))
  cbind(trait = tr, out)
}))
by_trait$p_holm = stats::ave(by_trait$p_chisq, by_trait$rule,
                             FUN = function(p) stats::p.adjust(p, "holm"))
by_trait$p_holm[by_trait$rule == "leaders of each environment"] = NA
utils::write.csv(by_trait, "output/tests-by-trait.csv", row.names = FALSE)

# 5. Tests on all traits together ----------------------------------------
# Several rankings per participant, so only permutations among
# participants are valid. Within trials, they also hold trial effects
# fixed.
all_tr = build_rankings(dat)
pooled = rbind(
  cbind(permutation = "free",
        top_set_test(all_tr$rankings, all_tr$id, env_by_id, top = top2, nperm = nperm)),
  cbind(permutation = "within trial",
        top_set_test(all_tr$rankings, all_tr$id, env_by_id, top = top2,
                     strata_by_id = trial_by_id, nperm = nperm)),
  cbind(permutation = "within trial",
        all_varieties_test(all_tr$rankings, all_tr$id, env_by_id,
                           strata_by_id = trial_by_id, nperm = nperm)))
pooled$p_chisq = NA
utils::write.csv(pooled, "output/tests-all-traits.csv", row.names = FALSE)

# 6. Order of the leaders by environment ----------------------------------
lbe = leaders_by_environment(ov$rankings, env_by_id[ov$id], top3)
utils::write.csv(lbe$worth, "output/leaders-by-environment.csv", row.names = FALSE)
utils::write.csv(lbe$pairs, "output/leaders-pairwise.csv", row.names = FALSE)

# 7. Trees ------------------------------------------------------------------
# The same covariates, with instability tests on the top set or on all
# varieties. The reference is the check, outside the top set.
cov = participants[match(unique(all_tr$id), participants$id), c("rainfall", "farm_size")]
trees = rbind(top_set_tree(all_tr$rankings, all_tr$id, cov, top = top2, ref = "Check")$summary,
              top_set_tree(all_tr$rankings, all_tr$id, cov, ref = "Check")$summary)
utils::write.csv(trees, "output/trees.csv", row.names = FALSE)

# 8. Power on the design of the data ---------------------------------------
# G x E of standard deviation tau given only to the first k_true varieties.
# Size is the share of P < 0.05 with k_true = 0.
set.seed(2026)
power = do.call("rbind", lapply(c(0, 2, 5), function(k) {
  power_summary(power_top_set(ov$rankings, env_by_id[ov$id], k_true = k, tau = 0.5,
                              nsim = 40, seed = 2026 + k))
}))
utils::write.csv(power, "output/power.csv", row.names = FALSE)

print(by_trait[, c("trait", "rule", "top_set", "deviance", "df", "p_chisq", "p_holm",
                   "p_permutation")])
print(pooled[, c("permutation", "rule", "deviance", "df", "p_permutation")])
print(lbe$worth)
print(trees)
print(power)
