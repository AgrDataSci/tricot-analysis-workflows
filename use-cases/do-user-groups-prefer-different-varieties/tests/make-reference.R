# Write the reference outputs that the Python translation is checked against
#   Rscript tests/make-reference.R
#
# The R workflow is the source of truth. This script writes the synthetic
# data, the resamples and permutations R draws, and the outputs of the R
# functions to files that tests/test_python_parity.py reads. The Python
# functions take the same draws, so permutation p-values and cluster
# stability agree exactly. Run it after any change to the R functions or the
# simulation, and commit the files it writes. The R test "the committed
# reference matches the R workflow" fails until you do.
#
# cluster_varsel() (VarSelLCM) has no Python port. Its labels are written
# here so the Python translation can run the steps that follow it.

source("script/helper/functions.R")
source("script/helper/simulate-data.R")

ref_items = c("item_A", "item_B", "item_C")
ref_input = c("overall_pos", "overall_neg")
ref_nperm = 20
ref_nboot = 5
ref_k = 2:3

ref_covariates = function(d) {
  X = d[c("farm_size", "share_sold", "market_distance", "household_head")]
  X$farm_size = log(X$farm_size)
  X$market_distance = log(X$market_distance)
  X
}

# permutations drawn by preference_heterogeneity(), 1-based
perm_draws = function(n, nperm = ref_nperm, seed = 1) {
  set.seed(seed)
  t(vapply(seq_len(nperm), function(b) sample.int(n), integer(n)))
}

# permutations within strata drawn by stratified_heterogeneity(), 1-based
strat_draws = function(stratum, nperm = ref_nperm, seed = 1) {
  set.seed(seed)
  idx = split(seq_along(stratum), stratum)
  t(vapply(seq_len(nperm), function(b) {
    p = seq_along(stratum)
    for (i in idx) p[i] = i[sample.int(length(i))]
    p
  }, integer(length(stratum))))
}

# resamples drawn by cluster_search(), one block of nboot per k, 1-based
search_draws = function(n, k = ref_k, nboot = ref_nboot, seed = 1) {
  set.seed(seed)
  do.call("rbind", lapply(k, function(kk) {
    d = t(vapply(seq_len(nboot), function(b) sample.int(n, n, replace = TRUE),
                 integer(n)))
    cbind(k = kk, d)
  }))
}

# data files and draws the R test checks against the committed reference
REF_DATA = list("synthetic-tricot.csv" = "dat", "synthetic-known-groups.csv" = "dat_a")
REF_DRAWS = c("perm_a", "strat_a", "perm_b", "search")

reference_inputs = function() {
  dat_a = simulate_known_groups(gender_effect = FALSE)
  dat = simulate_tricot()
  rk_a = build_rankings(dat_a, ref_items, ref_input)
  rk = build_rankings(dat, ref_items, ref_input)
  vs = cluster_varsel(ref_covariates(dat[rk$valid, ]), k = ref_k)
  da = dat_a[rk_a$valid, ]
  keep = da$site %in% da$site   # every stratum qualifies in this simulation
  list(dat_a = dat_a, dat = dat, rk_a = rk_a, rk = rk, vs = vs,
       perm_a = perm_draws(sum(rk_a$valid)),
       strat_a = strat_draws(as.character(da$site[keep])),
       perm_b = perm_draws(sum(rk$valid)),
       search = search_draws(sum(rk$valid)))
}

reference_outputs = function(inp) {
  da = inp$dat_a[inp$rk_a$valid, ]
  R_a = inp$rk_a$rankings
  d = inp$dat[inp$rk$valid, ]
  R = inp$rk$rankings
  X = ref_covariates(d)
  group = inp$vs$labels

  conf = suppressWarnings(confounding_check(da$gender, da$site))
  naive = preference_heterogeneity(R_a, da$gender, nperm = ref_nperm)
  strat = stratified_heterogeneity(R_a, da$gender, da$site, nperm = ref_nperm)
  cs = cluster_search(X, k = ref_k, nboot = ref_nboot)
  sc = famd_scores(X)
  gower = cs$labels[["2"]]
  pam2 = function(x) cluster::pam(cluster::daisy(x, metric = "gower"), k = 2,
                                  diss = TRUE, cluster.only = TRUE)
  infl = suppressWarnings(variable_influence(X, gower, pam2))

  list(eligibility = group_eligibility(da$gender, min_n = 20),
       confounding = data.frame(as.data.frame(conf$counts), cramers_v = conf$cramers_v),
       heterogeneity_a = rbind(cbind(test = "pooled_over_sites",
                                     naive[c("deviance", "df", "p_chisq", "p_permutation")]),
                               cbind(test = "within_sites",
                                     strat[c("deviance", "df", "p_chisq", "p_permutation")])),
       worth_with_intervals = worth_with_intervals(R_a, da$gender, ref = "Check"),
       agreement = agreement_between_groups(R_a, da$gender),
       balanced = balanced_ranking(R_a, da$gender),
       varsel_labels = data.frame(row = seq_along(group), label = group),
       varsel_criteria = inp$vs$criteria,
       search_criteria = cs$criteria,
       search_labels = data.frame(k2 = cs$labels[["2"]], k3 = cs$labels[["3"]]),
       famd = data.frame(sc, check.names = FALSE),
       famd_eigenvalues = data.frame(eigenvalue = attr(sc, "eigenvalues")),
       influence = infl,
       heterogeneity_b = preference_heterogeneity(R, group, nperm = ref_nperm),
       pairwise = pairwise_heterogeneity(R, group),
       worth_by_group = worth_by_group(R, group, ref = "Check"),
       profile = cluster_profile(d[c("farm_size", "share_sold", "market_distance",
                                     "household_head")], group))
}

write_reference = function(x, name) {
  num = vapply(x, is.double, logical(1))
  x[num] = lapply(x[num], signif, digits = 12)
  utils::write.csv(x, file.path("tests/reference", paste0(name, ".csv")),
                   row.names = FALSE)
}

if (sys.nframe() == 0L) {
  inp = reference_inputs()
  utils::write.csv(inp$dat, "data/synthetic-tricot.csv", row.names = FALSE)
  utils::write.csv(inp$dat_a, "data/synthetic-known-groups.csv", row.names = FALSE)
  dir.create("tests/reference", showWarnings = FALSE)
  for (n in REF_DRAWS) {
    utils::write.csv(inp[[n]], gzfile(file.path("tests/reference",
                                                paste0("draws-", gsub("_", "-", n), ".csv.gz"))),
                     row.names = FALSE)
  }
  ref = reference_outputs(inp)
  for (n in names(ref)) write_reference(ref[[n]], gsub("_", "-", n))
  writeLines(c(paste("R", getRversion()),
               paste("PlackettLuce", utils::packageVersion("PlackettLuce")),
               paste("gosset", utils::packageVersion("gosset")),
               paste("cluster", utils::packageVersion("cluster")),
               paste("FactoMineR", utils::packageVersion("FactoMineR")),
               paste("VarSelLCM", utils::packageVersion("VarSelLCM"))),
             "tests/reference/versions.txt")
}
