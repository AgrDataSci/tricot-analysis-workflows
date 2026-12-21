# Write the reference outputs that the Python translation is checked against
#   Rscript tests/make-reference.R
#
# The R workflow is the source of truth. This script writes the synthetic
# data, the permutations and simulated rankings R draws, and the outputs of
# the R functions to files that tests/test_python_parity.py reads. The
# Python functions take the same draws, so permutation p-values and power
# agree exactly. Run it after any change to the R functions or the
# simulation, and commit the files it writes. The R test "the committed
# reference matches the R workflow" fails until you do.

source("script/helper/functions.R")
source("script/helper/simulate-data.R")

ref_n = 300
ref_nperm = 9
ref_nsim = 3

ref_signif = function(x) {
  for (j in names(x)) if (is.numeric(x[[j]])) x[[j]] = signif(x[[j]], 12)
  x
}

reference_outputs = function() {

  dat = simulate_tricot(n = ref_n, scenario = "leaders", seed = 7)
  P = attr(dat, "participants")
  env_by_id = stats::setNames(P$environment, P$id)
  trial_by_id = stats::setNames(P$trial, P$id)

  ov = build_rankings(dat, "overall")
  all_tr = build_rankings(dat)
  env_ov = env_by_id[ov$id]

  cand = tested_everywhere(ov$rankings, env_ov)
  top2 = top_set(ov$rankings, cand, 2)
  top3 = top_set(ov$rankings, cand, 3)
  lead = leaders(ov$rankings, env_ov, cand)

  participants_ov = unique(ov$id)
  participants_all = unique(all_tr$id)
  perm_free = permutation_draws(length(participants_ov), nperm = ref_nperm, seed = 1)
  perm_strat = permutation_draws(length(participants_all), trial_by_id[participants_all],
                                 nperm = ref_nperm, seed = 2)

  tests = rbind(
    cbind(case = "overall first 2", top_set_test(ov$rankings, ov$id, env_by_id, top = top2,
                                                 perms = perm_free)),
    cbind(case = "overall first 3", top_set_test(ov$rankings, ov$id, env_by_id, top = top3,
                                                 perms = perm_free)),
    cbind(case = "overall leaders", top_set_test(ov$rankings, ov$id, env_by_id, top = NULL,
                                                 perms = perm_free)),
    cbind(case = "overall all", all_varieties_test(ov$rankings, ov$id, env_by_id,
                                                   perms = perm_free)),
    cbind(case = "all traits first 2", top_set_test(all_tr$rankings, all_tr$id, env_by_id,
                                                    top = top2, perms = perm_strat)),
    # trials as environments carry no G x E, so the permutation P-value is
    # not at its floor and the count of permutations is checked too
    cbind(case = "overall leaders, trials", top_set_test(ov$rankings, ov$id, trial_by_id,
                                                         top = NULL, perms = perm_free)),
    cbind(case = "overall all, trials", all_varieties_test(ov$rankings, ov$id, trial_by_id,
                                                           perms = perm_free)))

  lbe = leaders_by_environment(ov$rankings, env_ov, top3)

  cov = P[match(participants_all, P$id), c("rainfall", "farm_size")]
  trees = rbind(top_set_tree(all_tr$rankings, all_tr$id, cov, top = top2, ref = "Check")$summary,
                top_set_tree(all_tr$rankings, all_tr$id, cov, ref = "Check")$summary)

  # simulated rankings for the power functions, drawn as power_top_set() draws
  co = stats::coef(PlackettLuce::PlackettLuce(ov$rankings), log = TRUE)
  mu = co - mean(co)
  tau = stats::setNames(rep(0, length(mu)), names(mu))
  tau[top2] = 0.5
  set.seed(3)
  sims = lapply(seq_len(ref_nsim), function(s) simulate_rankings(ov$rankings, env_ov, mu, tau))
  sim_long = do.call("rbind", lapply(seq_along(sims), function(s) {
    data.frame(simulation = s, row = seq_len(nrow(sims[[s]])), rank_matrix(sims[[s]]),
               check.names = FALSE)
  }))
  power = power_top_set(ov$rankings, env_ov, k_true = 2, tau = 0.5, simulated = sims)

  list(dat = dat, participants = P,
       sets = data.frame(set = c(rep("candidates", length(cand)), rep("first 2", 2),
                                 rep("first 3", 3), rep("leaders", length(lead))),
                         item = c(cand, top2, top3, lead)),
       tests = ref_signif(tests),
       worth = ref_signif(lbe$worth), pairs = ref_signif(lbe$pairs),
       trees = ref_signif(trees),
       power = ref_signif(power), power_summary = ref_signif(power_summary(power)),
       perm_free = perm_free, perm_strat = perm_strat, sims = sim_long)

}

# the example data that script/python/01-analysis.py reads, since NumPy
# cannot reproduce R's random numbers
example_data = function() {
  dat = simulate_tricot()
  list(rankings = dat, participants = attr(dat, "participants"))
}

write_reference = function(dir = "tests/reference") {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  ex = example_data()
  utils::write.csv(ex$rankings, "data/example-rankings.csv", row.names = FALSE)
  utils::write.csv(ex$participants, "data/example-participants.csv", row.names = FALSE)
  r = reference_outputs()
  w = function(x, f) utils::write.csv(x, file.path(dir, f), row.names = FALSE)
  wz = function(x, f) {
    con = gzfile(file.path(dir, f), "w")
    utils::write.csv(x, con, row.names = FALSE)
    close(con)
  }
  wz(r$dat, "data-rankings.csv.gz")
  w(r$participants, "data-participants.csv")
  w(r$sets, "sets.csv")
  w(r$tests, "tests.csv")
  w(r$worth, "leaders-worth.csv")
  w(r$pairs, "leaders-pairs.csv")
  w(r$trees, "trees.csv")
  w(r$power, "power.csv")
  w(r$power_summary, "power-summary.csv")
  wz(r$perm_free, "draws-perm-free.csv.gz")
  wz(r$perm_strat, "draws-perm-strat.csv.gz")
  wz(r$sims, "draws-simulated.csv.gz")
  writeLines(c(R.version.string,
               paste("PlackettLuce", utils::packageVersion("PlackettLuce")),
               paste("partykit", utils::packageVersion("partykit"))),
             file.path(dir, "versions.txt"))
  invisible(r)
}

if (sys.nframe() == 0L) write_reference()
