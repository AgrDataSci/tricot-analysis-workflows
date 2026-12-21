# Tests for the use case "Do the leading varieties change across environments?"

library("testthat")

scenario_data = function(scenario, n = 600) {
  d = simulate_tricot(n = n, scenario = scenario, seed = 11)
  P = attr(d, "participants")
  list(d = d, P = P,
       env = stats::setNames(P$environment, P$id),
       trial = stats::setNames(P$trial, P$id))
}

leaders_d = scenario_data("leaders")
others_d = scenario_data("others")
none_d = scenario_data("none")

test_that("rankings are built one row per participant and trait", {
  b = build_rankings(leaders_d$d)
  expect_equal(nrow(rank_matrix(b$rankings)), 3 * nrow(leaders_d$P))
  expect_equal(sort(unique(b$trait)), c("germination", "overall", "yield"))
  expect_true(all(rowSums(rank_matrix(b$rankings) > 0) == 3))
  o = build_rankings(leaders_d$d, "overall")
  expect_equal(o$id, sort(leaders_d$P$id))
})

test_that("the top set comes from the pooled model, best first", {
  b = build_rankings(leaders_d$d, "overall")
  cand = tested_everywhere(b$rankings, leaders_d$env[b$id])
  co = stats::coef(PlackettLuce::PlackettLuce(b$rankings), log = TRUE)[cand]
  expect_equal(top_set(b$rankings, cand, 3), names(sort(co, decreasing = TRUE))[1:3])
  expect_setequal(top_set(b$rankings, cand, 2), c("Variety 01", "Variety 02"))
  lead = leaders(b$rankings, leaders_d$env[b$id], cand)
  expect_equal(lead[1], top_set(b$rankings, cand, 1))
})

test_that("degrees of freedom are (k - 1) x (environments - 1)", {
  b = build_rankings(none_d$d, "overall")
  env = none_d$env[b$id]
  cand = tested_everywhere(b$rankings, env)
  for (k in 2:4) {
    expect_equal(top_set_deviance(b$rankings, env, top_set(b$rankings, cand, k))[["df"]],
                 (k - 1) * 2)
  }
  expect_equal(all_varieties_deviance(b$rankings, env)[["df"]], 10 * 2)
})

test_that("a set of one variety has no G x E", {
  b = build_rankings(none_d$d, "overall")
  x = top_set_test(b$rankings, b$id, none_d$env, top = "Variety 01", nperm = 0)
  expect_equal(x$df, 0)
  expect_equal(x$p_chisq, 1)
})

test_that("the top-set test finds a swap among the leaders", {
  b = build_rankings(leaders_d$d)
  ov = build_rankings(leaders_d$d, "overall")
  top = top_set(ov$rankings, tested_everywhere(ov$rankings, leaders_d$env[ov$id]), 2)
  x = top_set_test(b$rankings, b$id, leaders_d$env, top = top, nperm = 0)
  expect_lt(x$p_chisq, 0.001)
})

test_that("the top-set test ignores G x E among the other varieties", {
  b = build_rankings(others_d$d)
  ov = build_rankings(others_d$d, "overall")
  top = top_set(ov$rankings, tested_everywhere(ov$rankings, others_d$env[ov$id]), 2)
  expect_setequal(top, c("Variety 01", "Variety 02"))
  x = top_set_test(b$rankings, b$id, others_d$env, top = top, nperm = 0)
  a = all_varieties_test(b$rankings, b$id, others_d$env, nperm = 0)
  expect_gt(x$p_chisq, 0.05)
  expect_lt(a$p_chisq, 0.001)
})

test_that("with no G x E the tests are not significant", {
  b = build_rankings(none_d$d)
  ov = build_rankings(none_d$d, "overall")
  top = top_set(ov$rankings, tested_everywhere(ov$rankings, none_d$env[ov$id]), 2)
  expect_gt(top_set_test(b$rankings, b$id, none_d$env, top = top, nperm = 0)$p_chisq, 0.01)
  expect_gt(all_varieties_test(b$rankings, b$id, none_d$env, nperm = 0)$p_chisq, 0.01)
})

test_that("permutations within strata keep each participant in its stratum", {
  st = rep(c("a", "b", "c"), times = c(5, 7, 4))
  p = permutation_draws(length(st), st, nperm = 20, seed = 3)
  expect_equal(dim(p), c(20, length(st)))
  for (i in seq_len(nrow(p))) {
    expect_equal(st[p[i, ]], st)
    expect_setequal(p[i, ], seq_along(st))
  }
})

test_that("permutation P-values use the draws given and stay in (0, 1]", {
  b = build_rankings(leaders_d$d, "overall")
  top = c("Variety 01", "Variety 02")
  perms = permutation_draws(length(unique(b$id)), nperm = 9, seed = 5)
  x = top_set_test(b$rankings, b$id, leaders_d$env, top = top, perms = perms)
  y = top_set_test(b$rankings, b$id, leaders_d$env, top = top, perms = perms)
  expect_equal(x, y)
  expect_true(x$p_permutation > 0 && x$p_permutation <= 1)
  expect_equal(x$nperm, 9)
  # identity permutations give the observed deviance every time
  idp = matrix(seq_along(unique(b$id)), nrow = 4, ncol = length(unique(b$id)), byrow = TRUE)
  expect_equal(top_set_test(b$rankings, b$id, leaders_d$env, top = top, perms = idp)$p_permutation, 1)
})

test_that("the order of the leaders by environment shows the swap", {
  b = build_rankings(leaders_d$d, "overall")
  lbe = leaders_by_environment(b$rankings, leaders_d$env[b$id], c("Variety 01", "Variety 02"))
  w = lbe$worth
  expect_equal(w$log_worth[w$item == "Variety 01"], c(0, 0, 0))
  expect_lt(w$log_worth[w$environment == "E3" & w$item == "Variety 02"], Inf)
  expect_equal(w$rank[w$environment == "E3" & w$item == "Variety 02"], 1)
  p = lbe$pairs
  expect_true(all(p$p_a_over_b > 0 & p$p_a_over_b < 1))
  expect_gt(p$p_a_over_b[p$environment == "E1"], 0.5)
  expect_lt(p$p_a_over_b[p$environment == "E3"], 0.5)
})

test_that("a tree tested on the leaders splits on the covariate that sets the environment", {
  b = build_rankings(leaders_d$d)
  cov = leaders_d$P[match(unique(b$id), leaders_d$P$id), c("rainfall", "farm_size")]
  s = top_set_tree(b$rankings, b$id, cov, top = c("Variety 01", "Variety 02"), ref = "Check")$summary
  expect_equal(s$first_split, "rainfall")
  bo = build_rankings(others_d$d)
  covo = others_d$P[match(unique(bo$id), others_d$P$id), c("rainfall", "farm_size")]
  so = top_set_tree(bo$rankings, bo$id, covo, top = c("Variety 01", "Variety 02"), ref = "Check")$summary
  expect_equal(so$first_split, "none")
})

test_that("power simulation keeps the design and summarises by test", {
  b = build_rankings(leaders_d$d, "overall")
  env = leaders_d$env[b$id]
  co = stats::coef(PlackettLuce::PlackettLuce(b$rankings), log = TRUE)
  set.seed(9)
  s = simulate_rankings(b$rankings, env, co - mean(co),
                        stats::setNames(rep(0, length(co)), names(co)))
  expect_equal(rank_matrix(s) > 0, rank_matrix(b$rankings) > 0)
  ps = power_top_set(b$rankings, env, k_true = 2, tau = 0.5, sizes = c(2, 3), nsim = 3, seed = 4)
  expect_equal(nrow(ps), 3)
  expect_named(power_summary(ps), c("k_true", "tau", "n_simulations", "power_first_2",
                                    "power_first_3", "power_all_varieties"))
})

test_that("the committed reference matches the R workflow", {
  # The Python translation is checked against these files. When the R
  # functions or the simulation change, run Rscript tests/make-reference.R
  # and commit the result.
  ref_dir = file.path(usecase_root, "tests/reference")
  r = reference_outputs()
  read = function(f) utils::read.csv(file.path(ref_dir, f), stringsAsFactors = FALSE,
                                     check.names = FALSE)
  plain = function(x) {
    x = data.frame(as.list(as.data.frame(x)), check.names = FALSE, stringsAsFactors = FALSE)
    rownames(x) = NULL
    x
  }
  ex = example_data()
  expect_equal(utils::read.csv(file.path(usecase_root, "data/example-rankings.csv")),
               plain(ex$rankings), ignore_attr = TRUE)
  expect_equal(utils::read.csv(file.path(usecase_root, "data/example-participants.csv")),
               plain(ex$participants), ignore_attr = TRUE)
  expect_equal(read("data-rankings.csv.gz"), plain(r$dat), ignore_attr = TRUE)
  expect_equal(read("data-participants.csv"), plain(r$participants), ignore_attr = TRUE)
  expect_equal(read("sets.csv"), r$sets)
  for (n in c("tests", "worth", "pairs", "trees", "power", "power_summary")) {
    f = c(tests = "tests.csv", worth = "leaders-worth.csv", pairs = "leaders-pairs.csv",
          trees = "trees.csv", power = "power.csv", power_summary = "power-summary.csv")[[n]]
    got = read(f)
    exp = plain(r[[n]])
    for (j in names(exp)) if (is.character(exp[[j]])) got[[j]] = ifelse(is.na(got[[j]]), "", as.character(got[[j]]))
    for (j in names(exp)) if (is.character(exp[[j]])) exp[[j]] = ifelse(is.na(exp[[j]]), "", exp[[j]])
    expect_equal(got, exp, tolerance = 1e-6, ignore_attr = TRUE, label = f)
  }
  expect_equal(unname(as.matrix(read("draws-perm-free.csv.gz"))), unname(r$perm_free))
  expect_equal(unname(as.matrix(read("draws-perm-strat.csv.gz"))), unname(r$perm_strat))
  expect_equal(read("draws-simulated.csv.gz"), plain(r$sims), tolerance = 1e-12,
               ignore_attr = TRUE)
})
