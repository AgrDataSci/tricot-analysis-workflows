# Write the reference outputs that the Python translation is checked against
#   Rscript tests/make-reference.R
#
# The R workflow is the source of truth. This script writes the synthetic
# trials, their daily climate rounded to two decimals so the files stay
# small, the random draws of the workflow, and the outputs of the R
# functions on those same rounded values, to files that
# tests/test_python_parity.py reads. Run it after any change to the R
# functions or the simulation, and commit the files it writes. The R test
# "the committed reference matches the R workflow" fails until you do.

library("PlackettLuce")
library("gosset")

source("script/helper/functions.R")
source("script/helper/simulate-data.R")

REF_DATA = list("synthetic-obs.csv" = "obs", "synthetic-meta.csv" = "meta",
                "synthetic-cycles.csv" = "cycles", "metrics.csv" = "metrics")
REF_DRAWS = c("picks", "stability")
ref_B = 10

# the positions resolve_ties() keeps, in the order it draws them, 1-based
tie_picks = function(M, seed = 123) {
  set.seed(seed)
  picks = integer(0)
  for (i in seq_len(nrow(M))) {
    r = M[i, ]
    present = r > 0
    for (v in unique(r[present][duplicated(r[present])])) {
      idx = which(r == v)
      k = sample(length(idx), 1)
      picks = c(picks, k)
      r[idx[-k]] = 0L
    }
  }
  picks
}

# the subsamples split_stability() draws, 1-based and sorted
stability_draws = function(n, B = ref_B, v = 0.8, seed = 123) {
  set.seed(seed)
  t(vapply(seq_len(B), function(b) sort(sample(n, floor(n * v))), integer(floor(n * v))))
}

synthesis = function(sim) {
  obs = sim$obs
  screen = screen_trials(sim$meta, obs, metrics = sim$metrics$metric, min_overlap = 2)
  included = screen$trial[screen$include]
  obs = obs[obs$trial %in% included, ]
  cycles = sim$cycles[sim$cycles$trial %in% included, ]
  mpt = choose_metric(obs, priority = c("dii", "yls", "ddt"))
  obs$metric = mpt$metric[match(obs$trial, mpt$trial)]
  obs$value = vapply(seq_len(nrow(obs)), function(i) obs[[obs$metric[i]]][i], numeric(1))
  obs$higher_is_better = sim$metrics$higher_is_better[match(obs$metric, sim$metrics$metric)]
  obs$unit = paste0(obs$trial, "_c", obs$cycle, "_b",
                    ifelse(is.na(obs$block), "mean", obs$block))
  M0 = rank_matrix(rank_within_units(obs[, c("unit", "genotype", "value")],
                                     obs$higher_is_better))
  ties = resolve_ties(M0, method = "keep_one")
  net = filter_network(ties$M, min_presence = 0.05)
  M = net$M
  cycles = evaluation_window(cycles)
  ci = climate_indices(sim$rain[cycles$trial_index, , drop = FALSE],
                       sim$temp[cycles$trial_index, , , drop = FALSE],
                       cycles$start, cycles$span)
  ci$key = paste0(cycles$trial, "_c", cycles$cycle)
  key = sub("_b.*$", "", rownames(M))
  cov = ci[match(key, ci$key), names(ci) != "key"]
  rownames(cov) = NULL
  sc = screen_covariates(cov, cor_cutoff = 0.9)
  list(screen = screen, mpt = mpt, M0 = M0, ties = ties, net = net, M = M,
       cycles = cycles, ci = ci, sc = sc)
}

reference_inputs = function() {
  sim = simulate_heterogeneous_trials()
  sim$rain = round(sim$rain, 2)
  sim$temp = round(sim$temp, 2)
  s = synthesis(sim)
  sim$picks = data.frame(pick = tie_picks(s$M0))
  sim$stability = stability_draws(nrow(s$M))
  sim
}

reference_outputs = function(sim) {
  s = synthesis(sim)
  tree = fit_synthesis_tree(s$M, s$sc$covariates, alpha = 0.05, bonferroni = TRUE,
                            minsize_prop = 0.35, npseudo = 2)
  st = split_stability(s$M, s$sc$covariates, B = ref_B, v = 0.8)
  list(screen = s$screen,
       metric_per_trial = s$mpt,
       ties = data.frame(dropped = s$ties$dropped),
       rank_matrix = data.frame(unit = rownames(s$M), s$M, check.names = FALSE),
       removed = s$net$removed,
       windows = data.frame(trial = s$cycles$trial, cycle = s$cycles$cycle,
                            start = as.character(s$cycles$start), span = s$cycles$span),
       indices = s$ci,
       covariates_kept = data.frame(variable = names(s$sc$covariates)),
       correlated = s$sc$correlated,
       tree = data.frame(split = paste(split_variables(tree), collapse = ";"),
                         cutpoint = first_cutpoint(tree)),
       worth = worth_by_node(tree, ref = "Reference"),
       reliability = node_reliability(tree, ref = "Reference"),
       evaluations = evaluations_by_node(tree, s$M),
       fit = goodness_of_fit(tree, s$M),
       stability = st$frequency,
       stability_cuts = st$cutpoints)
}

write_reference = function(x, name) {
  num = vapply(x, is.double, logical(1))
  x[num] = lapply(x[num], signif, digits = 12)
  utils::write.csv(x, file.path("tests/reference", paste0(name, ".csv")),
                   row.names = FALSE)
}

write_climate = function(sim) {
  dates = dimnames(sim$temp)[[2]]
  out = list(rain = sim$rain, tmax = sim$temp[, , 1], tmin = sim$temp[, , 2])
  for (n in names(out)) {
    x = as.data.frame(out[[n]])
    names(x) = dates
    utils::write.csv(x, gzfile(file.path("data", paste0("synthetic-", n, ".csv.gz"))),
                     row.names = FALSE)
  }
}

if (sys.nframe() == 0L) {
  sim = reference_inputs()
  utils::write.csv(sim$obs, "data/synthetic-obs.csv", row.names = FALSE)
  utils::write.csv(sim$meta, "data/synthetic-meta.csv", row.names = FALSE)
  utils::write.csv(sim$cycles, "data/synthetic-cycles.csv", row.names = FALSE)
  utils::write.csv(sim$metrics, "data/metrics.csv", row.names = FALSE)
  write_climate(sim)
  dir.create("tests/reference", showWarnings = FALSE)
  for (n in REF_DRAWS) {
    utils::write.csv(sim[[n]], gzfile(file.path("tests/reference",
                                                paste0("draws-", n, ".csv.gz"))),
                     row.names = FALSE)
  }
  ref = reference_outputs(sim)
  for (n in names(ref)) write_reference(ref[[n]], gsub("_", "-", n))
  writeLines(c(paste("R", getRversion()),
               paste("PlackettLuce", utils::packageVersion("PlackettLuce")),
               paste("gosset", utils::packageVersion("gosset")),
               paste("climatrends", utils::packageVersion("climatrends"))),
             "tests/reference/versions.txt")
}
