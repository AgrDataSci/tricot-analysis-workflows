# Functions for the use case "Do the leading varieties change across
# environments?"
#
# Status: tested-on-synthetic-data
# Decision record: decisions/gxe-among-leaders.md
#
# Scientific intent
#   A test of genotype by environment interaction (G x E) over all
#   varieties gives each variety the same weight. A change of rank among
#   varieties that nobody would recommend counts as much as a change among
#   the leaders, and a change between two leaders can be lost among many
#   varieties. For a recommendation the narrower question matters. Do the
#   varieties a programme would recommend change places between
#   environments? These functions ask it while keeping every ranking, so
#   the worth of every variety is still estimated from the full rankings.
#
# Approach
#   1. Fix a top set before testing. Either the first k varieties of one
#      Plackett-Luce model of all rankings, among the varieties tested in
#      every environment, or the leader of each environment with the
#      leader of the pooled model.
#   2. Compare two models by likelihood ratio. In the null model each
#      variety of the top set has one worth for all environments and every
#      other variety has one worth per environment. The alternative is one
#      model per environment. G x E among the other varieties is in both
#      models and does not enter the deviance, and neither does a shift of
#      the whole top set against the others.
#   3. Get the P-value by permuting environment labels among participants,
#      freely or within trials, comparing chi-squared P-values rather than
#      deviances, since the degrees of freedom can change between
#      permutations. A participant keeps all their rankings, so
#      pooled traits (several rankings per participant) are valid. With one
#      ranking per participant and a top set that does not depend on the
#      environments, the chi-squared P-value is valid too. The leaders rule
#      chooses its set again in every permutation, so the selection is part
#      of the test.
#   4. Show the order of the top set in each environment, with pairwise
#      preference probabilities.
#   5. Fit a Plackett-Luce tree whose instability tests use only the top
#      set (argument parm of partykit::mob_control), beside the usual tree.
#   6. Estimate power by simulation on the design of the data, with G x E
#      given only to the first two, three or five varieties.
#
# Assumptions
#   The environments (seasons, sites, clusters) are defined before looking
#   at the rankings. The top set of the pooled model stands for what a
#   programme would recommend. Participants are independent.
#
# Alternatives
#   A test over all varieties (all_varieties_test), a Bayesian hierarchical
#   model with the size of G x E as a standard deviation, a top-k
#   (best-only) model, which drops half of the information in a triplet.
#
# Limits
#   A test on few varieties has little power, often less than a test over
#   all varieties, even when the G x E lies only among the leaders, because
#   the leaders are close and the data misidentify them. Not detected is
#   not evidence of no change. Environments that overlap with trials can
#   carry trial effects (seed lot, field agent, year). Rankings say nothing
#   about adoption.

# Rankings ------------------------------------------------------------------

#' Rankings from long tricot data
#'
#' @param data a data frame with one row per participant, trait and item,
#'   with columns id, trait, item and rank (1 = best, 0 or NA = not
#'   ranked)
#' @param traits traits to keep, or NULL for all
#' @return a list with the rankings (one row per participant and trait,
#'   sorted by participant and trait, items sorted by name), the
#'   participant and the trait of each row
build_rankings = function(data, traits = NULL) {

  if (!is.null(traits)) data = data[data$trait %in% traits, ]
  data = data[!is.na(data$rank) & data$rank > 0, ]

  key = paste(data$id, data$trait, sep = "\r")
  keys = unique(key[order(data$id, data$trait, method = "radix")])
  items = sort(unique(as.character(data$item)), method = "radix")

  Rm = matrix(0, nrow = length(keys), ncol = length(items),
              dimnames = list(NULL, items))
  Rm[cbind(match(key, keys), match(data$item, items))] = data$rank

  # a ranking needs at least two items
  keep = rowSums(Rm > 0) >= 2
  parts = do.call("rbind", strsplit(keys, "\r", fixed = TRUE))

  list(rankings = PlackettLuce::as.rankings(Rm[keep, , drop = FALSE]),
       id = parts[keep, 1],
       trait = parts[keep, 2])

}

# numeric matrix of a rankings object
rank_matrix = function(R) {
  Rm = unclass(R)
  matrix(as.numeric(Rm), nrow = nrow(Rm), dimnames = dimnames(Rm))
}

# log-likelihood of one Plackett-Luce model on a rank matrix, using only
# the items ranked in it
pl_loglik = function(Rm) {
  it = colnames(Rm)[colSums(Rm > 0) > 0]
  PlackettLuce::PlackettLuce(PlackettLuce::as.rankings(Rm[, it, drop = FALSE]))$loglik
}

# Top sets ------------------------------------------------------------------

#' Varieties ranked in every environment
#'
#' @param R rankings
#' @param env environment of each ranking
#' @param min_rankings rankings a variety needs in an environment
#' @return names of the varieties, in column order
tested_everywhere = function(R, env, min_rankings = 1) {
  Rm = rank_matrix(R)
  n = rowsum((Rm > 0) * 1, as.character(env))
  colnames(Rm)[colSums(n >= min_rankings) == nrow(n)]
}

#' Top set from the pooled model
#'
#' The first k varieties of one Plackett-Luce model of all rankings, among
#' the candidates. It does not use the environments beyond the list of
#' candidates, so it can be fixed before testing.
#'
#' @param R rankings
#' @param candidates varieties that may enter the top set
#' @param k size of the top set
#' @return names, best first
top_set = function(R, candidates, k) {
  co = stats::coef(PlackettLuce::PlackettLuce(R), log = TRUE)
  co = co[candidates]
  names(co)[order(-co, method = "radix")][seq_len(min(k, length(co)))]
}

#' Leaders of each environment
#'
#' The best candidate of the pooled model, then the best candidate of each
#' environment, without repeats. This set depends on the environments.
#'
#' @param R rankings
#' @param env environment of each ranking
#' @param candidates varieties that may enter the set
#' @return names of the leaders
leaders = function(R, env, candidates) {
  Rm = rank_matrix(R)
  best = function(i) {
    x = Rm[i, , drop = FALSE]
    it = colnames(x)[colSums(x > 0) > 0]
    co = stats::coef(PlackettLuce::PlackettLuce(PlackettLuce::as.rankings(x[, it, drop = FALSE])),
                     log = TRUE)
    co = co[intersect(candidates, it)]
    names(co)[which.max(co)]
  }
  env = as.character(env)
  lead = vapply(sort(unique(env), method = "radix"), function(e) best(which(env == e)),
                character(1))
  unique(c(best(seq_len(nrow(Rm))), lead))
}

# Tests ---------------------------------------------------------------------

# rank matrix with one column per environment for the varieties in `split`
# and one column for every other variety
expand_varieties = function(Rm, env, split) {
  out = Rm[, setdiff(colnames(Rm), split), drop = FALSE]
  if (length(split) == 0) return(out[, colSums(out > 0) > 0, drop = FALSE])
  for (e in sort(unique(env), method = "radix")) {
    x = Rm[, split, drop = FALSE]
    x[env != e, ] = 0
    colnames(x) = paste(split, e, sep = " | ")
    out = cbind(out, x)
  }
  out[, colSums(out > 0) > 0, drop = FALSE]
}

#' Deviance of G x E within a top set
#'
#' @param R rankings
#' @param env environment of each ranking
#' @param top names of the top set
#' @return deviance and degrees of freedom. With every variety of the top
#'   set ranked in every environment, df = (k - 1) x (environments - 1)
top_set_deviance = function(R, env, top) {
  Rm = rank_matrix(R)
  env = as.character(env)
  ll1 = 0
  np1 = 0
  for (e in sort(unique(env), method = "radix")) {
    x = Rm[env == e, , drop = FALSE]
    ll1 = ll1 + pl_loglik(x)
    np1 = np1 + sum(colSums(x > 0) > 0) - 1
  }
  X0 = expand_varieties(Rm, env, setdiff(colnames(Rm), top))
  ll0 = pl_loglik(X0)
  c(deviance = 2 * (ll1 - ll0), df = np1 - (ncol(X0) - 1))
}

#' Deviance of G x E over all varieties
#'
#' One model for all environments against one model per environment.
#'
#' @param R rankings
#' @param env environment of each ranking
#' @return deviance and degrees of freedom
all_varieties_deviance = function(R, env) {
  top_set_deviance(R, env, colnames(rank_matrix(R)))
}

#' Permutations of participants, freely or within strata
#'
#' The draws top_set_test() uses, written out so another implementation
#' can reproduce the test exactly.
#'
#' @param n number of participants
#' @param strata stratum of each participant, or NULL
#' @param nperm number of permutations
#' @param seed random seed
#' @return a matrix, one permutation (1-based indices) per row
permutation_draws = function(n, strata = NULL, nperm = 199, seed = 1) {
  set.seed(seed)
  if (is.null(strata)) {
    return(t(vapply(seq_len(nperm), function(b) sample.int(n), integer(n))))
  }
  strata = as.character(strata)
  idx = lapply(sort(unique(strata), method = "radix"), function(s) which(strata == s))
  t(vapply(seq_len(nperm), function(b) {
    p = seq_len(n)
    for (i in idx) p[i] = i[sample.int(length(i))]
    p
  }, integer(n)))
}

#' Test of G x E within a top set
#'
#' @param R rankings
#' @param id participant of each ranking
#' @param env_by_id environment of each participant, named by participant
#' @param top a fixed top set, or NULL for the leaders of each environment
#' @param candidates varieties that may be leaders, by default those ranked
#'   in every environment
#' @param strata_by_id stratum (trial) of each participant, named by
#'   participant, or NULL to permute freely
#' @param nperm number of permutations, 0 for none
#' @param seed random seed
#' @param perms a matrix of permutations to use instead of drawing them
#' @return a one-row data frame. p_chisq is valid only with one ranking per
#'   participant and a fixed top set
top_set_test = function(R, id, env_by_id, top = NULL, candidates = NULL,
                        strata_by_id = NULL, nperm = 199, seed = 1, perms = NULL) {

  participants = unique(id)
  lab = as.character(env_by_id[participants])
  row = match(id, participants)
  if (is.null(candidates)) candidates = tested_everywhere(R, lab[row])

  stat = function(l) {
    tp = if (is.null(top)) leaders(R, l[row], candidates) else top
    top_set_deviance(R, l[row], tp)
  }

  obs = stat(lab)
  top_obs = if (is.null(top)) leaders(R, lab[row], candidates) else top

  if (is.null(perms) && nperm > 0) {
    st = if (is.null(strata_by_id)) NULL else strata_by_id[participants]
    perms = permutation_draws(length(participants), st, nperm, seed)
  }

  # The permutation compares chi-squared P-values on the log scale, not
  # deviances. The degrees of freedom can change between permutations: the
  # leaders rule can pick sets of different sizes, and a variety tested in
  # some environments only can reach more of them once labels are shuffled.
  # With fixed degrees of freedom the two orderings are the same.
  # A set of one variety has no degrees of freedom and no G x E, so P = 1
  neglogp = function(x) {
    if (x[["df"]] < 1) return(0)
    -stats::pchisq(x[["deviance"]], x[["df"]], lower.tail = FALSE, log.p = TRUE)
  }
  p_perm = NA_real_
  n_valid = 0
  if (!is.null(perms)) {
    st = apply(perms, 1, function(p) {
      x = try(neglogp(stat(lab[p])), silent = TRUE)
      if (inherits(x, "try-error")) NA_real_ else x
    })
    n_valid = sum(!is.na(st))
    p_perm = (sum(st >= neglogp(obs) - 1e-9, na.rm = TRUE) + 1) / (n_valid + 1)
  }

  data.frame(rule = if (is.null(top)) "leaders of each environment" else paste("first", length(top)),
             top_set = paste(top_obs, collapse = ", "),
             n_participants = length(participants),
             n_rankings = nrow(rank_matrix(R)),
             deviance = obs[["deviance"]],
             df = obs[["df"]],
             p_chisq = exp(-neglogp(obs)),
             p_permutation = p_perm,
             nperm = n_valid)

}

#' Test of G x E over all varieties, with the same permutations
#'
#' @inheritParams top_set_test
#' @return a one-row data frame
all_varieties_test = function(R, id, env_by_id, strata_by_id = NULL, nperm = 199,
                              seed = 1, perms = NULL) {
  out = top_set_test(R, id, env_by_id, top = colnames(rank_matrix(R)),
                     strata_by_id = strata_by_id, nperm = nperm, seed = seed, perms = perms)
  out$rule = "all varieties"
  out$top_set = ""
  out
}

# Description ---------------------------------------------------------------

#' Order of the top set in each environment
#'
#' One Plackett-Luce model per environment. Log-worth is relative to the
#' first variety of the top set, and the pairwise probability is the
#' probability that a participant prefers the first variety of a pair to
#' the second.
#'
#' @param R rankings
#' @param env environment of each ranking
#' @param top names of the top set
#' @return a list with the log-worth (one row per environment and variety)
#'   and the pairs
leaders_by_environment = function(R, env, top) {
  Rm = rank_matrix(R)
  env = as.character(env)
  worth = list()
  pairs = list()
  for (e in sort(unique(env), method = "radix")) {
    x = Rm[env == e, , drop = FALSE]
    it = colnames(x)[colSums(x > 0) > 0]
    co = stats::coef(PlackettLuce::PlackettLuce(PlackettLuce::as.rankings(x[, it, drop = FALSE])),
                     log = TRUE)
    tp = intersect(top, it)
    lw = co[tp] - co[tp[1]]
    worth[[e]] = data.frame(environment = e, n_rankings = nrow(x), item = tp,
                            log_worth = unname(lw),
                            rank = match(tp, names(lw)[order(-lw, method = "radix")]),
                            row.names = NULL)
    if (length(tp) > 1) {
      cb = utils::combn(tp, 2)
      pairs[[e]] = data.frame(environment = e, item_a = cb[1, ], item_b = cb[2, ],
                              p_a_over_b = 1 / (1 + exp(lw[cb[2, ]] - lw[cb[1, ]])))
    }
  }
  list(worth = do.call("rbind", c(worth, make.row.names = FALSE)), pairs = do.call("rbind", c(pairs, make.row.names = FALSE)))
}

#' Plackett-Luce tree with instability tests on a set of varieties
#'
#' @param R rankings
#' @param id participant of each ranking
#' @param covariates a data frame with one row per participant, in the
#'   order of unique(id)
#' @param top varieties whose parameters enter the instability tests, or
#'   NULL for all
#' @param ref reference variety of the model, outside the top set
#' @param alpha significance level of the splits
#' @param minsize minimum participants per node
#' @return a list with the tree and a one-row summary
top_set_tree = function(R, id, covariates, top = NULL, ref = NULL, alpha = 0.05,
                        minsize = 50) {
  participants = unique(id)
  G = PlackettLuce::group(R, index = match(id, participants))
  d = cbind(G = G, covariates)
  f = stats::as.formula(paste("G ~", paste(names(covariates), collapse = " + ")))
  args = list(formula = f, data = d, alpha = alpha, minsize = minsize)
  if (!is.null(top)) args$parm = top
  if (!is.null(ref)) args$ref = ref
  tree = do.call(PlackettLuce::pltree, args)
  st = partykit::sctest.modelparty(tree, node = 1)
  j = which.min(st["p.value", ])
  inner = setdiff(partykit::nodeids(tree), partykit::nodeids(tree, terminal = TRUE))
  split = if (length(inner) == 0) "none" else {
    names(covariates)[partykit::split_node(partykit::node_party(tree))$varid - 1]
  }
  list(tree = tree,
       summary = data.frame(tests_on = if (is.null(top)) "all varieties" else paste(top, collapse = ", "),
                            n_participants = length(participants),
                            terminal_nodes = length(partykit::nodeids(tree, terminal = TRUE)),
                            first_split = split,
                            lowest_p_variable = colnames(st)[j],
                            lowest_p = unname(st["p.value", j])))
}

# Power ---------------------------------------------------------------------

#' Rankings simulated with G x E on the design of observed rankings
#'
#' Keeps the varieties each participant ranked and their environment, and
#' draws new rankings from Plackett-Luce with log-worth mu plus a deviation
#' per environment. Gumbel noise added to the log-worth gives
#' Plackett-Luce rankings.
#'
#' @param R observed rankings, one per participant
#' @param env environment of each ranking
#' @param mu log-worth of each variety, named
#' @param tau standard deviation of the deviations of each variety, named
#'   (0 for no G x E)
#' @return rankings with the same items in each row
simulate_rankings = function(R, env, mu, tau) {
  Rm = rank_matrix(R)
  items = colnames(Rm)
  envs = sort(unique(as.character(env)), method = "radix")
  dev = matrix(stats::rnorm(length(items) * length(envs), 0, rep(tau[items], length(envs))),
               nrow = length(items), dimnames = list(items, envs))
  theta = mu[items] + dev
  e = match(as.character(env), envs)
  out = Rm * 0
  for (r in seq_len(nrow(Rm))) {
    it = which(Rm[r, ] > 0)
    u = theta[cbind(it, e[r])] - log(-log(stats::runif(length(it))))
    out[r, it] = rank(-u)
  }
  PlackettLuce::as.rankings(out)
}

#' Power of tests on the first k varieties
#'
#' Simulates rankings on the design of one trait (one ranking per
#' participant) with G x E of standard deviation tau given only to the
#' first k_true varieties of the pooled model, or to none. Each simulated
#' data set is tested with top sets of each size chosen from it, and over
#' all varieties, with the chi-squared test.
#'
#' @param R observed rankings, one per participant
#' @param env environment of each ranking
#' @param k_true varieties that carry the G x E (0 for none)
#' @param tau standard deviation of the G x E
#' @param sizes sizes of the top sets tested
#' @param nsim number of simulations
#' @param seed random seed
#' @param simulated a list of simulated rankings to use instead of drawing
#'   them
#' @return a data frame, one row per simulation
power_top_set = function(R, env, k_true, tau, sizes = c(2, 3, 5), nsim = 40, seed = 1,
                         simulated = NULL) {
  cand = tested_everywhere(R, env)
  co = stats::coef(PlackettLuce::PlackettLuce(R), log = TRUE)
  mu = co - mean(co)
  lead_true = top_set(R, cand, max(1, k_true))
  t = stats::setNames(rep(0, length(mu)), names(mu))
  if (k_true > 0) t[lead_true] = tau
  if (is.null(simulated)) {
    set.seed(seed)
    simulated = lapply(seq_len(nsim), function(s) simulate_rankings(R, env, mu, t))
  }
  do.call("rbind", lapply(seq_along(simulated), function(s) {
    Rs = simulated[[s]]
    cs = tested_everywhere(Rs, env)
    p = vapply(sizes, function(k) {
      d = top_set_deviance(Rs, env, top_set(Rs, cs, k))
      stats::pchisq(d[["deviance"]], d[["df"]], lower.tail = FALSE)
    }, numeric(1))
    a = all_varieties_deviance(Rs, env)
    data.frame(simulation = s, k_true = k_true, tau = tau,
               t(stats::setNames(p, paste0("p_first_", sizes))),
               p_all_varieties = stats::pchisq(a[["deviance"]], a[["df"]], lower.tail = FALSE))
  }))
}

#' Share of simulations with P < alpha, by test
#'
#' @param sims output of power_top_set()
#' @param alpha significance level
#' @return a one-row data frame
power_summary = function(sims, alpha = 0.05) {
  pc = grep("^p_", names(sims), value = TRUE)
  out = data.frame(k_true = sims$k_true[1], tau = sims$tau[1], n_simulations = nrow(sims))
  for (p in pc) out[[sub("^p_", "power_", p)]] = mean(sims[[p]] < alpha)
  out
}
