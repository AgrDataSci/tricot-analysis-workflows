# Helper functions for "Does this variety fit the product profile?"
# Status: draft. Translated from script/other-language/groundnut_tanzania.py.
# Run in the continuous integration of the repository, not by hand.

# Rankings of one trait from long data -----------------------------------
# dat holds one row per site, genotype and trait, with columns site_id,
# trait, moment_days, genotype and rank (1 is best). When a trait was ranked
# at two moments, the latest valid ranking of each site is kept, because it
# is closest to the decision the farmer makes at harvest. Sites with ties or
# fewer than two ranked genotypes are dropped. Ranks are made dense (1, 2,
# 3) within a site before they become a rankings object.
trait_matrix = function(dat, trait, sites = NULL, items = NULL) {

  d = dat[dat$trait == trait, ]
  if (!is.null(sites)) d = d[d$site_id %in% sites, ]

  key = paste(d$site_id, d$moment_days)
  valid = tapply(d$rank, key, function(r) length(r) >= 2 && !anyDuplicated(r))
  d = d[key %in% names(valid)[valid], ]

  last = stats::ave(d$moment_days, d$site_id, FUN = max)
  d = d[d$moment_days == last, ]
  d$rank = stats::ave(d$rank, d$site_id, FUN = rank)

  if (is.null(items)) items = sort(unique(d$genotype))
  ids = sort(unique(d$site_id))
  m = matrix(0, nrow = length(ids), ncol = length(items),
             dimnames = list(ids, items))
  m[cbind(match(d$site_id, ids), match(d$genotype, items))] = d$rank
  m
}

as_rankings = function(m) {
  m = m[, colSums(m) > 0, drop = FALSE]
  PlackettLuce::as.rankings(m)
}

# Probability of being preferred over the check --------------------------
# gosset::reliability() returns worth / (worth + worth of the check) with a
# quasi standard error from qvcalc. Pseudo-rankings (npseudo = 0.5, the
# PlackettLuce default) keep the network connected when an entry was only
# compared with a few others.
trait_reliability = function(m, ref, npseudo = 0.5) {
  R = as_rankings(m)
  mod = PlackettLuce::PlackettLuce(R, npseudo = npseudo)
  rel = gosset::reliability(mod, ref = ref)
  n = colSums(m > 0)
  data.frame(genotype = rel$item,
             reliability = rel$reliability,
             se = rel$reliabilitySE,
             n = unname(n[rel$item]),
             stringsAsFactors = FALSE)
}

# Association of each trait with overall preference ------------------------
# Kendall tau between the trait ranking and the overall ranking of the same
# farmer, averaged over farmers with weights by the number of pairs, as in
# gosset::kendallTau(). Only farmers who answered both questions count, and
# their number is reported.
trait_kendall = function(dat, traits, overall = "overall_performance") {
  items = sort(unique(dat$genotype))
  mo = trait_matrix(dat, overall, items = items)
  out = lapply(traits, function(tr) {
    mt = trait_matrix(dat, tr, items = items)
    s = intersect(rownames(mt), rownames(mo))
    if (length(s) < 10) return(NULL)
    kt = gosset::kendallTau(mt[s, , drop = FALSE], mo[s, , drop = FALSE])
    data.frame(trait = tr, kendall_tau = kt$kendallTau[1], n = length(s))
  })
  out = do.call(rbind, out)
  out[order(-out$kendall_tau), ]
}

# Weights from the product profile ----------------------------------------
# Each farmer-ranked trait takes the highest requirement among the profile
# traits it maps to, with tiers 3 (Essential: Improve), 2 (Essential:
# Maintain) and 1 (Nice to Have). Farmer traits that map to the same profile
# trait share its tier, so asking about yield twice does not double its
# weight. Economic weights in GloMIP are zero for these profiles, which is
# why tiers stand in for them. Farmer weights are the positive Kendall tau
# of each trait with overall preference. Both sets sum to one.
profile_weights = function(tpp, tmap, kendall,
                           tiers = c("Essential: Improve" = 3,
                                     "Essential: Maintain" = 2,
                                     "Nice to Have" = 1)) {
  out = lapply(split(tpp, tpp$tpp_id), function(p) {
    req = stats::setNames(p$requirement, p$tpp_trait)
    w = lapply(split(tmap, tmap$tricot_trait), function(s) {
      r = req[intersect(s$tpp_trait, names(req))]
      if (length(r) == 0) return(NULL)
      top = r[which.max(tiers[r])]
      data.frame(tricot_trait = s$tricot_trait[1],
                 tpp_trait = if (nrow(s) > 1 && length(r) > 1) "several" else names(top),
                 requirement = unname(top), tier = unname(tiers[top]))
    })
    w = do.call(rbind, w)
    w$share = stats::ave(w$tier, w$tpp_trait, FUN = length)
    w$share[w$tpp_trait == "several"] = 1
    w$w_profile = w$tier / w$share
    w$w_profile = w$w_profile / sum(w$w_profile)
    kt = stats::setNames(pmax(kendall$kendall_tau, 0), kendall$trait)
    w$w_farmer = ifelse(is.na(kt[w$tricot_trait]), 0, kt[w$tricot_trait])
    w$w_farmer = w$w_farmer / sum(w$w_farmer)
    cbind(tpp_id = p$tpp_id[1], w)
  })
  out = do.call(rbind, out)
  rownames(out) = NULL
  out
}

# Gate, then index ---------------------------------------------------------
# A genotype fails the gate when, for any essential trait, its reliability
# plus k standard errors stays below 0.5, that is when farmers clearly rank
# it below the check. Nice-to-have traits never gate. The index is the
# weighted mean reliability over the traits the genotype was ranked for, so
# 0.5 means as good as the check. k = 1 is lenient on purpose. Raise it to
# 1.96 to fail only clear losers. An entry that fewer than n_min farmers
# ranked for an essential trait gets no pass: with 20 farmers the interval
# is too wide to fail anyone, so "insufficient data" says that the gate could
# not see it.
profile_gate = function(rel, weights, k = 1, n_min = 50) {
  out = lapply(split(weights, weights$tpp_id), function(w) {
    genos = sort(unique(rel$genotype))
    do.call(rbind, lapply(genos, function(g) {
      r = rel[rel$genotype == g & rel$trait %in% w$tricot_trait, ]
      r = merge(r, w, by.x = "trait", by.y = "tricot_trait")
      ess = grepl("^Essential", r$requirement)
      fails = r$trait[ess & r$reliability + k * r$se < 0.5]
      thin = r$trait[ess & r$n < n_min]
      missing = setdiff(w$tricot_trait[grepl("^Essential", w$requirement)], r$trait)
      verdict = if (length(fails) > 0) "fails" else
        if (length(thin) > 0 || length(missing) > 0) "insufficient data" else "passes"
      data.frame(tpp_id = w$tpp_id[1], genotype = g,
                 passes = length(fails) == 0,
                 verdict = verdict,
                 fails = paste(sort(fails), collapse = ";"),
                 thin = paste(sort(thin), collapse = ";"),
                 index_profile = sum(r$w_profile * r$reliability) / sum(r$w_profile),
                 index_farmer = sum(r$w_farmer * r$reliability) / sum(r$w_farmer),
                 stringsAsFactors = FALSE)
    }))
  })
  out = do.call(rbind, out)
  rownames(out) = NULL
  out[order(out$tpp_id, -out$index_farmer), ]
}
