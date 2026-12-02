# Worked example on open data: groundnut in Tanzania, five TARI seasons 2021 to 2024-25
# Status: draft. Run by tests/test-open-data.R in the continuous integration.
# Decision record: decisions/product-profile.md
#
# Scientific intent
#   Take the five TARI groundnut tricot trials in tricot-data from
#   rankings to a decision. Do the entries beat Mnanje 2009, the commercial
#   check grown in every trial? Which traits drive farmers' choice? Do the
#   rankings hold across seasons and the agroecological zones TARI uses?
#   Which entries pass
#   the GloMIP profiles of the ESA groundnut breeding team (TPP00413 early tan,
#   TPP00414 medium red, TPP00420 medium tan)?
# Data
#   data/groundnut-tza-rankings.csv, from tricot-data (CC0) by
#   script/other-language/extract_open_data.py, tricot-data commit 06ffdbd.
#   data/site-regions.csv, region and zone of each site, recorded in 2024-25
#   and taken from the nearest site with a recorded region otherwise
#   (script/other-language/assign_regions.py). data/tz-regions-zones.csv
#   groups regions into zones as TARI does.
#   data/tpp-groundnut-eaf.csv, from glomip.cgiar.org, retrieved 2026-12-01.
# Choices
#   Overall preference is overall_performance at harvest, the only
#   overall-type question in every trial. The check is Mnanje 2009. Zones
#   with fewer than 100 farmers (Lake, Eastern) stay in the pooled model and
#   out of the zone groups. Alpha 0.05 with Bonferroni for the tree, minimum
#   node 10% of farmers. An entry that fewer than 50 farmers ranked for an
#   essential trait gets no verdict.
# Limits
#   Zones of sites before 2024-25 are assigned, not recorded. Seed colour
#   and duration of each entry, which decide its market segment, are not in
#   tricot-data.

library("PlackettLuce")
library("gosset")

source("script/helper/functions.R")

out = "output/groundnut-tanzania-R"
dir.create(out, showWarnings = FALSE, recursive = TRUE)

dat = read.csv("data/groundnut-tza-rankings.csv", stringsAsFactors = FALSE)
tpp = read.csv("data/tpp-groundnut-eaf.csv", stringsAsFactors = FALSE)
tmap = read.csv("data/tpp-trait-map.csv", stringsAsFactors = FALSE)
reg = read.csv("data/site-regions.csv", stringsAsFactors = FALSE)
check = "Mnanje 2009"
season = tapply(dat$season, dat$site_id, `[`, 1)

# 1. Beat the check, overall preference, by season and pooled --------------
mo = trait_matrix(dat, "overall_performance")
seasons = sort(unique(dat$season))
rel_overall = do.call(rbind, lapply(c(seasons, "pooled"), function(s) {
  keep = if (s == "pooled") rownames(mo) else rownames(mo)[season[rownames(mo)] == s]
  cbind(season = s, trait_reliability(mo[keep, ], ref = check))
}))
write.csv(rel_overall, file.path(out, "reliability-overall.csv"), row.names = FALSE)

# 2. Which traits drive overall preference ---------------------------------
traits = c("grain_color", "marketability", "grain_size", "yield_rank", "haulm_yield",
           "pod_yield_rank", "oil_content", "maturity", "drought_tolerance",
           "harvest_labour", "shelling", "vigor", "disease_resistance",
           "germination", "flowering")
kt = trait_kendall(dat, traits)
write.csv(kt, file.path(out, "kendall-tau.csv"), row.names = FALSE)

# 3. Do rankings hold across seasons and zones? -----------------------------
# A Plackett-Luce tree on season and zone. A tree with one node means no
# split passed the test. Pseudo-rankings keep every node connected.
zone = stats::setNames(reg$zone, reg$site_id)
ids = rownames(mo)[zone[rownames(mo)] %in% c("Central", "Southern highlands", "Southern",
                                              "Western", "Lake", "Eastern")]
R = as_rankings(mo[ids, ])
G = PlackettLuce::group(R, index = seq_along(ids))
cov = data.frame(G = G, season = factor(season[ids]), zone = factor(zone[ids]))
# pltree evaluates its control arguments in the caller's frame, so pass
# values with do.call() to keep the script runnable through source()
tree = do.call(PlackettLuce::pltree,
               list(G ~ season + zone, data = cov, npseudo = 0.5, alpha = 0.05,
                    bonferroni = TRUE, minsize = ceiling(0.1 * length(ids))))
nodes = length(partykit::nodeids(tree, terminal = TRUE))
capture.output(print(tree), file = file.path(out, "tree.txt"))
write.csv(data.frame(n_sites = length(ids), terminal_nodes = nodes),
          file.path(out, "tree-summary.csv"), row.names = FALSE)
if (nodes > 1) {
  write.csv(gosset::node_rules(tree), file.path(out, "node-rules.csv"), row.names = FALSE)
  write.csv(gosset::regret(tree), file.path(out, "regret.csv"), row.names = FALSE)
}

# Prespecified groups, as in the Python reference: season, and the four
# zones with 100 or more farmers
zones = c("Central", "Southern highlands", "Southern", "Western")
grp = list(season = season[rownames(mo)], zone = zone[rownames(mo)])
rel_grp = do.call(rbind, lapply(names(grp), function(gn) {
  lv = if (gn == "zone") zones else sort(unique(grp[[gn]]))
  do.call(rbind, lapply(lv, function(l) {
    cbind(grouping = gn, group = l,
          trait_reliability(mo[which(grp[[gn]] == l), ], ref = check))
  }))
}))
write.csv(rel_grp, file.path(out, "reliability-by-group.csv"), row.names = FALSE)

# 4. Profile gate and index ------------------------------------------------
rel = do.call(rbind, lapply(unique(tmap$tricot_trait), function(tr) {
  cbind(trait = tr, trait_reliability(trait_matrix(dat, tr), ref = check))
}))
write.csv(rel, file.path(out, "reliability-traits.csv"), row.names = FALSE)
w = profile_weights(tpp, tmap, kt)
write.csv(w, file.path(out, "weights.csv"), row.names = FALSE)
gate = profile_gate(rel, w)
write.csv(gate, file.path(out, "gate-and-index.csv"), row.names = FALSE)

writeLines(capture.output(sessionInfo()), file.path(out, "session-info.txt"))
