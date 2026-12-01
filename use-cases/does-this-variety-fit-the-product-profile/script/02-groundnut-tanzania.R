# Worked example on open data: groundnut in Tanzania, TARI 2023-24 and 2024-25
# Status: draft. Run by tests/test-open-data.R in the continuous integration.
# Decision record: decisions/product-profile.md
#
# Scientific intent
#   Take the two latest TARI groundnut tricot trials in tricot-data from
#   rankings to a decision. Do the entries beat Mnanje 2009, the commercial
#   check grown in every trial? Which traits drive farmers' choice? Do the
#   rankings hold across seasons, rainfall and temperature? Which entries pass
#   the GloMIP profiles of the ESA groundnut breeding team (TPP00413 early tan,
#   TPP00414 medium red, TPP00420 medium tan)?
# Data
#   data/groundnut-tza-rankings.csv, from tricot-data (CC0) by
#   script/other-language/extract_open_data.py, tricot-data commit 06ffdbd.
#   data/weather-groundnut-tza.txt, total rainfall (CHIRPS v3) and mean
#   maximum temperature (CHIRTS-ERA5) from planting to day 120, from the
#   maniva environmental data server, retrieved 2026-12-01. Values are
#   gridded estimates for the cell of the published coordinates.
#   data/tpp-groundnut-eaf.csv, from glomip.cgiar.org, retrieved 2026-12-01.
# Choices
#   Overall preference is overall_performance at harvest, the only
#   overall-type question in both trials. The check is Mnanje 2009. The
#   window of 120 days is fixed because phenology per plot is not recorded,
#   so treat the climate result as a sensitivity check, not a mechanism.
#   Alpha 0.05 with Bonferroni for the tree, minimum node 20% of farmers.
# Limits
#   Two seasons. Drought tolerance was ranked in 2024-25 only. Seed colour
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
wx = read.table("data/weather-groundnut-tza.txt", comment.char = "#",
                col.names = c("trial", "n", "rain", "tmax"))
wx$site_id = paste(wx$trial, wx$n, sep = "-")
check = "Mnanje 2009"
season = tapply(dat$season, dat$site_id, `[`, 1)

# 1. Beat the check, overall preference, by season and pooled --------------
mo = trait_matrix(dat, "overall_performance")
rel_overall = do.call(rbind, lapply(c("2023-24", "2024-25", "pooled"), function(s) {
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

# 3. Do rankings hold across seasons and climate? --------------------------
# A Plackett-Luce tree on season, rainfall and temperature. A tree with one
# node means no split passed the test, so one ranking serves the sampled
# environments. Pseudo-rankings keep every node connected.
ids = intersect(rownames(mo), wx$site_id)
R = as_rankings(mo[ids, ])
G = PlackettLuce::group(R, index = seq_along(ids))
cov = data.frame(G = G,
                 season = factor(season[ids]),
                 rain = wx$rain[match(ids, wx$site_id)],
                 tmax = wx$tmax[match(ids, wx$site_id)])
tree = PlackettLuce::pltree(G ~ season + rain + tmax, data = cov, npseudo = 0.5,
                            alpha = 0.05, bonferroni = TRUE,
                            minsize = ceiling(0.2 * length(ids)))
nodes = length(partykit::nodeids(tree, terminal = TRUE))
capture.output(print(tree), file = file.path(out, "tree.txt"))
tree_summary = data.frame(n_sites = length(ids), terminal_nodes = nodes,
                          rain_min = min(cov$rain), rain_max = max(cov$rain),
                          tmax_min = min(cov$tmax), tmax_max = max(cov$tmax))
if (nodes > 1) {
  write.csv(gosset::node_rules(tree), file.path(out, "node-rules.csv"), row.names = FALSE)
  write.csv(gosset::regret(tree), file.path(out, "regret.csv"), row.names = FALSE)
}
write.csv(tree_summary, file.path(out, "tree-summary.csv"), row.names = FALSE)

# Prespecified groups, the same as in the Python reference, so the two can
# be compared: season, rainfall above or below the median, temperature above
# or below the median.
grp = list(season = season[ids],
           rainfall = ifelse(cov$rain <= stats::median(cov$rain), "drier", "wetter"),
           temperature = ifelse(cov$tmax <= stats::median(cov$tmax), "cooler", "warmer"))
rel_grp = do.call(rbind, lapply(names(grp), function(gn) {
  do.call(rbind, lapply(sort(unique(grp[[gn]])), function(lv) {
    cbind(grouping = gn, group = lv,
          trait_reliability(mo[ids[grp[[gn]] == lv], ], ref = check))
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
