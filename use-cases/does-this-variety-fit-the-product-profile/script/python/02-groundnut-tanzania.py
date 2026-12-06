# Does this variety fit the target product profile? Groundnut in Tanzania
# Python translation of script/02-groundnut-tanzania.R
#
# The R script is the source of truth. This file follows it step by step on
# the open groundnut data in data/. tests/test_python_parity.py checks its
# reliabilities, Kendall tau, weights and gate against R. The tree is fitted
# with pyPlackettLuce, and regret, when the tree splits, uses bootstrap
# draws, so its standard errors differ from R within sampling error.
#
# Run from the use-case folder with  python3 script/python/02-groundnut-tanzania.py

import os
import sys

import numpy as np
import pandas as pd

import pyplackettluce as pl
import pygosset as pg

sys.path.insert(0, os.path.join("script", "python"))
from functions import (as_rankings, profile_gate, profile_weights, trait_kendall,
                       trait_matrix, trait_reliability)

out = os.path.join("output", "groundnut-tanzania-python")
os.makedirs(out, exist_ok=True)

dat = pd.read_csv(os.path.join("data", "groundnut-tza-rankings.csv"))
tpp = pd.read_csv(os.path.join("data", "tpp-groundnut-eaf.csv"))
tmap = pd.read_csv(os.path.join("data", "tpp-trait-map.csv"))
reg = pd.read_csv(os.path.join("data", "site-regions.csv"))
check = "Mnanje 2009"

season = dat.groupby("site_id")["season"].first()

# 1. Overall performance by season and pooled -----------------------------
mo = trait_matrix(dat, "overall_performance")
rel_overall = []
for s in sorted(pd.unique(dat["season"])) + ["pooled"]:
    keep = mo.index if s == "pooled" else [i for i in mo.index if season[i] == s]
    rel_overall.append(trait_reliability(mo.loc[keep], ref=check).assign(season=str(s)))
rel_overall = pd.concat(rel_overall, ignore_index=True)
rel_overall.to_csv(os.path.join(out, "reliability-overall.csv"), index=False)

# 2. What drives farmers' choice ------------------------------------------
traits = ["grain_color", "marketability", "grain_size", "yield_rank", "haulm_yield",
          "pod_yield_rank", "oil_content", "maturity", "drought_tolerance",
          "harvest_labour", "shelling", "vigor", "disease_resistance",
          "germination", "flowering"]
kt = trait_kendall(dat, traits)
kt.to_csv(os.path.join(out, "kendall-tau.csv"), index=False)

# 3. Does preference differ by season or zone? ----------------------------
zone = dict(zip(reg["site_id"], reg["zone"]))
ids = [i for i in mo.index if zone.get(i) in
       {"Central", "Southern highlands", "Southern", "Western", "Lake", "Eastern"}]
R = as_rankings(mo.loc[ids])
G = pl.group(R, np.arange(1, len(ids) + 1))
cov = pd.DataFrame({"season": pd.Categorical([str(season[i]) for i in ids]),
                    "zone": pd.Categorical([zone[i] for i in ids])}).assign(G=list(G))
tree = pl.pltree("G ~ season + zone", data=cov, npseudo=0.5, alpha=0.05,
                 bonferroni=True, minsize=int(np.ceil(0.1 * len(ids))))
nodes = len(tree.nodeids(terminal=True))
with open(os.path.join(out, "tree.txt"), "w") as f:
    f.write(str(tree))
pd.DataFrame({"n_sites": [len(ids)], "terminal_nodes": [nodes]}).to_csv(
    os.path.join(out, "tree-summary.csv"), index=False)
if nodes > 1:
    pd.DataFrame(pg.node_rules(tree)).to_csv(os.path.join(out, "node-rules.csv"), index=False)
    pg.regret(tree, seed=1).to_csv(os.path.join(out, "regret.csv"), index=False)

# 4. Overall performance by group -----------------------------------------
zones = ["Central", "Southern highlands", "Southern", "Western"]
grp = {"season": [str(season[i]) for i in mo.index], "zone": [zone.get(i) for i in mo.index]}
rel_grp = []
for gn, vals in grp.items():
    vals = np.array(vals, dtype=object)
    for lv in (zones if gn == "zone" else sorted(set(vals))):
        rel_grp.append(trait_reliability(mo[vals == lv], ref=check).assign(grouping=gn, group=lv))
pd.concat(rel_grp, ignore_index=True).to_csv(os.path.join(out, "reliability-by-group.csv"), index=False)

# 5. Profile gate and index -----------------------------------------------
rel = pd.concat([trait_reliability(trait_matrix(dat, tr), ref=check).assign(trait=tr)
                 for tr in dict.fromkeys(tmap["tricot_trait"])], ignore_index=True)
rel = rel[["trait", "genotype", "reliability", "se", "n"]]
rel.to_csv(os.path.join(out, "reliability-traits.csv"), index=False)
w = profile_weights(tpp, tmap, kt)
w.to_csv(os.path.join(out, "weights.csv"), index=False)
gate = profile_gate(rel, w)
gate.to_csv(os.path.join(out, "gate-and-index.csv"), index=False)
print(gate[gate["tpp_id"] == "TPP00420"].head(6).to_string(index=False))
print("Tree terminal nodes:", nodes)
