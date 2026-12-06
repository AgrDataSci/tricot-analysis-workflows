# Does this variety fit the target product profile?
# Python translation of script/01-analysis.R
#
# The R script is the source of truth. This file follows it step by step,
# for people and AI agents that cannot run R. tests/test_python_parity.py
# checks it against the reference values the R workflow writes. Report
# results from this file as "Python translation of the R workflow, checked
# against R reference outputs".
#
# Status: draft, tested against R on synthetic and open data
# Decision record: decisions/product-profile.md
#
# Run from the use-case folder with  python3 script/python/01-analysis.py

import os
import sys

import pandas as pd

sys.path.insert(0, os.path.join("script", "python"))
from functions import (profile_gate, profile_weights, trait_kendall,
                       trait_matrix, trait_reliability)

os.makedirs("output", exist_ok=True)

# 1. Read data ------------------------------------------------------------
# The R workflow simulates the trial with set.seed(). NumPy cannot reproduce
# R's random numbers, so this script reads the same data, written by
# tests/make-reference.R, in long format (site, trait, moment, genotype,
# rank), with the profile and the map from profile traits to tricot traits
dat = pd.read_csv(os.path.join("data", "synthetic-rankings.csv"))
tpp = pd.read_csv(os.path.join("data", "synthetic-tpp.csv"))
tmap = pd.read_csv(os.path.join("data", "synthetic-trait-map.csv"))
check = "Check"
traits = list(dict.fromkeys(tmap["tricot_trait"]))

# 2. What drives farmers' choice ------------------------------------------
kt = trait_kendall(dat, traits)
print(kt.to_string(index=False))

# 3. Reliability against the check, per trait -----------------------------
rel = pd.concat([trait_reliability(trait_matrix(dat, tr), ref=check).assign(trait=tr)
                 for tr in traits + ["overall_performance"]], ignore_index=True)
rel = rel[["trait", "genotype", "reliability", "se", "n"]]

# 4. Profile weights, then the gate and the index -------------------------
w = profile_weights(tpp, tmap, kt)
print(w.to_string(index=False))

gate = profile_gate(rel[rel["trait"] != "overall_performance"], w)
print(gate.to_string(index=False))

# 5. Outputs --------------------------------------------------------------
kt.to_csv(os.path.join("output", "kendall-tau.csv"), index=False)
rel.to_csv(os.path.join("output", "reliability-traits.csv"), index=False)
w.to_csv(os.path.join("output", "weights.csv"), index=False)
gate.to_csv(os.path.join("output", "gate-and-index.csv"), index=False)
