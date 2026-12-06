# Do different groups of users prefer different varieties?
# Python translation of script/01-analysis.R
#
# The R script is the source of truth. This file follows it step by step,
# for people and AI agents that cannot run R. tests/test_python_parity.py
# checks it against the reference values the R workflow writes. Report
# results from this file as "Python translation of the R workflow, checked
# against R reference outputs".
#
# One step is R only. The default clustering of part B (cluster_varsel,
# VarSelLCM) has no Python port. On the synthetic data this script reads the
# labels R wrote. On your own data, run that step in R and save its labels,
# or report that the default clustering was not run. Never replace it with
# another method without saying so.
#
# Status: tested against R on synthetic data
# Decision record: decisions/socioeconomic-heterogeneity.md, decisions/ranking.md
#
# Run from the use-case folder with  python3 script/python/01-analysis.py

import os
import sys

import numpy as np
import pandas as pd

sys.path.insert(0, os.path.join("script", "python"))
from functions import (adjusted_rand, agreement_between_groups, balanced_ranking,
                       build_rankings, cluster_profile, cluster_search,
                       confounding_check, daisy, famd_scores, group_eligibility,
                       pairwise_heterogeneity, pam, preference_heterogeneity,
                       stratified_heterogeneity, variable_influence,
                       worth_by_group, worth_with_intervals)

os.makedirs("output", exist_ok=True)

items = ["item_A", "item_B", "item_C"]
input = ["overall_pos", "overall_neg"]

# The R workflow simulates the data with set.seed(). NumPy cannot reproduce
# R's random numbers, so this script reads the same data, written by
# tests/make-reference.R. To use your own data, read it here instead.

# A. Predefined groups ====================================================
# Women and men, districts, age classes. The groups were designed into the
# study, so nothing is clustered
dat_a = pd.read_csv(os.path.join("data", "synthetic-known-groups.csv"))

rk_a = build_rankings(dat_a, items, input)
R_a = rk_a["rankings"]
dat_a = dat_a[rk_a["valid"]].reset_index(drop=True)

# A1. Enough answers per group?
elig = group_eligibility(dat_a["gender"], min_n=20)
print(elig.to_string(index=False, float_format="%.2f"))

# A2. Is the group confounded with site?
conf = confounding_check(dat_a["gender"], dat_a["site"])
print(conf["counts"])
print("Cramer's V between gender and site:", round(conf["cramers_v"], 2))

# A3. Pooled over sites, then within sites. Only the stratified test speaks
# to gender
naive = preference_heterogeneity(R_a, dat_a["gender"].to_numpy(), nperm=200)
strat = stratified_heterogeneity(R_a, dat_a["gender"], dat_a["site"], nperm=200)
cols = ["deviance", "df", "p_chisq", "p_permutation"]
het_a = pd.concat([naive[cols].assign(test="pooled_over_sites"),
                   strat[cols].assign(test="within_sites")], ignore_index=True)
print(het_a[["test"] + cols].to_string(index=False, float_format="%.3g"))
print("Strata used:", strat["strata_used"].iloc[0],
      " Strata left out:", strat["strata_dropped"].iloc[0])

# A4. Worth per group with quasi-standard errors and n, agreement between
# groups, and the balanced ranking when one group is a small minority
wi = worth_with_intervals(R_a, dat_a["gender"], ref="Check")
print(wi.to_string(index=False, float_format="%.2f"))
print(agreement_between_groups(R_a, dat_a["gender"]).to_string(index=False, float_format="%.2f"))
if elig["share"].min() < 0.25:
    print(balanced_ranking(R_a, dat_a["gender"]).to_string(index=False, float_format="%.2f"))

elig.to_csv(os.path.join("output", "group-eligibility.csv"), index=False)
conf["counts"].stack().rename("Freq").reset_index().to_csv(
    os.path.join("output", "group-by-site.csv"), index=False)
het_a[["test"] + cols].to_csv(os.path.join("output", "group-heterogeneity.csv"), index=False)
wi.to_csv(os.path.join("output", "worth-by-group.csv"), index=False)

# B. User types from covariates ===========================================

# 1. Read data ------------------------------------------------------------
dat = pd.read_csv(os.path.join("data", "synthetic-tricot.csv"))

covars = ["farm_size", "share_sold", "market_distance", "household_head"]

rk = build_rankings(dat, items, input)
dat = dat[rk["valid"]].reset_index(drop=True)
R = rk["rankings"]

# 2. Clusters from covariates only ----------------------------------------
X = dat[covars].copy()
X["farm_size"] = np.log(X["farm_size"])
X["market_distance"] = np.log(X["market_distance"])

# 2a. Default, model-based clustering with variable selection. R ONLY
# (VarSelLCM). The labels below are the ones R wrote for these data
vs = pd.read_csv(os.path.join("tests", "reference", "varsel-labels.csv"))
group = vs["label"].to_numpy()
crit = pd.read_csv(os.path.join("tests", "reference", "varsel-criteria.csv"))
print("Default clustering (VarSelLCM) run in R, k =", len(np.unique(group)))
print(crit.to_string(index=False))
print("Smallest cluster share:", round(np.bincount(group)[1:].min() / len(group), 2))

# 2b. Gower distance and PAM, with the stability search, for comparison
cs = cluster_search(X, k=(2, 3, 4, 5), nboot=30)
print(cs["criteria"].to_string(index=False, float_format="%.2f"))
gower = cs["labels"][cs["k"] if cs["k"] is not None else 2]

# 2c. FAMD components (eigenvalue above 1) and PAM, for comparison
sc = famd_scores(X)
print("FAMD eigenvalues:", np.round(sc.attrs["eigenvalues"], 2))
cs_f = cluster_search(sc, k=(2, 3, 4, 5), nboot=30, metric="euclidean")
famd = cs_f["labels"][cs_f["k"] if cs_f["k"] is not None else 2]

# 2d. Which variables drive each partition?
kg = len(np.unique(gower))
infl_gower = variable_influence(X, gower, lambda x: pam(daisy(x), kg)["clustering"])
print(infl_gower.to_string(index=False, float_format="%.2f"))

print(cluster_profile(dat[covars], group).to_string(index=False, float_format="%.2f"))

# 3. Does preference differ between clusters? -----------------------------
het = preference_heterogeneity(R, group, nperm=200)
print(het.to_string(index=False, float_format="%.3g"))
print(pairwise_heterogeneity(R, group).to_string(index=False, float_format="%.3g"))

# 4. Worth per cluster ----------------------------------------------------
wg = worth_by_group(R, group, ref="Check")
print(wg.to_string(index=False, float_format="%.2f"))

# 5. Outputs --------------------------------------------------------------
cluster_profile(dat[covars], group).to_csv(os.path.join("output", "cluster-profile.csv"), index=False)
het.to_csv(os.path.join("output", "preference-heterogeneity.csv"), index=False)
wg.to_csv(os.path.join("output", "worth-by-cluster.csv"), index=False)
