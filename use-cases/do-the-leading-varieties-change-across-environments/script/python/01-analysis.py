# Do the leading varieties change across environments?
# Python translation of script/01-analysis.R
#
# The R script is the source of truth. This file follows it step by step,
# for people and AI agents that cannot run R. tests/test_python_parity.py
# checks the functions against the reference values the R workflow writes.
# Report results from this file as "Python translation of the R workflow,
# checked against R reference outputs".
#
# One step is R only. The tree whose instability tests use the top set
# (step 7) needs the argument parm of pltree(), which pyPlackettLuce
# v0.4.5.0 accepts but ignores. This script fits the tree over all
# varieties and reports that the top-set tree was not run. Never present
# the tree over all varieties as the top-set tree.
#
# Permutations and simulations use NumPy draws, so permutation P-values and
# power differ from R within sampling error.
#
# Status: tested against R on synthetic data
# Decision record: decisions/gxe-among-leaders.md
#
# Run from the use-case folder with  python3 script/python/01-analysis.py

import os
import sys

import pandas as pd
from statsmodels.stats.multitest import multipletests

sys.path.insert(0, os.path.join("script", "python"))
from functions import (all_varieties_test, build_rankings,  # noqa: E402
                       leaders_by_environment, power_summary, power_top_set,
                       tested_everywhere, top_set, top_set_test, top_set_tree)

os.makedirs("output", exist_ok=True)

# 1. Read data ------------------------------------------------------------
# The R workflow simulates the data with set.seed(). NumPy cannot reproduce
# R's random numbers, so this script reads the same data, written by
# tests/make-reference.R. To use your own data, read a long table with
# columns id, trial, environment, trait, item and rank, and a table of
# participants with id, trial, environment and the tree covariates.
dat = pd.read_csv("data/example-rankings.csv")
participants = pd.read_csv("data/example-participants.csv")

env_by_id = dict(zip(participants["id"], participants["environment"]))
trial_by_id = dict(zip(participants["id"], participants["trial"]))

traits = sorted(dat["trait"].unique())
nperm = 99

# 2. Check design and metadata --------------------------------------------
design = pd.crosstab(participants["trial"], participants["environment"])
design.reset_index().rename(columns={"trial": "trial"}).to_csv(
    "output/design-trial-by-environment.csv", index=False)

ov = build_rankings(dat, ["overall"])
env_ov = [env_by_id[i] for i in ov["id"]]
cand = tested_everywhere(ov["rankings"], env_ov)
print("Varieties ranked in every environment:", ", ".join(cand))

# 3. Top sets --------------------------------------------------------------
top2 = top_set(ov["rankings"], cand, 2)
top3 = top_set(ov["rankings"], cand, 3)

# 4. Tests by trait --------------------------------------------------------
rows = []
for tr in traits:
    b = build_rankings(dat, [tr])
    out = pd.concat([
        top_set_test(b["rankings"], b["id"], env_by_id, top=top2, nperm=0),
        top_set_test(b["rankings"], b["id"], env_by_id, top=top3, nperm=0),
        top_set_test(b["rankings"], b["id"], env_by_id, top=None, nperm=nperm),
        all_varieties_test(b["rankings"], b["id"], env_by_id, nperm=0)], ignore_index=True)
    out.insert(0, "trait", tr)
    rows.append(out)
by_trait = pd.concat(rows, ignore_index=True)
by_trait["p_holm"] = by_trait.groupby("rule")["p_chisq"].transform(
    lambda p: multipletests(p, method="holm")[1])
by_trait.loc[by_trait["rule"] == "leaders of each environment", "p_holm"] = float("nan")
by_trait.to_csv("output/tests-by-trait.csv", index=False)

# 5. Tests on all traits together ----------------------------------------
all_tr = build_rankings(dat)
pooled = pd.concat([
    top_set_test(all_tr["rankings"], all_tr["id"], env_by_id, top=top2, nperm=nperm)
    .assign(permutation="free"),
    top_set_test(all_tr["rankings"], all_tr["id"], env_by_id, top=top2,
                 strata_by_id=trial_by_id, nperm=nperm).assign(permutation="within trial"),
    all_varieties_test(all_tr["rankings"], all_tr["id"], env_by_id,
                       strata_by_id=trial_by_id, nperm=nperm).assign(permutation="within trial")],
    ignore_index=True)
pooled["p_chisq"] = float("nan")
pooled.to_csv("output/tests-all-traits.csv", index=False)

# 6. Order of the leaders by environment ----------------------------------
lbe = leaders_by_environment(ov["rankings"], env_ov, top3)
lbe["worth"].to_csv("output/leaders-by-environment.csv", index=False)
lbe["pairs"].to_csv("output/leaders-pairwise.csv", index=False)

# 7. Trees ------------------------------------------------------------------
# The top-set tree is R only (see the header). The tree over all varieties
# is fitted here.
ids = list(pd.unique(all_tr["id"]))
cov = participants.set_index("id").loc[ids, ["rainfall", "farm_size"]].reset_index(drop=True)
trees = top_set_tree(all_tr["rankings"], all_tr["id"], cov, ref="Check")["summary"]
trees.to_csv("output/trees.csv", index=False)
print("Top-set tree not run: it needs R (pyPlackettLuce ignores parm).")

# 8. Power on the design of the data ---------------------------------------
power = pd.concat([power_summary(power_top_set(ov["rankings"], env_ov, k_true=k, tau=0.5,
                                               nsim=40, seed=2026 + k))
                   for k in (0, 2, 5)], ignore_index=True)
power.to_csv("output/power.csv", index=False)

print(by_trait[["trait", "rule", "top_set", "deviance", "df", "p_chisq", "p_holm",
                "p_permutation"]])
print(pooled[["permutation", "rule", "deviance", "df", "p_permutation"]])
print(lbe["worth"])
print(trees)
print(power)
