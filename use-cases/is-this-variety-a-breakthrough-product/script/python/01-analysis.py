# Is this variety a breakthrough product?
# Python translation of script/01-analysis.R
#
# The R script is the source of truth. This file follows it step by step,
# for people and AI agents that cannot run R. tests/test_python_parity.py
# checks it against the reference values the R workflow writes. Report
# results from this file as "Python translation of the R workflow, checked
# against R reference outputs".
#
# Status: tested against R on synthetic data
# Decision record: decisions/breakthrough-product.md
#
# Run from the use-case folder with  python3 script/python/01-analysis.py

import os
import sys

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np
import pandas as pd

sys.path.insert(0, os.path.join("script", "python"))
from functions import breakthrough_table, preference_reliability, trial_contrasts

os.makedirs("output", exist_ok=True)

# 1. Read data ------------------------------------------------------------
# The R workflow simulates the on-farm data with set.seed(). NumPy cannot
# reproduce R's random numbers, so this script reads the same data, written
# by tests/make-reference.R. To use your own data, read it here instead, one
# row per plot with trial, farm, genotype, yield and the farmer's rank. A
# zero yield is a plot that was not harvested (see decisions/data-quality.md).
dat = pd.read_csv(os.path.join("data", "synthetic-on-farm-yield.csv"))

check = "Check"
threshold = 0.25

print("Plots:", len(dat), "| zero yield:", int((dat["yield"] <= 0).sum()),
      "| trials:", dat["trial"].nunique(), "| farms:", dat["farm"].nunique())

# 2. Contrasts with the check per trial -----------------------------------
con = trial_contrasts(dat, check)
print(con.attrs["skipped"])

# 3. Gain, reliability and verdict ----------------------------------------
tab = breakthrough_table(dat, check, threshold=threshold, nboot=200)
pref = preference_reliability(dat, check)
res = tab.merge(pref, on="genotype", how="left").sort_values("log_gain", ascending=False)

print(res[["genotype", "gain_ratio", "lower", "upper", "p_mean_gain", "rel",
           "rel_threshold", "rel_threshold_lower", "rel_threshold_upper",
           "n_plots", "n_trials", "n_pairs", "direct_rel_threshold",
           "share_failed", "p_preferred", "verdict"]].to_string(index=False, float_format="%.2f"))

# 4. Outputs --------------------------------------------------------------
res.to_csv(os.path.join("output", "breakthrough-table.csv"), index=False)

k = len(res)
y = np.arange(k)
fig, ax = plt.subplots(figsize=(7, 5))
ax.errorbar(res["gain_ratio"][::-1], y,
            xerr=[(res["gain_ratio"] - res["lower"])[::-1], (res["upper"] - res["gain_ratio"])[::-1]],
            fmt="o", color="black", capsize=0)
ax.set_xscale("log")
ax.axvline(1, linestyle="--", color="grey")
ax.axvline(1 + threshold, linestyle=":", color="grey")
ax.set_yticks(y)
ax.set_yticklabels(res["genotype"][::-1])
ax.set_xlabel(f"Yield relative to {check}")
fig.tight_layout()
fig.savefig(os.path.join("output", "gain-over-check.png"), dpi=200)
