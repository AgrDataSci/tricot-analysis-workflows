# Which traits drive overall preference?
# Python translation of script/01-analysis.R
#
# The R script is the source of truth. This file follows it step by step,
# for people and AI agents that cannot run R. tests/test_python_parity.py
# checks it against the reference values the R workflow writes. Report
# results from this file as "Python translation of the R workflow, checked
# against R reference outputs".
#
# Status: tested against R on synthetic data
# Decision record: decisions/trait-associations.md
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
from functions import (backward_selection, build_trait_rankings,
                       check_connectivity, row_kendall_all, trait_association)

os.makedirs("output", exist_ok=True)

# 1. Read data ------------------------------------------------------------
# The R workflow simulates the data with set.seed(). NumPy cannot reproduce
# R's random numbers, so the Python workflow reads the same data, written by
# tests/make-reference.R. Yield and taste drive preference, and colour only
# looks important because it is correlated with yield. To use your own data,
# read it here instead.
dat = pd.read_csv(os.path.join("data", "synthetic-tricot.csv"))

items = ["item_A", "item_B", "item_C"]

traits = {"overall": ["overall_pos", "overall_neg"],
          "yield": ["yield_pos", "yield_neg"],
          "taste": ["taste_pos", "taste_neg"],
          "colour": ["colour_pos", "colour_neg"],
          "drought": ["drought_pos", "drought_neg"]}

# the reference is overall preference. With ClimMob data, use the most recent
# overall-type question, whatever its code ("generalappreciation",
# "generalpreference"), and never enter it as an explanatory trait. See
# decisions/ranking.md
reference = "overall"

# 2. Build rankings and check the design ----------------------------------
tr = build_trait_rankings(dat, items, traits)

print(pd.DataFrame({"trait": tr["n_valid"].index,
                    "valid_rows": tr["n_valid"].to_numpy(),
                    "total_rows": tr["n_rows"]}).to_string(index=False))

check_connectivity(tr["rankings"][reference])

# 3. Marginal and partial association with overall preference -------------
rk = row_kendall_all(tr["rankings"])

assoc = trait_association(rk, reference, nboot=500)

print(assoc.to_string(index=False, float_format="%.2f"))

# 4. Backward selection on partial correlations ---------------------------
sel = backward_selection(rk, reference, nboot=500)

print("\nRemoved, in order:", ", ".join(sel["removed"]))
print("Selected:")
print(sel["selected"].to_string(index=False, float_format="%.2f"))

# 5. Subgroups ------------------------------------------------------------
# run the same analysis within each group and report the group size.
# Overlapping intervals are not a test of difference between groups
by_group = []
for g, rows in dat.groupby("gender").indices.items():
    rk_g = {"tau": rk["tau"][rows], "w": rk["w"][rows], "traits": rk["traits"]}
    out = trait_association(rk_g, reference, nboot=500)
    out["group"] = f"{g} (n = {len(rows)})"
    by_group.append(out)
by_group = pd.concat(by_group, ignore_index=True)

print(by_group.to_string(index=False, float_format="%.2f"))

# 6. Outputs --------------------------------------------------------------
assoc.to_csv(os.path.join("output", "trait-association.csv"), index=False)
sel["selected"].to_csv(os.path.join("output", "backward-selection.csv"), index=False)
by_group.to_csv(os.path.join("output", "trait-association-by-group.csv"), index=False)

# marginal versus partial association, with bootstrap intervals
fig, axes = plt.subplots(1, 2, figsize=(8, 4.5), sharey=True)
k = len(assoc)
y = np.arange(k)
num = assoc.drop(columns="trait").to_numpy()
lims = (min(0, np.nanmin(num)), max(0, np.nanmax(num)))
for ax, v, title, lab in [(axes[0], "tau", "Marginal", "Kendall tau"),
                          (axes[1], "partial", "Partial", "Partial correlation")]:
    ax.errorbar(assoc[v], y,
                xerr=[assoc[v] - assoc[v + "_lower"], assoc[v + "_upper"] - assoc[v]],
                fmt="o", color="black", capsize=0)
    ax.axvline(0, linestyle="--", color="grey")
    ax.set_xlim(lims)
    ax.set_title(title)
    ax.set_xlabel(lab)
axes[0].set_yticks(y)
axes[0].set_yticklabels(assoc["trait"])
fig.tight_layout()
fig.savefig(os.path.join("output", "marginal-vs-partial.png"), dpi=200)
