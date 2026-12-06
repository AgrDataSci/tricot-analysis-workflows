# Which varieties do participants prefer, and how sure are we?
# Python translation of script/01-analysis.R
#
# The R script is the source of truth. This file follows it step by step
# with pyPlackettLuce and pygosset, for people and AI agents that cannot run
# R. tests/test_python_parity.py checks it against the reference values the
# R workflow writes. Report results from this file as "Python translation of
# the R workflow, checked against R reference outputs".
#
# Status: tested against R on synthetic data
# Decision record: decisions/ranking.md
#
# Run from the use-case folder with  python3 script/python/01-analysis.py

import os
import sys

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import pandas as pd

import pyplackettluce as pl

sys.path.insert(0, os.path.join("script", "python"))
from functions import (build_rankings, check_connectivity, model_adequacy,
                       top_probability, worth_table)

os.makedirs("output", exist_ok=True)

# 1. Read data ------------------------------------------------------------
# The R workflow simulates the data with set.seed(). NumPy cannot reproduce
# R's random numbers, so the Python workflow reads the same data, which
# script/helper/simulate-data.R writes to data/synthetic-tricot.csv. To use
# your own data, read it here instead.
dat = pd.read_csv(os.path.join("data", "synthetic-tricot.csv"))

items = ["item_A", "item_B", "item_C"]
input = ["overall_pos", "overall_neg"]
check = "Check"

# 2. Build rankings and check the design ----------------------------------
rk = build_rankings(dat, items, input)

print("Valid rankings:", rk["n_valid"], "of", rk["n_rows"])
print("Participants per variety:")
print(rk["n_per_item"].to_string())

R = rk["rankings"]

check_connectivity(R)

# 3. Fit the Plackett-Luce model ------------------------------------------
mod = pl.PlackettLuce(R)

# model adequacy compared with a model where all varieties are equal
print(model_adequacy(mod).to_string(index=False, float_format="%.3g"))

# 4. Worth, intervals and probability of beating the check ----------------
wt = worth_table(mod, ref=check)

print(wt.to_string(index=False, float_format="%.2f"))

# 5. How stable is the order? ---------------------------------------------
tp = top_probability(R, k=3, nboot=200)

res = wt.merge(tp, on="item")
res = res.sort_values("log_worth", ascending=False).reset_index(drop=True)

print(res[["item", "log_worth", "lower", "upper", "p_beat_check",
           "p_first", "p_top_k"]].to_string(index=False, float_format="%.2f"))

# 6. Outputs --------------------------------------------------------------
res.to_csv(os.path.join("output", "variety-preference.csv"), index=False)

k = len(wt)
fig, ax = plt.subplots(figsize=(7, 5))
y = range(k)
ax.errorbar(wt["log_worth"][::-1], y,
            xerr=[(wt["log_worth"] - wt["lower"])[::-1],
                  (wt["upper"] - wt["log_worth"])[::-1]],
            fmt="o", color="black", capsize=0)
ax.axvline(0, linestyle="--", color="grey")
ax.set_yticks(list(y))
ax.set_yticklabels(wt["item"][::-1])
ax.set_xlabel(f"Log-worth relative to {check}")
fig.tight_layout()
fig.savefig(os.path.join("output", "log-worth.png"), dpi=200)
