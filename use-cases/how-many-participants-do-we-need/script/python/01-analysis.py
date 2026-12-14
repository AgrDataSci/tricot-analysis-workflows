# How many participants do we need? Is the response rate enough?
# Python translation of script/01-analysis.R
#
# The R script is the source of truth. This file follows it step by step,
# for people and AI agents that cannot run R. tests/test_python_parity.py
# checks it against the reference values the R workflow writes. Report
# results from this file as "Python translation of the R workflow, checked
# against R reference outputs". The design curve is a simulation, so with
# NumPy draws its values differ from R within Monte Carlo error.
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
import numpy as np
import pandas as pd

import pyplackettluce as pl

sys.path.insert(0, os.path.join("script", "python"))
from functions import (build_rankings, design_curve, n_for_target,
                       naive_subsample_agreement)

os.makedirs("output", exist_ok=True)

# 1. Read data ------------------------------------------------------------
# The R workflow simulates the data with set.seed(). NumPy cannot reproduce
# R's random numbers, so this script reads the same data, written by
# tests/make-reference.R. To use your own data, read it here instead.
dat = pd.read_csv(os.path.join("data", "synthetic-tricot.csv"))

n_registered = len(dat)
answered = dat["overall_pos"].notna() & dat["overall_neg"].notna()
n_now = int(answered.sum())
print("Registered:", n_registered, " answered:", n_now)

# 2. Worth from the answers so far, used as the plausible truth ------------
R = build_rankings(dat[answered])
truth = pd.Series(pl.coef(pl.PlackettLuce(R), log=True))
truth = truth[~truth.index.str.startswith("tie")]
print(truth.sort_values(ascending=False).round(2))

# 3. Design curve ---------------------------------------------------------
sizes = sorted({round(n_now / 2), n_now, 50, n_registered, 150, 250})
curve = design_curve(truth, sizes=sizes, nsim=100, top=3)
print(curve.to_string(index=False, float_format="%.2f"))

p = lambda n: round(100 * curve.loc[curve["n"] == n, "p_winner"].iloc[0])
print(f"\nWith {n_now} answers, chance of finding the best item: {p(n_now)} %")
print(f"If all {n_registered} registered answered: {p(n_registered)} %")
print("Participants needed for an 80% chance of finding the best item:",
      n_for_target(curve, 0.8, "p_winner"))

# 4. Why not subsample the answers we have --------------------------------
sub_sizes = [round(n_now / 2), round(0.8 * n_now), n_now - 1]
naive = naive_subsample_agreement(R, sub_sizes, nsim=50)
print(pd.DataFrame({"n": sub_sizes,
                    "naive_subsample_tau": np.round(naive, 2),
                    "simulated_tau": np.round(np.interp(sub_sizes, curve["n"], curve["tau"]), 2)}
                   ).to_string(index=False))

# 5. Outputs --------------------------------------------------------------
curve.to_csv(os.path.join("output", "design-curve.csv"), index=False)

# Okabe-Ito blue and orange, colour-blind safe, as in the R workflow
fig, ax = plt.subplots(figsize=(8, 5))
ax.fill_between(curve["n"], curve["tau_lower"], curve["tau_upper"],
                color="#0072B2", alpha=0.15, linewidth=0)
ax.plot(curve["n"], curve["tau"], "o-", color="#0072B2", lw=2,
        label="Kendall tau with the true order")
ax.plot(curve["n"], curve["p_winner"], "s-", color="#E69F00", lw=2,
        label="Chance of finding the best item")
for v in (n_now, n_registered):
    ax.axvline(v, linestyle=":", color="grey")
ax.set_ylim(0, 1)
ax.set_xlabel("Participants who answer")
ax.set_ylabel("Share or correlation")
ax.legend(loc="lower right", frameon=False)
fig.tight_layout()
fig.savefig(os.path.join("output", "design-curve.png"), dpi=200)
