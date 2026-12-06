# Are rankings repeatable within segments?
# Python translation of script/01-analysis.R
#
# The R script is the source of truth. This file follows it step by step,
# for people and AI agents that cannot run R. tests/test_python_parity.py
# checks it against the reference values the R workflow writes. Report
# results from this file as "Python translation of the R workflow, checked
# against R reference outputs". Every resampling step uses NumPy draws here,
# so those values differ from R within sampling error.
#
# Status: draft, tested against R on synthetic data
# Decision record: decisions/repeatability.md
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
from functions import (as_ordered, benchmark_reliability, build_segments,
                       climate_indices, cv_gain, envirotypes, equal_n,
                       individual_fit, repeatability_curve, screen_indices,
                       segment_test)

os.makedirs("output", exist_ok=True)
rng = np.random.default_rng(2026)

# 1. Read data ------------------------------------------------------------
# The R workflow simulates the rankings with set.seed(). NumPy cannot
# reproduce R's random numbers, so this script reads the same rankings,
# written by tests/make-reference.R. To use your own data, read it here
# instead, one row per participant with the three items, best and worst.
dat = pd.read_csv(os.path.join("data", "synthetic-concept-rankings.csv"))
ord = as_ordered(dat)
dat = dat.iloc[ord.rows].reset_index(drop=True)
print("Participants:", len(dat), "| dropped:", ord.dropped, "| items:", len(ord.levels))

# 2. Repeatability against sample size ------------------------------------
curve = repeatability_curve(ord, sizes=(50, 100, 200, 400, 800))
print(curve.to_string(index=False, float_format="%.3f"))
print(individual_fit(ord, dat["segment"]).to_string(index=False, float_format="%.3f"))

# 3. Fair test of the segments --------------------------------------------
tests = pd.concat([segment_test(ord, dat["segment"]).assign(segmentation="segment"),
                   segment_test(ord, dat["noise"]).assign(segmentation="noise")],
                  ignore_index=True)
print(tests.to_string(index=False, float_format="%.3f"))

cv = pd.concat([cv_gain(ord, dat["segment"]).assign(segmentation="segment"),
                cv_gain(ord, dat["noise"]).assign(segmentation="noise")], ignore_index=True)
print(cv.to_string(index=False, float_format="%.3f"))

eq = equal_n(ord, dat["segment"], m=200)
print(eq.to_string(index=False, float_format="%.3f"))

rel = benchmark_reliability(ord, ref="C4", segment=dat["segment"])

# 4. Segments from household covariates -----------------------------------
# simulated covariates, drawn with NumPy, in the same way as the R workflow
market = (dat["segment"] == "market").to_numpy()
cov = pd.DataFrame({"sold": np.where(market, 70, 15) + rng.normal(0, 10, len(dat)),
                    "land": rng.lognormal(np.where(market, 1.2, 0.2), 0.4)})
hh = build_segments(cov, k=2, log=["land"])
print(hh["profile"].to_string(index=False))
print("stability of the household segments:", round(hh["stability"], 2))
print(segment_test(ord, hh["segment"]).to_string(index=False, float_format="%.3f"))

# 5. Envirotypes ----------------------------------------------------------
# daily climate of 12 points in a wet and a dry zone, written by
# tests/make-reference.R (the R workflow simulates 40). For real points,
# fetch daily climate with environment-data, the environment layer of maniva
rain = pd.read_csv(os.path.join("data", "synthetic-rain.csv.gz"))
temp = pd.read_csv(os.path.join("data", "synthetic-temperature.csv.gz"))
indices = climate_indices(rain, temp)
print(screen_indices(indices)["cv"])
env = envirotypes(indices, k=2)
print(env["profile"].to_string(index=False))
print("stability of the envirotypes:", round(env["stability"], 2))
dat["point"] = rng.choice(indices["id"].to_numpy(), len(dat))
print(segment_test(ord, env["envirotype"][dat["point"]].to_numpy()).to_string(index=False, float_format="%.3f"))

# 6. Outputs --------------------------------------------------------------
curve.to_csv(os.path.join("output", "repeatability-curve.csv"), index=False)
tests.to_csv(os.path.join("output", "segment-tests.csv"), index=False)
eq.to_csv(os.path.join("output", "equal-n.csv"), index=False)
rel.to_csv(os.path.join("output", "reliability-reference.csv"), index=False)

fig, ax = plt.subplots(figsize=(7, 5))
ax.plot(curve["n"], curve["repeatability"], "o-", color="black")
ax.vlines(curve["n"], curve["lower"], curve["upper"], color="black")
ax.set_xscale("log")
ax.set_ylim(0, 1)
ax.axhline(0.8, linestyle=":", color="grey")
ax.set_xlabel("Participants")
ax.set_ylabel("Repeatability of the item means")
fig.tight_layout()
fig.savefig(os.path.join("output", "repeatability-curve.png"), dpi=200)
