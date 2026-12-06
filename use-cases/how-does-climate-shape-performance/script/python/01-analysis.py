# How do climate and environment shape variety performance?
# Python translation of script/01-analysis.R
#
# The R script is the source of truth. This file follows it step by step,
# for people and AI agents that cannot run R. tests/test_python_parity.py
# checks it against the reference values the R workflow writes. Report
# results from this file as "Python translation of the R workflow, checked
# against R reference outputs".
#
# Status: tested against R on synthetic data
# Decision record: decisions/climate-environment.md
#
# Run from the use-case folder with  python3 script/python/01-analysis.py

import os
import sys

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np
import pandas as pd

import pyclimatrends as pc
import pygosset as pg

sys.path.insert(0, os.path.join("script", "python"))
from functions import (climate_indices, extrapolation_check, fit_climate_tree,
                       phenology_window, split_variables, window_sensitivity)

os.makedirs("output", exist_ok=True)

# 1. Read data ------------------------------------------------------------
# The R workflow simulates the trial and its daily climate with set.seed().
# NumPy cannot reproduce R's random numbers, so this script reads the same
# data, written by tests/make-reference.R with the climate rounded to two
# decimals. For real sites, fetch daily climate with environment-data, the
# environment layer of maniva, and read it with
# pyclimatrends.from_environment_data().
dat = pd.read_csv(os.path.join("data", "synthetic-trial.csv"))
read = lambda n: pd.read_csv(os.path.join("data", f"synthetic-{n}.csv.gz"))
temp = pc.ClimaArray.from_frames(read("tmax"), read("tmin"))
rain = read("rain")
planting = pd.to_datetime(dat["planting"]).dt.date.to_numpy()

R = pg.rank_tricot(dat, ["item_A", "item_B", "item_C"],
                   ["overall_pos", "overall_neg"], validate_rankings=True)

# 2. Climate window from phenology -----------------------------------------
# base temperature and degree days to flowering must come from a documented
# source for this crop and these varieties. These values are for the
# synthetic crop only
window = phenology_window(temp, planting, tbase=10, degree_days=900)
print(pd.Series(window).describe())

# 3. Climate indices over the window --------------------------------------
ci = climate_indices(temp, rain, planting, window)
print(ci.describe())

# 4. Plackett-Luce tree ---------------------------------------------------
keep = ci.notna().all(axis=1).to_numpy()
tree = fit_climate_tree(R[keep], ci[keep])
print(tree)
print("Split variables:", ", ".join(split_variables(tree)))

nodes = tree.nodeids(terminal=True)
worth = tree.coef(ref="Check", log=True).T
worth.columns = [f"node_{i}" for i in nodes]
print(worth.round(2))

# 5. Sensitivity to the window --------------------------------------------
windows = {"gdd_to_flowering": window,
           "fixed_30_days": np.repeat(30, len(dat)),
           "fixed_90_days": np.repeat(90, len(dat))}
ws = window_sensitivity(R, windows, temp, rain, planting)
print(ws.to_string(index=False))

# 6. Where can the results be applied? ------------------------------------
q = lambda p: ci[keep].quantile(p)
target = pd.DataFrame([q(0.5), q(0.75), q(0.5), q(0.5)],
                      index=["typical", "warm", "hotter", "wetter"])
target.loc["hotter", "maxDT"] = ci["maxDT"].max() + 3
target.loc["wetter", "Rtotal"] = 3 * ci["Rtotal"].max()
ex = extrapolation_check(ci[keep], target)
print(ex.to_string(float_format="%.3g"))

# 7. Outputs --------------------------------------------------------------
dat[["id", "planting"]].assign(window=window).join(ci).to_csv(
    os.path.join("output", "climate-indices.csv"), index=False)
worth.rename_axis("item").reset_index().to_csv(
    os.path.join("output", "worth-by-node.csv"), index=False)
ws.to_csv(os.path.join("output", "window-sensitivity.csv"), index=False)
ex.to_csv(os.path.join("output", "extrapolation-check.csv"), index=False)

tree.plot()
plt.gcf().savefig(os.path.join("output", "climate-tree.png"), dpi=150)
