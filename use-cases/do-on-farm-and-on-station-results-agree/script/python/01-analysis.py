# Do on-farm and on-station results agree?
# Python translation of script/01-analysis.R
#
# The R script is the source of truth. This file follows it step by step,
# for people and AI agents that cannot run R. tests/test_python_parity.py
# checks it against the reference values the R workflow writes. Report
# results from this file as "Python translation of the R workflow, checked
# against R reference outputs". The station model is fitted with lmm.py, a
# REML fit of the same model as lme4, checked against lme4 to 1e-4.
#
# Status: tested against R on synthetic data
# Decision record: decisions/genetic-gain.md
#
# Run from the use-case folder with  python3 script/python/01-analysis.py

import os
import sys

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import pandas as pd

import pygosset as pg

sys.path.insert(0, os.path.join("script", "python"))
from functions import (agreement, on_farm_reliability, on_farm_worth,
                       station_heritability)

os.makedirs("output", exist_ok=True)

# 1. Read data ------------------------------------------------------------
# The R workflow simulates both trials with set.seed(). NumPy cannot
# reproduce R's random numbers, so this script reads the same data, written
# by tests/make-reference.R. To use your own data, read it here instead, and
# harmonize genotype names across the two trials first.
station = pd.read_csv(os.path.join("data", "synthetic-station.csv"))
farm = pd.read_csv(os.path.join("data", "synthetic-farm.csv"))

R = pg.rank_tricot(farm, ["item_A", "item_B", "item_C"],
                   ["overall_pos", "overall_neg"], validate_rankings=True)

# 2. Station, variance components and heritability ------------------------
st = station_heritability(station)
print(st["components"].to_string(index=False, float_format="%.3g"))
print("Entry-mean H2 on station:", round(st["H2"], 2))

# 3. On farm, worth and split-half reliability ----------------------------
wf = on_farm_worth(R)
rel = on_farm_reliability(R, nsplit=50)
print(rel.to_string(index=False, float_format="%.3g"))

# 4. Agreement ------------------------------------------------------------
ag = agreement(st["blup"], wf, top=5)
print(ag["summary"].to_string(index=False, float_format="%.2f"))
print(ag["table"].to_string(index=False, float_format="%.2f"))

# 5. Outputs --------------------------------------------------------------
st["components"].to_csv(os.path.join("output", "station-variance-components.csv"), index=False)
ag["table"].to_csv(os.path.join("output", "station-vs-farm.csv"), index=False)
pd.concat([ag["summary"], pd.DataFrame({"H2_station": [st["H2"]]}), rel], axis=1).to_csv(
    os.path.join("output", "agreement-summary.csv"), index=False)

fig, ax = plt.subplots(figsize=(6, 6))
t = ag["table"]
ax.scatter(t["blup"], t["log_worth"], color="black")
for _, r in t.iterrows():
    ax.annotate(r["genotype"], (r["blup"], r["log_worth"]), fontsize=7,
                xytext=(0, 4), textcoords="offset points", ha="center")
ax.set_xlabel("Station yield BLUP")
ax.set_ylabel("On-farm log-worth")
fig.tight_layout()
fig.savefig(os.path.join("output", "station-vs-farm.png"), dpi=200)
