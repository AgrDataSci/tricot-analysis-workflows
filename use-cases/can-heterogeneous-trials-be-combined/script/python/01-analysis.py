# Can trials with different measurements and designs be combined?
# Python translation of script/01-analysis.R
#
# The R script is the source of truth. This file follows it step by step,
# for people and AI agents that cannot run R. tests/test_python_parity.py
# checks every step against the reference values the R workflow writes.
# Report results from this file as "Python translation of the R workflow,
# checked against R reference outputs".
#
# Status: tested against R on synthetic data
# Decision record: decisions/data-synthesis.md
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
import pyplackettluce as pl

sys.path.insert(0, os.path.join("script", "python"))
from functions import (choose_metric, climate_indices, evaluation_window,
                       evaluations_by_node, filter_network, first_cutpoint,
                       fit_synthesis_tree, goodness_of_fit, node_reliability,
                       rank_matrix, rank_within_units, resolve_ties,
                       screen_covariates, screen_trials, split_stability,
                       split_variables, worth_by_node)

os.makedirs("output", exist_ok=True)

# 1. Read data ------------------------------------------------------------
# The R workflow simulates the trials and their daily climate with
# set.seed(). NumPy cannot reproduce R's random numbers, so this script reads
# the same data, written by tests/make-reference.R with the climate rounded
# to two decimals. For real trials, fetch daily climate with
# environment-data, the environment layer of maniva.
obs = pd.read_csv(os.path.join("data", "synthetic-obs.csv"))
meta = pd.read_csv(os.path.join("data", "synthetic-meta.csv"))
cycles = pd.read_csv(os.path.join("data", "synthetic-cycles.csv"))
metrics = pd.read_csv(os.path.join("data", "metrics.csv"))
read = lambda n: pd.read_csv(os.path.join("data", f"synthetic-{n}.csv.gz"))
rain = read("rain")
temp = pc.ClimaArray.from_frames(read("tmax"), read("tmin"))

# 2. Screen the trials ----------------------------------------------------
screen = screen_trials(meta, obs, metrics["metric"], min_overlap=2)
print(screen.to_string(index=False))
included = screen["trial"][screen["include"]]
print("Trials included:", len(included), "of", len(screen))
obs = obs[obs["trial"].isin(included)].copy()
cycles = cycles[cycles["trial"].isin(included)]

# 3. One metric per trial, ranked within units ----------------------------
metric_per_trial = choose_metric(obs, ["dii", "yls", "ddt"])
print(metric_per_trial.to_string(index=False))
obs["metric"] = obs["trial"].map(dict(zip(metric_per_trial["trial"], metric_per_trial["metric"])))
obs["value"] = [obs[m].iloc[i] for i, m in enumerate(obs["metric"])]
obs["higher_is_better"] = obs["metric"].map(dict(zip(metrics["metric"], metrics["higher_is_better"])))
obs["unit"] = (obs["trial"] + "_c" + obs["cycle"].astype(str) + "_b" +
               obs["block"].map(lambda b: "mean" if pd.isna(b) else str(int(b))))

M = rank_matrix(rank_within_units(obs[["unit", "genotype", "value"]],
                                  obs["higher_is_better"].to_numpy()))
print("Rankings:", len(M), " genotypes:", M.shape[1])

ties = resolve_ties(M, method="keep_one")
print("Entries dropped to resolve ties:", ties["dropped"])

net = filter_network(ties["M"], min_presence=0.05)
M = net["M"]
print(net["removed"].to_string(index=False))
print("After filtering, rankings:", len(M), " genotypes:", M.shape[1])

# 4. Climate over each evaluation window ----------------------------------
cycles = evaluation_window(cycles)
ti = cycles["trial_index"].to_numpy() - 1
ci = climate_indices(rain.iloc[ti], pc.ClimaArray(temp.values[ti], temp.dates),
                     cycles["start"], cycles["span"])
ci["key"] = (cycles["trial"] + "_c" + cycles["cycle"].astype(str)).to_numpy()

units = pd.DataFrame({"unit": M.index, "key": [u.split("_b")[0] for u in M.index]})
covariates = ci.set_index("key").loc[units["key"]].reset_index(drop=True)

sc = screen_covariates(covariates, cor_cutoff=0.9)
covariates = sc["covariates"]
print("Covariates removed for near-zero variance:", ", ".join(sc["removed"]))
print(sc["correlated"].to_string(index=False))

# 5. Plackett-Luce tree on climate ----------------------------------------
tree = fit_synthesis_tree(M, covariates, alpha=0.05, bonferroni=True,
                          minsize_prop=0.35, npseudo=2)
print(tree)
print("Split variables:", ", ".join(split_variables(tree)))
print("First cut point:", first_cutpoint(tree))

stability = split_stability(M, covariates, B=100, v=0.8)
print(stability["frequency"].to_string(index=False))
print("Refits with no split:", stability["no_split"], "of 100")

worth = worth_by_node(tree, ref="Reference")
rel = node_reliability(tree, ref="Reference")
evals = evaluations_by_node(tree, M)
gof = goodness_of_fit(tree, M)
print(worth.to_string(index=False, float_format="%.2f"))
print(gof.to_string(index=False, float_format="%.3f"))

# 6. Outputs --------------------------------------------------------------
screen.to_csv(os.path.join("output", "trial-screening.csv"), index=False)
metric_per_trial.to_csv(os.path.join("output", "metric-per-trial.csv"), index=False)
M.rename_axis("unit").reset_index().to_csv(os.path.join("output", "rank-matrix.csv"), index=False)
net["removed"].to_csv(os.path.join("output", "genotypes-removed.csv"), index=False)
pd.concat([units, covariates], axis=1).to_csv(os.path.join("output", "climate-covariates.csv"), index=False)
worth.to_csv(os.path.join("output", "worth-by-node.csv"), index=False)
rel.to_csv(os.path.join("output", "reliability-by-node.csv"), index=False)
evals.to_csv(os.path.join("output", "evaluations-by-node.csv"), index=False)
stability["frequency"].to_csv(os.path.join("output", "split-stability.csv"), index=False)
stability["cutpoints"].to_csv(os.path.join("output", "split-cutpoints.csv"), index=False)
gof.to_csv(os.path.join("output", "goodness-of-fit.csv"), index=False)

nodes = [c for c in worth.columns if c.startswith("node_")]
w = worth.sort_values(nodes[0]).reset_index(drop=True)
e = evals.set_index("genotype").loc[w["genotype"]]
fig, axes = plt.subplots(1, len(nodes), figsize=(5 * len(nodes), 10), sharey=True, squeeze=False)
for ax, nd in zip(axes[0], nodes):
    n = e[nd].to_numpy()
    ax.scatter(w[nd], np.arange(len(w)), s=10 + 60 * n / max(n.max(), 1),
               c=np.where(n == 0, "0.7", "0.15"))
    ax.axvline(0, linestyle="--", color="grey")
    ax.set_xlabel("log worth against the reference")
    ax.set_title(nd)
axes[0][0].set_yticks(np.arange(len(w)))
axes[0][0].set_yticklabels(w["genotype"], fontsize=7)
fig.tight_layout()
fig.savefig(os.path.join("output", "worth-by-node.png"), dpi=150)
