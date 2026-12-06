# Parity of the Python translation with the R workflow
#   python3 -m pytest tests/test_python_parity.py
#
# The R workflow is the source of truth. tests/make-reference.R writes the
# synthetic trials, their daily climate, the random draws of the workflow
# and the R outputs, to data/ and tests/reference/. The R tests fail when
# those files no longer match the R code. This file runs the Python
# translation of the whole synthesis on the same data and draws, and checks
# every step against R.

import os
import sys
import warnings

import numpy as np
import pandas as pd
import pytest

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(HERE)
sys.path.insert(0, os.path.join(ROOT, "script", "python"))

import pyclimatrends as pc
from functions import (choose_metric, climate_indices, evaluation_window,
                       evaluations_by_node, filter_network, first_cutpoint,
                       fit_synthesis_tree, goodness_of_fit, node_reliability,
                       rank_matrix, rank_within_units, resolve_ties,
                       screen_covariates, screen_trials, split_stability,
                       split_variables, worth_by_node)

TOL = 1e-6


def reference(name):
    return pd.read_csv(os.path.join(HERE, "reference", name + ".csv"),
                       keep_default_na=False, na_values=["NA"])


def read(name):
    return pd.read_csv(os.path.join(ROOT, "data", name))


def close(got, ref, tol=TOL):
    assert len(got) == len(ref), (len(got), len(ref))
    for c in ref.columns:
        g, r = got[c], ref[c]
        if pd.api.types.is_numeric_dtype(r) and not pd.api.types.is_bool_dtype(r):
            np.testing.assert_allclose(g.to_numpy(dtype=float), r.to_numpy(dtype=float),
                                       atol=tol, rtol=tol, err_msg=c, equal_nan=True)
        else:
            assert g.astype(str).tolist() == r.astype(str).tolist(), c


@pytest.fixture(scope="module")
def run():
    obs = read("synthetic-obs.csv")
    meta = read("synthetic-meta.csv")
    cycles = read("synthetic-cycles.csv")
    metrics = read("metrics.csv")
    rain = pd.read_csv(os.path.join(ROOT, "data", "synthetic-rain.csv.gz"))
    temp = pc.ClimaArray.from_frames(pd.read_csv(os.path.join(ROOT, "data", "synthetic-tmax.csv.gz")),
                                     pd.read_csv(os.path.join(ROOT, "data", "synthetic-tmin.csv.gz")))
    picks = pd.read_csv(os.path.join(HERE, "reference", "draws-picks.csv.gz"))["pick"].to_numpy() - 1
    stab = pd.read_csv(os.path.join(HERE, "reference", "draws-stability.csv.gz")).to_numpy() - 1

    out = {}
    out["screen"] = screen = screen_trials(meta, obs, metrics["metric"], min_overlap=2)
    included = screen["trial"][screen["include"]]
    obs = obs[obs["trial"].isin(included)].copy()
    cycles = cycles[cycles["trial"].isin(included)]
    out["metric-per-trial"] = mpt = choose_metric(obs, ["dii", "yls", "ddt"])
    obs["metric"] = obs["trial"].map(dict(zip(mpt["trial"], mpt["metric"])))
    obs["value"] = [obs[m].iloc[i] for i, m in enumerate(obs["metric"])]
    obs["higher_is_better"] = obs["metric"].map(dict(zip(metrics["metric"], metrics["higher_is_better"])))
    obs["unit"] = (obs["trial"] + "_c" + obs["cycle"].astype(str) + "_b" +
                   obs["block"].map(lambda b: "mean" if pd.isna(b) else str(int(b))))
    M0 = rank_matrix(rank_within_units(obs[["unit", "genotype", "value"]],
                                       obs["higher_is_better"].to_numpy()))
    ties = resolve_ties(M0, "keep_one", picks=picks)
    out["ties"] = pd.DataFrame({"dropped": [ties["dropped"]]})
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        net = filter_network(ties["M"], min_presence=0.05)
    M = net["M"]
    out["rank-matrix"] = M.rename_axis("unit").reset_index()
    out["removed"] = net["removed"]
    cycles = evaluation_window(cycles)
    out["windows"] = pd.DataFrame({"trial": cycles["trial"], "cycle": cycles["cycle"],
                                   "start": cycles["start"].dt.strftime("%Y-%m-%d"),
                                   "span": cycles["span"]})
    ti = cycles["trial_index"].to_numpy() - 1
    ci = climate_indices(rain.iloc[ti], pc.ClimaArray(temp.values[ti], temp.dates),
                         cycles["start"], cycles["span"])
    ci["key"] = (cycles["trial"] + "_c" + cycles["cycle"].astype(str)).to_numpy()
    out["indices"] = ci
    key = [u.split("_b")[0] for u in M.index]
    cov = ci.set_index("key").loc[key].reset_index(drop=True)
    sc = screen_covariates(cov, cor_cutoff=0.9)
    out["covariates-kept"] = pd.DataFrame({"variable": list(sc["covariates"].columns)})
    out["correlated"] = sc["correlated"]
    tree = fit_synthesis_tree(M, sc["covariates"])
    out["tree"] = pd.DataFrame({"split": [";".join(split_variables(tree))],
                                "cutpoint": [first_cutpoint(tree)]})
    out["worth"] = worth_by_node(tree, ref="Reference")
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        out["reliability"] = node_reliability(tree, ref="Reference")
    out["evaluations"] = evaluations_by_node(tree, M)
    out["fit"] = goodness_of_fit(tree, M)
    st = split_stability(M, sc["covariates"], draws=stab)
    out["stability"] = st["frequency"]
    out["stability-cuts"] = st["cutpoints"]
    return out


@pytest.mark.parametrize("name", ["screen", "metric-per-trial", "ties", "rank-matrix",
                                  "removed", "windows", "indices", "covariates-kept",
                                  "correlated", "tree", "evaluations", "stability",
                                  "stability-cuts"])
def test_step_matches_r(run, name):
    close(run[name], reference(name))


@pytest.mark.parametrize("name", ["worth", "reliability", "fit"])
def test_tree_estimates_match_r(run, name):
    close(run[name], reference(name), tol=1e-5)
