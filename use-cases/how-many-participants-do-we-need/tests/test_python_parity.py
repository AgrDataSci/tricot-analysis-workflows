# Parity of the Python translation with the R workflow
#   python3 -m pytest tests/test_python_parity.py
#
# The R workflow is the source of truth. tests/make-reference.R writes its
# outputs, the rankings design_curve() simulates and the subsamples
# naive_subsample_agreement() draws, to tests/reference/. The R tests fail
# when those files no longer match the R code. This file checks that
# script/python/ gives the same numbers on the same data and draws.

import os
import sys
import warnings

import numpy as np
import pandas as pd
import pytest

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(HERE)
sys.path.insert(0, os.path.join(ROOT, "script", "python"))

import pyplackettluce as pl
from functions import (build_rankings, design_curve, n_for_target,
                       naive_subsample_agreement, simulate_tricot_rankings)

TOL = 1e-6


def reference(name):
    return pd.read_csv(os.path.join(HERE, "reference", name + ".csv"))


@pytest.fixture(scope="module")
def fit():
    dat = pd.read_csv(os.path.join(ROOT, "data", "synthetic-tricot.csv"))
    answered = dat["overall_pos"].notna() & dat["overall_neg"].notna()
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        R = build_rankings(dat[answered])
    truth = pd.Series(pl.coef(pl.PlackettLuce(R), log=True))
    truth = truth[~truth.index.str.startswith("tie")]
    return R, truth


def test_truth_matches_r(fit):
    _, truth = fit
    ref = reference("truth")
    np.testing.assert_allclose(truth[ref["item"]], ref["logworth"], atol=TOL)


def test_design_curve_matches_r(fit):
    _, truth = fit
    s = pd.read_csv(os.path.join(HERE, "reference", "draws-samples.csv.gz"))
    items = [c for c in s.columns if c not in ("n", "sim")]
    samples = {n: [pl.as_rankings(g[items].to_numpy(), items=items)
                   for _, g in d.groupby("sim")]
               for n, d in s.groupby("n")}
    ref = reference("design-curve")
    got = design_curve(truth, sizes=ref["n"].tolist(), top=3, samples=samples)
    for c in ref.columns:
        np.testing.assert_allclose(got[c], ref[c], atol=TOL, err_msg=c)
    for _, r in reference("n-for-target").iterrows():
        n = n_for_target(got, r["target"], "p_winner")
        assert (n is None and np.isnan(r["n"])) or n == r["n"]


def test_naive_subsample_matches_r(fit):
    R, _ = fit
    d = pd.read_csv(os.path.join(HERE, "reference", "draws-subs.csv.gz"))
    draws = {n: [g["row"].to_numpy() - 1 for _, g in x.groupby("sim")]
             for n, x in d.groupby("n")}
    ref = reference("naive")
    got = naive_subsample_agreement(R, ref["n"].tolist(), draws=draws)
    np.testing.assert_allclose(got, ref["tau"], atol=TOL)


def test_simulated_rankings_are_tricot():
    R = simulate_tricot_rankings({"a": 0, "b": 1, "c": -1, "d": 0.5, "e": 0.2}, 40,
                                 rng=np.random.default_rng(1))
    m = np.asarray(R.as_matrix())
    assert ((m > 0).sum(axis=1) == 3).all()
    assert all(sorted(r[r > 0]) == [1, 2, 3] for r in m)


def test_more_participants_give_a_more_accurate_ranking():
    lw = pd.Series(np.linspace(1, -1, 8), index=[f"i{i}" for i in range(1, 9)])
    c = design_curve(lw, sizes=[15, 300], nsim=30, seed=3)
    assert c["tau"][1] > c["tau"][0] and c["tau"][1] > 0.6
