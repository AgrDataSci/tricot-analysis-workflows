# Parity of the Python translation with the R workflow
#   python3 -m pytest tests/test_python_parity.py
#
# The R workflow is the source of truth. tests/make-reference.R writes its
# outputs to tests/reference/, and the R tests fail when those files no
# longer match the R code. This file checks that script/python/ gives the
# same numbers on the same data. Deterministic outputs must agree to 1e-6.
# The bootstrap in top_probability() uses NumPy draws, so it is checked by
# the same properties the R tests check, not number by number.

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
from functions import (build_rankings, check_connectivity, model_adequacy,
                       top_probability, worth_table)

ITEMS = ["item_A", "item_B", "item_C"]
INPUT = ["overall_pos", "overall_neg"]
TOL = 1e-6


def reference(name):
    return pd.read_csv(os.path.join(HERE, "reference", name + ".csv"))


@pytest.fixture(scope="module")
def dat():
    return pd.read_csv(os.path.join(ROOT, "data", "synthetic-tricot.csv"))


@pytest.fixture(scope="module")
def fit(dat):
    rk = build_rankings(dat, ITEMS, INPUT)
    mod = pl.PlackettLuce(rk["rankings"])
    return rk, mod


def test_rankings_match_r(fit):
    rk, _ = fit
    ref = reference("rankings")
    assert rk["n_valid"] == ref["n_valid"].iloc[0]
    assert rk["n_rows"] == ref["n_rows"].iloc[0]
    got = rk["n_per_item"].reindex(ref["item"]).to_numpy()
    np.testing.assert_array_equal(got, ref["n_per_item"].to_numpy())


def test_worth_table_matches_r(fit):
    _, mod = fit
    ref = reference("worth-table")
    got = worth_table(mod, ref="Check")
    assert got["item"].tolist() == ref["item"].tolist()
    for col in ["log_worth", "quasi_se", "lower", "upper", "worth",
                "p_beat_check"]:
        np.testing.assert_allclose(got[col], ref[col], atol=TOL, rtol=TOL,
                                   err_msg=col)


def test_model_adequacy_matches_r(fit):
    _, mod = fit
    ref = reference("model-adequacy")
    got = model_adequacy(mod)
    for col in ["loglik", "null_loglik", "mcfadden_r2", "deviance", "df"]:
        np.testing.assert_allclose(got[col], ref[col], atol=TOL, rtol=TOL,
                                   err_msg=col)
    # a p-value near 1e-81 is compared on the log scale
    np.testing.assert_allclose(np.log10(got["p_value"]),
                               np.log10(ref["p_value"]), atol=1e-4)


def test_top_probability_has_the_r_properties(fit):
    rk, mod = fit
    wt = worth_table(mod, ref="Check")
    tp = top_probability(rk["rankings"], k=3, nboot=50)
    assert tp["item"][tp["p_top_k"].idxmax()] == wt["item"].iloc[0]
    assert tp["p_first"].between(0, 1).all()
    assert tp["p_first"].sum() == pytest.approx(1)


def test_disconnected_rankings_are_flagged(dat):
    d = dat.head(200).copy()
    it = sorted(pd.unique(d[ITEMS].to_numpy().ravel()))
    rng = np.random.default_rng(1)
    half = np.arange(len(d)) < len(d) / 2
    d.loc[half, ITEMS] = [rng.choice(it[:5], 3, replace=False)
                          for _ in range(half.sum())]
    d.loc[~half, ITEMS] = [rng.choice(it[5:], 3, replace=False)
                           for _ in range((~half).sum())]
    R = build_rankings(d, ITEMS, INPUT)["rankings"]
    with pytest.warns(UserWarning, match="disconnected"):
        assert not check_connectivity(R)


def test_invalid_entries_are_dropped_and_counted(dat):
    d = dat.head(100).copy()
    d.loc[0:9, "overall_neg"] = d.loc[0:9, "overall_pos"].to_numpy()
    d.loc[10:14, "overall_pos"] = np.nan
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        x = build_rankings(d, ITEMS, INPUT)
    assert x["n_valid"] == 85
    assert len(x["rankings"]) == 85
