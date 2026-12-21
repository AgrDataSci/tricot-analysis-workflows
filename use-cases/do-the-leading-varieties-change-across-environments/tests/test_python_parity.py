# Parity of the Python translation with the R workflow
#   python3 -m pytest tests/test_python_parity.py
#
# The R workflow is the source of truth. tests/make-reference.R writes its
# outputs, and the permutations and simulated rankings R draws, to
# tests/reference/. The R tests fail when those files no longer match the R
# code. This file checks that script/python/ gives the same numbers on the
# same data and the same draws.

import os
import sys

import numpy as np
import pandas as pd
import pytest

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(HERE)
sys.path.insert(0, os.path.join(ROOT, "script", "python"))

import pyplackettluce as pl  # noqa: E402

from functions import (all_varieties_test, build_rankings, leaders,  # noqa: E402
                       leaders_by_environment, power_summary, power_top_set,
                       rank_matrix, top_set, top_set_test,
                       top_set_tree)
from functions import tested_everywhere as everywhere  # noqa: E402  (a name pytest would collect)

TOL = 1e-6


def ref(name, **kw):
    return pd.read_csv(os.path.join(HERE, "reference", name), **kw)


def draws(name):
    # R indices are 1-based
    return ref(name).to_numpy(dtype=int) - 1


@pytest.fixture(scope="module")
def setup():
    dat = ref("data-rankings.csv.gz")
    P = ref("data-participants.csv")
    env = dict(zip(P["id"], P["environment"]))
    ov = build_rankings(dat, ["overall"])
    al = build_rankings(dat)
    sets = ref("sets.csv")
    s = {k: list(v["item"]) for k, v in sets.groupby("set", sort=False)}
    return dict(dat=dat, P=P, env=env, ov=ov, al=al, sets=s,
                trial=dict(zip(P["id"], P["trial"])),
                env_ov=np.array([env[i] for i in ov["id"]]))


def close(a, b):
    np.testing.assert_allclose(np.asarray(a, dtype=float), np.asarray(b, dtype=float),
                               rtol=TOL, atol=TOL)


def test_top_sets(setup):
    R, env = setup["ov"]["rankings"], setup["env_ov"]
    cand = everywhere(R, env)
    assert cand == setup["sets"]["candidates"]
    assert top_set(R, cand, 2) == setup["sets"]["first 2"]
    assert top_set(R, cand, 3) == setup["sets"]["first 3"]
    assert leaders(R, env, cand) == setup["sets"]["leaders"]


def test_tests(setup):
    ov, al, env, s = setup["ov"], setup["al"], setup["env"], setup["sets"]
    pf, ps = draws("draws-perm-free.csv.gz"), draws("draws-perm-strat.csv.gz")
    got = pd.concat([
        top_set_test(ov["rankings"], ov["id"], env, top=s["first 2"], perms=pf),
        top_set_test(ov["rankings"], ov["id"], env, top=s["first 3"], perms=pf),
        top_set_test(ov["rankings"], ov["id"], env, top=None, perms=pf),
        all_varieties_test(ov["rankings"], ov["id"], env, perms=pf),
        top_set_test(al["rankings"], al["id"], env, top=s["first 2"], perms=ps),
        top_set_test(ov["rankings"], ov["id"], setup["trial"], top=None, perms=pf),
        all_varieties_test(ov["rankings"], ov["id"], setup["trial"], perms=pf)],
        ignore_index=True)
    exp = ref("tests.csv", keep_default_na=False)
    assert list(got["rule"]) == list(exp["rule"])
    assert list(got["top_set"]) == list(exp["top_set"])
    for c in ["n_participants", "n_rankings", "df", "nperm"]:
        assert list(got[c].astype(int)) == list(exp[c].astype(int))
    for c in ["deviance", "p_chisq", "p_permutation"]:
        close(got[c], exp[c])


def test_leaders_by_environment(setup):
    out = leaders_by_environment(setup["ov"]["rankings"], setup["env_ov"], setup["sets"]["first 3"])
    w, p = ref("leaders-worth.csv"), ref("leaders-pairs.csv")
    assert list(out["worth"]["item"]) == list(w["item"])
    assert list(out["worth"]["rank"]) == list(w["rank"])
    close(out["worth"]["log_worth"], w["log_worth"])
    assert list(out["pairs"]["item_a"]) == list(p["item_a"])
    close(out["pairs"]["p_a_over_b"], p["p_a_over_b"])


def test_trees(setup):
    al, P = setup["al"], setup["P"]
    ids = list(pd.unique(al["id"]))
    cov = P.set_index("id").loc[ids, ["rainfall", "farm_size"]].reset_index(drop=True)
    # the port ignores parm, so only the tree over all varieties is translated
    with pytest.raises(NotImplementedError):
        top_set_tree(al["rankings"], al["id"], cov, top=setup["sets"]["first 2"], ref="Check")
    got = top_set_tree(al["rankings"], al["id"], cov, ref="Check")["summary"]
    exp = ref("trees.csv")
    exp = exp[exp["tests_on"] == "all varieties"].reset_index(drop=True)
    for c in ["tests_on", "first_split", "lowest_p_variable"]:
        assert list(got[c]) == list(exp[c])
    assert list(got["terminal_nodes"]) == list(exp["terminal_nodes"])
    close(got["lowest_p"], exp["lowest_p"])


def test_power(setup):
    sims_long = ref("draws-simulated.csv.gz")
    items = [c for c in sims_long.columns if c not in ("simulation", "row")]
    sims = [pl.as_rankings(g[items].reset_index(drop=True))
            for _, g in sims_long.groupby("simulation", sort=True)]
    got = power_top_set(setup["ov"]["rankings"], setup["env_ov"], k_true=2, tau=0.5,
                        simulated=sims)
    exp = ref("power.csv")
    for c in [c for c in exp.columns if c.startswith("p_")]:
        close(got[c], exp[c])
    gs, es = power_summary(got), ref("power-summary.csv")
    for c in es.columns:
        close(gs[c], es[c])


def test_rank_matrix_round_trip(setup):
    R = setup["ov"]["rankings"]
    m = rank_matrix(R)
    assert (m.to_numpy() > 0).sum(axis=1).min() >= 2
