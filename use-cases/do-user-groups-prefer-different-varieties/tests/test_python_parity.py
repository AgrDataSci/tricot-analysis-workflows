# Parity of the Python translation with the R workflow
#   python3 -m pytest tests/test_python_parity.py
#
# The R workflow is the source of truth. tests/make-reference.R writes its
# outputs, and the resamples and permutations R draws, to tests/reference/.
# The R tests fail when those files no longer match the R code. This file
# checks that script/python/ gives the same numbers on the same data and the
# same draws. cluster_varsel() (VarSelLCM) is R only, so its labels are read
# from the reference and the steps after it are checked on them.

import os
import sys
import warnings

import numpy as np
import pandas as pd
import pytest

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(HERE)
sys.path.insert(0, os.path.join(ROOT, "script", "python"))

from functions import (adjusted_rand, agreement_between_groups, balanced_ranking,
                       build_rankings, cluster_profile, cluster_search,
                       cluster_varsel, confounding_check, daisy, famd_scores,
                       group_eligibility, pairwise_heterogeneity, pam,
                       preference_heterogeneity, stratified_heterogeneity,
                       variable_influence, worth_by_group, worth_with_intervals)

ITEMS = ["item_A", "item_B", "item_C"]
INPUT = ["overall_pos", "overall_neg"]
TOL = 1e-6


def reference(name):
    return pd.read_csv(os.path.join(HERE, "reference", name + ".csv"))


def draws(name):
    # R indices are 1-based
    return pd.read_csv(os.path.join(HERE, "reference", f"draws-{name}.csv.gz"))


def close(got, ref, cols, err=""):
    for c in cols:
        np.testing.assert_allclose(np.asarray(got[c], dtype=float),
                                   np.asarray(ref[c], dtype=float),
                                   atol=TOL, rtol=TOL, err_msg=f"{err} {c}")


def covariates(d):
    X = d[["farm_size", "share_sold", "market_distance", "household_head"]].copy()
    X["farm_size"] = np.log(X["farm_size"])
    X["market_distance"] = np.log(X["market_distance"])
    return X.reset_index(drop=True)


@pytest.fixture(scope="module")
def part_a():
    d = pd.read_csv(os.path.join(ROOT, "data", "synthetic-known-groups.csv"))
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        rk = build_rankings(d, ITEMS, INPUT)
    return d[rk["valid"]].reset_index(drop=True), rk["rankings"]


@pytest.fixture(scope="module")
def part_b():
    d = pd.read_csv(os.path.join(ROOT, "data", "synthetic-tricot.csv"))
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        rk = build_rankings(d, ITEMS, INPUT)
    labels = reference("varsel-labels")["label"].to_numpy()
    return d[rk["valid"]].reset_index(drop=True), rk["rankings"], labels


# Part A, predefined groups ------------------------------------------------

def test_eligibility_and_confounding_match_r(part_a):
    d, _ = part_a
    ref = reference("eligibility")
    got = group_eligibility(d["gender"], min_n=20)
    assert got["group"].tolist() == ref["group"].tolist()
    close(got, ref, ["n", "share"])
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        cc = confounding_check(d["gender"], d["site"])
    ref = reference("confounding")
    assert cc["cramers_v"] == pytest.approx(ref["cramers_v"].iloc[0], abs=TOL)
    for _, r in ref.iterrows():
        assert cc["counts"].loc[r["group"], r["stratum"]] == r["Freq"]


def test_heterogeneity_tests_match_r(part_a):
    d, R = part_a
    ref = reference("heterogeneity-a")
    naive = preference_heterogeneity(R, d["gender"].to_numpy(),
                                     perms=draws("perm-a").to_numpy() - 1)
    strat = stratified_heterogeneity(R, d["gender"], d["site"],
                                     perms=draws("strat-a").to_numpy() - 1)
    got = pd.concat([naive, strat[naive.columns]], ignore_index=True)
    close(got, ref, ["deviance", "df", "p_permutation"])
    np.testing.assert_allclose(np.log10(got["p_chisq"]), np.log10(ref["p_chisq"]), atol=1e-4)


def test_worth_agreement_and_balance_match_r(part_a):
    d, R = part_a
    ref = reference("worth-with-intervals")
    got = worth_with_intervals(R, d["gender"], ref="Check")
    assert got["item"].tolist() == ref["item"].tolist()
    close(got, ref, ["n", "estimate", "quasi_se", "lower", "upper", "n_ranked"])
    close(agreement_between_groups(R, d["gender"]), reference("agreement"),
          ["kendall_tau", "shared_top"])
    ref = reference("balanced")
    got = balanced_ranking(R, d["gender"])
    assert got["item"].tolist() == ref["item"].tolist()
    close(got, ref, ["worth_pooled", "worth_balanced", "rank_pooled", "rank_balanced"])


# Part B, user types from covariates ---------------------------------------

def test_varsel_is_r_only():
    with pytest.raises(NotImplementedError, match="VarSelLCM"):
        cluster_varsel(pd.DataFrame({"a": [1.0, 2.0]}))


def test_cluster_search_matches_r(part_b):
    d, _, _ = part_b
    X = covariates(d)
    dr = draws("search")
    k = dr.pop("k").to_numpy()
    blocks = {kk: dr[k == kk].to_numpy() - 1 for kk in (2, 3)}
    cs = cluster_search(X, k=(2, 3), draws=blocks)
    close(cs["criteria"], reference("search-criteria"),
          ["k", "silhouette", "stability", "min_share"])
    lab = reference("search-labels")
    np.testing.assert_array_equal(cs["labels"][2], lab["k2"])
    np.testing.assert_array_equal(cs["labels"][3], lab["k3"])


def test_famd_matches_r_up_to_sign(part_b):
    d, _, _ = part_b
    sc = famd_scores(covariates(d))
    ref = reference("famd")
    eig = reference("famd-eigenvalues")["eigenvalue"].to_numpy()
    np.testing.assert_allclose(sc.attrs["eigenvalues"][:len(eig)], eig, atol=TOL)
    assert list(sc.columns) == list(ref.columns)
    for c in ref.columns:
        s = np.sign(np.dot(sc[c], ref[c]))
        np.testing.assert_allclose(s * sc[c], ref[c], atol=1e-5, err_msg=c)


def test_variable_influence_matches_r(part_b):
    d, _, _ = part_b
    X = covariates(d)
    gower = reference("search-labels")["k2"].to_numpy()
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        got = variable_influence(X, gower, lambda x: pam(daisy(x), 2)["clustering"])
    ref = reference("influence")
    assert got["variable"].tolist() == ref["variable"].tolist()
    close(got, ref, ["ari_without", "ari_with_variable"])
    assert got["drives_partition"].tolist() == ref["drives_partition"].tolist()


def test_preference_tests_on_varsel_labels_match_r(part_b):
    d, R, labels = part_b
    got = preference_heterogeneity(R, labels, perms=draws("perm-b").to_numpy() - 1)
    ref = reference("heterogeneity-b")
    close(got, ref, ["deviance", "df", "p_permutation"])
    np.testing.assert_allclose(np.log10(got["p_chisq"]), np.log10(ref["p_chisq"]), atol=1e-4)
    ref = reference("pairwise")
    got = pairwise_heterogeneity(R, labels)
    close(got, ref, ["cluster_a", "cluster_b", "deviance", "df"])
    ref = reference("worth-by-group")
    got = worth_by_group(R, labels, ref="Check").set_index("item").loc[ref["item"]]
    close(got, ref.set_index("item"), [c for c in ref.columns if c != "item"])


def test_profile_matches_r(part_b):
    d, _, labels = part_b
    ref = reference("profile")
    got = cluster_profile(d[["farm_size", "share_sold", "market_distance",
                             "household_head"]], labels)
    assert got["variable"].tolist() == ref["variable"].tolist()
    close(got, ref, [c for c in ref.columns if c != "variable"])


def test_adjusted_rand_behaves():
    a = np.repeat([1, 2, 3], 10)
    assert adjusted_rand(a, a) == 1
    assert adjusted_rand(a, 4 - a) == 1
