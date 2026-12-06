# Parity of the Python translation with the R workflow
#   python3 -m pytest tests/test_python_parity.py
#
# The R workflow is the source of truth. tests/make-reference.R writes the
# synthetic rankings and climate, every resample, permutation and fold R
# draws, and the R outputs, to data/ and tests/reference/. The R tests fail
# when those files no longer match the R code. This file checks that
# script/python/ gives the same numbers on the same data and draws. k-means
# partitions are compared by their adjusted Rand index, since R and Python
# run different k-means algorithms.

import os
import sys

import numpy as np
import pandas as pd
import pytest

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(HERE)
sys.path.insert(0, os.path.join(ROOT, "script", "python"))

from functions import (adjusted_rand, as_ordered, benchmark_reliability,
                       build_segments, climate_indices, cross_dataset_similarity,
                       cv_gain, envirotypes, equal_n, individual_fit, pl_estimates,
                       repeatability, repeatability_curve, screen_indices,
                       segment_test)

TOL = 1e-6


def reference(name):
    return pd.read_csv(os.path.join(HERE, "reference", name + ".csv"))


def draws(name):
    return pd.read_csv(os.path.join(HERE, "reference", f"draws-{name}.csv.gz"))


def close(got, ref, tol=TOL):
    assert len(got) == len(ref)
    for c in ref.columns:
        if pd.api.types.is_numeric_dtype(ref[c]) and not pd.api.types.is_bool_dtype(ref[c]):
            np.testing.assert_allclose(got[c].to_numpy(dtype=float), ref[c].to_numpy(dtype=float),
                                       atol=tol, rtol=tol, err_msg=c, equal_nan=True)
        else:
            assert got[c].astype(str).tolist() == ref[c].astype(str).tolist(), c


@pytest.fixture(scope="module")
def data():
    dat = pd.read_csv(os.path.join(ROOT, "data", "synthetic-concept-rankings.csv"))
    ord = as_ordered(dat)
    return ord, dat.iloc[ord.rows].reset_index(drop=True)


def test_ordering_and_estimates_match_r(data):
    ord, _ = data
    ref = reference("ordered")
    np.testing.assert_array_equal(ord.x + 1, ref.to_numpy())
    assert ord.dropped == reference("ordered-info")["dropped"].iloc[0]
    e = pl_estimates(ord, 8)
    close(pd.DataFrame(e), reference("estimates"))
    r, s2 = repeatability(e["est"], e["var"])
    rc, _ = repeatability(e["est"], e["var"], cullis=True)
    close(pd.DataFrame({"repeatability": [r], "sigma2": [s2], "cullis": [rc]}),
          reference("repeatability"), tol=1e-5)


def test_curve_matches_r(data):
    ord, _ = data
    d = draws("curve")
    dr = {m: [g["row"].to_numpy() - 1 for _, g in x.groupby("b")] for m, x in d.groupby("n")}
    close(repeatability_curve(ord, sizes=(50, 100, 200), draws=dr), reference("curve"), tol=1e-5)


def test_segment_tests_match_r(data):
    ord, d = data
    close(individual_fit(ord, d["segment"]), reference("individual-fit"))
    p = draws("perms")
    perms = [g["row"].to_numpy() - 1 for _, g in p.groupby("b")]
    close(segment_test(ord, d["segment"], perms=perms), reference("segment-test"), tol=1e-5)
    f = draws("folds")
    folds = [g["fold"].to_numpy() for _, g in f.groupby("b")]
    close(cv_gain(ord, d["segment"], folds=folds), reference("cv-gain"))


def test_equal_n_matches_r(data):
    ord, d = data
    e = draws("equal-n")
    dr = {g: {k: [s["row"].to_numpy() - 1 for _, s in y.groupby("b")]
              for k, y in x.groupby("kind")} for g, x in e.groupby("group")}
    close(equal_n(ord, d["segment"], m=200, draws=dr), reference("equal-n"), tol=1e-5)


def test_reliability_matches_r(data):
    ord, d = data
    b = draws("boot")
    dr = {g: [s["row"].to_numpy() - 1 for _, s in x.groupby("b")] for g, x in b.groupby("group")}
    close(benchmark_reliability(ord, "C4", d["segment"], draws=dr), reference("reliability"))


def test_cross_dataset_matches_r(data):
    ord, d = data
    c = draws("cross")
    dr = {m: [(y[y["set"] == "x"]["pos"].to_numpy() - 1, y[y["set"] == "y"]["pos"].to_numpy() - 1)
              for _, y in x.groupby("b")] for m, x in c.groupby("n")}
    close(cross_dataset_similarity(ord, d["noise"], sizes=(50, 100), draws=dr), reference("cross"))


def test_household_segments_match_r(data):
    _, d = data
    n = len(d)
    cov = pd.DataFrame({"sold": np.where(d["segment"] == "market", 70, 15) +
                        np.resize([-3, 0, 3], n),
                        "land": np.exp(np.where(d["segment"] == "market", 1.2, 0.2) +
                                       np.resize([-0.2, 0, 0.2], n))})
    hh = build_segments(cov, k=2, log=["land"])
    assert adjusted_rand(hh["segment"], reference("household-segments")["segment"]) == 1
    close(hh["profile"], reference("household-profile"))


def test_climate_and_envirotypes_match_r():
    rain = pd.read_csv(os.path.join(ROOT, "data", "synthetic-rain.csv.gz"))
    temp = pd.read_csv(os.path.join(ROOT, "data", "synthetic-temperature.csv.gz"))
    ind = climate_indices(rain, temp)
    close(ind, reference("indices"))
    sc = screen_indices(ind)
    ref = reference("screen")
    np.testing.assert_allclose(sc["cv"][ref["variable"]], ref["cv"], atol=1e-9)
    env = envirotypes(ind, k=2)
    ref = reference("envirotypes")
    assert adjusted_rand(env["envirotype"][ref["id"]].to_numpy(), ref["envirotype"]) == 1
