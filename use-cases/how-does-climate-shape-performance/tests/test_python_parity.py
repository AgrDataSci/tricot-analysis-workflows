# Parity of the Python translation with the R workflow
#   python3 -m pytest tests/test_python_parity.py
#
# The R workflow is the source of truth. tests/make-reference.R writes the
# synthetic trial, its daily climate and the R outputs to data/ and
# tests/reference/, and the R tests fail when those files no longer match
# the R code. This file checks that script/python/ gives the same windows,
# climate indices, tree, worth per node, window sensitivity and
# extrapolation flags on the same data.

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
import pyplackettluce as pl
import pygosset as pg
from functions import (climate_indices, extrapolation_check, fit_climate_tree,
                       phenology_window, split_variables, window_sensitivity)

TOL = 1e-6


def reference(name):
    return pd.read_csv(os.path.join(HERE, "reference", name + ".csv"))


def read_climate():
    f = lambda n: pd.read_csv(os.path.join(ROOT, "data", f"synthetic-{n}.csv.gz"))
    return pc.ClimaArray.from_frames(f("tmax"), f("tmin")), f("rain")


@pytest.fixture(scope="module")
def sim():
    dat = pd.read_csv(os.path.join(ROOT, "data", "synthetic-trial.csv"))
    temp, rain = read_climate()
    planting = pd.to_datetime(dat["planting"]).dt.date.to_numpy()
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        R = pg.rank_tricot(dat, ["item_A", "item_B", "item_C"],
                           ["overall_pos", "overall_neg"], validate_rankings=True)
    window = phenology_window(temp, planting, tbase=10, degree_days=900)
    ci = climate_indices(temp, rain, planting, window)
    return dat, temp, rain, planting, R, window, ci


def test_window_and_indices_match_r(sim):
    *_, window, ci = sim
    ref = reference("climate-indices")
    np.testing.assert_allclose(window, ref["window"], atol=TOL)
    for c in ["maxDT", "DTR", "SU", "Rtotal"]:
        np.testing.assert_allclose(ci[c], ref[c], atol=TOL, rtol=TOL, err_msg=c)


def test_tree_matches_r(sim):
    *_, R, window, ci = sim
    keep = ci.notna().all(axis=1).to_numpy()
    tree = fit_climate_tree(R[keep], ci[keep])
    assert split_variables(tree) == reference("split-variables")["variable"].tolist()
    ref = reference("worth-by-node").set_index("item")
    got = tree.coef(ref="Check", log=True).T
    got.columns = [f"node_{i}" for i in tree.nodeids(terminal=True)]
    assert list(got.columns) == list(ref.columns)
    np.testing.assert_allclose(got.loc[ref.index].to_numpy(), ref.to_numpy(), atol=1e-5)


def test_window_sensitivity_matches_r(sim):
    dat, temp, rain, planting, R, window, _ = sim
    windows = {"gdd_to_flowering": window,
               "fixed_30_days": np.repeat(30, len(dat)),
               "fixed_90_days": np.repeat(90, len(dat))}
    got = window_sensitivity(R, windows, temp, rain, planting)
    ref = reference("window-sensitivity")
    assert got["window"].tolist() == ref["window"].tolist()
    assert got["first_split"].tolist() == ref["first_split"].tolist()
    np.testing.assert_array_equal(got["plots"], ref["plots"])
    np.testing.assert_array_equal(got["terminal_nodes"], ref["terminal_nodes"])
    np.testing.assert_allclose(got["loglik"], ref["loglik"], atol=1e-5)


def test_extrapolation_matches_r(sim):
    *_, ci = sim
    keep = ci.notna().all(axis=1)
    ref = reference("extrapolation")
    target = ref[["maxDT", "DTR", "SU", "Rtotal"]]
    got = extrapolation_check(ci[keep], target)
    np.testing.assert_allclose(got["mahalanobis"], ref["mahalanobis"], atol=TOL, rtol=TOL)
    for c in ["outside_range", "unusual", "extrapolation"]:
        assert got[c].tolist() == ref[c].tolist()


def test_phenology_is_required(sim):
    _, temp, _, planting, *_ = sim
    with pytest.raises(ValueError, match="phenology is required"):
        phenology_window(temp, planting)


def test_plots_that_do_not_reach_the_stage_get_no_window(sim):
    _, temp, _, planting, *_ = sim
    sub = pc.ClimaArray(temp.values[:20], temp.dates)
    with pytest.warns(UserWarning, match="did not reach"):
        w = phenology_window(sub, planting[:20], tbase=10, degree_days=5000, max_days=100)
    assert np.isnan(w).all()
