# Parity of the Python translation with the R workflow
#   python3 -m pytest tests/test_python_parity.py
#
# The R workflow is the source of truth. tests/make-reference.R writes the
# synthetic trials, the split halves and resamples R draws, and the R
# outputs, to data/ and tests/reference/. The R tests fail when those files
# no longer match the R code. This file checks that script/python/ gives the
# same numbers. The station model is fitted by lmm.py, not lme4, so its
# variance components and BLUPs agree to the optimiser tolerance (1e-4).

import os
import sys
import warnings

import numpy as np
import pandas as pd
import pytest

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(HERE)
sys.path.insert(0, os.path.join(ROOT, "script", "python"))

import pygosset as pg
from functions import (agreement, on_farm_reliability, on_farm_worth,
                       station_heritability)

TOL = 1e-6
LMM_TOL = 1e-4


def reference(name):
    return pd.read_csv(os.path.join(HERE, "reference", name + ".csv"))


def draws(name):
    return pd.read_csv(os.path.join(HERE, "reference", f"draws-{name}.csv.gz")).to_numpy()


@pytest.fixture(scope="module")
def data():
    station = pd.read_csv(os.path.join(ROOT, "data", "synthetic-station.csv"))
    farm = pd.read_csv(os.path.join(ROOT, "data", "synthetic-farm.csv"))
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        R = pg.rank_tricot(farm, ["item_A", "item_B", "item_C"],
                           ["overall_pos", "overall_neg"], validate_rankings=True)
    return station, R, station_heritability(station)


def test_station_model_matches_lme4(data):
    _, _, st = data
    ref = reference("components")
    got = st["components"].assign(H2=st["H2"])
    for c in ref.columns:
        np.testing.assert_allclose(got[c], ref[c], rtol=LMM_TOL, atol=LMM_TOL, err_msg=c)
    ref = reference("ranef")
    for name, d in ref.groupby("grpvar"):
        g = st["model"]["ranef"][name].set_index("grp").loc[d["grp"]]
        np.testing.assert_allclose(g["condval"], d["condval"], atol=LMM_TOL, err_msg=name)
        np.testing.assert_allclose(g["condsd"], d["condsd"], atol=LMM_TOL, err_msg=name)


def test_on_farm_worth_and_reliability_match_r(data):
    _, R, _ = data
    ref = reference("worth")
    got = on_farm_worth(R).set_index("genotype").loc[ref["genotype"]]
    np.testing.assert_allclose(got["log_worth"], ref["log_worth"], atol=TOL)
    got = on_farm_reliability(R, splits=draws("splits").astype(bool))
    ref = reference("reliability")
    for c in ref.columns:
        np.testing.assert_allclose(got[c], ref[c], atol=TOL, err_msg=c)


def test_agreement_matches_r(data):
    _, R, st = data
    ag = agreement(st["blup"], on_farm_worth(R), top=5, draws=draws("boot") - 1)
    ref = reference("agreement")
    for c in ref.columns:
        np.testing.assert_allclose(ag["summary"][c], ref[c], atol=LMM_TOL, err_msg=c)
    ref = reference("agreement-table")
    assert ag["table"]["genotype"].tolist() == ref["genotype"].tolist()


def test_mismatched_names_are_reported(data):
    _, R, st = data
    w = on_farm_worth(R)
    w.loc[0, "genotype"] = "G99"
    with pytest.warns(UserWarning, match="not in both trials"):
        agreement(st["blup"], w, nboot=10)
