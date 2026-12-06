# Parity of the Python translation with the R workflow
#   python3 -m pytest tests/test_python_parity.py
#
# The R workflow is the source of truth. tests/make-reference.R writes the
# synthetic lab and consumer data, the normal draws of the sensitivity
# analysis and the R outputs, to data/ and tests/reference/. The R tests
# fail when those files no longer match the R code. This file checks that
# script/python/ gives the same numbers. BLUPs come from lmm.py, not lme4,
# so they agree to the optimiser tolerance.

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
from functions import (collinearity_check, covariate_sensitivity, covariate_table,
                       fit_trait_model, trait_effects, trait_estimates,
                       trait_model_adequacy)

TRAITS_ALL = ["hardness", "cohesiveness", "springiness", "colour_l", "soluble",
              "gumminess", "chewiness"]
TRAITS = TRAITS_ALL[:5]
TOL = 1e-6
LMM_RTOL = 1e-4


def reference(name):
    return pd.read_csv(os.path.join(HERE, "reference", name + ".csv"))


@pytest.fixture(scope="module")
def data():
    lab = pd.read_csv(os.path.join(ROOT, "data", "synthetic-lab.csv"))
    cons = pd.read_csv(os.path.join(ROOT, "data", "synthetic-consumers.csv"))
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        R = pg.rank_tricot(cons, ["option_a", "option_b", "option_c"],
                           ["best_taste", "worst_taste"], validate_rankings=True)
    te_all = trait_estimates(lab, TRAITS_ALL, region="region")
    te = trait_estimates(lab, TRAITS, region="region")
    return R, te_all, te


def test_trait_estimates_match_r(data):
    _, te_all, _ = data
    ref = reference("estimates")
    got = te_all["estimates"]
    assert got[["genotype", "trait"]].values.tolist() == ref[["genotype", "trait"]].values.tolist()
    for c in ["blue", "blue_se", "n"]:
        np.testing.assert_allclose(got[c], ref[c], rtol=TOL, atol=TOL, err_msg=c)
    for c in ["blup", "blup_se"]:
        np.testing.assert_allclose(got[c], ref[c], rtol=LMM_RTOL, atol=1e-6, err_msg=c)
    ref = reference("repeatability")
    got = te_all["repeatability"]
    for c in ["vg", "ve", "samples", "repeatability"]:
        np.testing.assert_allclose(got[c], ref[c], rtol=LMM_RTOL, err_msg=c)
    assert got["region_in_model"].tolist() == ref["region_in_model"].tolist()


def test_collinearity_matches_r(data):
    _, te_all, _ = data
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        cc = collinearity_check(covariate_table(te_all, "blue"))
    ref = reference("vif")
    np.testing.assert_allclose(cc["vif"][ref["trait"]], ref["vif"], rtol=1e-5)
    ref = reference("pairs")
    assert cc["pairs"][["trait_1", "trait_2"]].values.tolist() == ref[["trait_1", "trait_2"]].values.tolist()
    np.testing.assert_allclose(cc["pairs"]["correlation"], ref["correlation"], atol=TOL)


def test_trait_model_matches_r(data):
    R, _, te = data
    cov = covariate_table(te, "blue")[["genotype"] + TRAITS]
    mod = fit_trait_model(R, cov, TRAITS)
    for name, got in [("effects", trait_effects(mod)),
                      ("effects-blup", trait_effects(fit_trait_model(
                          R, covariate_table(te, "blup")[["genotype"] + TRAITS], TRAITS)))]:
        ref = reference(name)
        assert got["trait"].tolist() == ref["trait"].tolist()
        tol = 1e-5 if name == "effects" else LMM_RTOL
        for c in ["estimate", "se", "lower", "upper"]:
            np.testing.assert_allclose(got[c], ref[c], atol=tol, rtol=tol, err_msg=f"{name} {c}")
    ref = reference("adequacy")
    got = trait_model_adequacy(R, mod)
    np.testing.assert_allclose(got[["deviance", "df"]], ref[["deviance", "df"]], atol=1e-5)


def test_sensitivity_matches_r(data):
    R, _, te = data
    noise = pd.read_csv(os.path.join(HERE, "reference", "draws-noise.csv.gz")).to_numpy()
    got = covariate_sensitivity(R, te, TRAITS, noise=noise)
    ref = reference("sensitivity")
    for c in ["estimate", "draw_sd", "same_sign"]:
        np.testing.assert_allclose(got[c], ref[c], atol=1e-5, err_msg=c)


def test_too_many_covariates_stop_the_fit(data):
    R, te_all, _ = data
    with pytest.raises(ValueError, match="degrees of freedom"):
        fit_trait_model(R, covariate_table(te_all), TRAITS_ALL * 2)
