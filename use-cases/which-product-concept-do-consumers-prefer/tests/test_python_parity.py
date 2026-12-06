# Parity of the Python translation with the R workflow
#   python3 -m pytest tests/test_python_parity.py
#
# The R workflow is the source of truth. tests/make-reference.R writes the
# synthetic concept test, the attribute table and the R outputs to data/ and
# tests/reference/, and the R tests fail when those files no longer match
# the R code. This file checks that script/python/ gives the same attribute
# effects, adequacy test, group effects and predictions on the same data.

import os
import sys
import warnings

import numpy as np
import pandas as pd
import pytest

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(HERE)
sys.path.insert(0, os.path.join(ROOT, "script", "python"))

from functions import (attribute_adequacy, attribute_effects,
                       attribute_effects_by_group, build_rankings,
                       fit_attribute_model, predict_concepts)

FORM = "~ price + cooking + packaging + biofortified"
LEVELS = {"cooking": ["short", "long"], "packaging": ["sack", "branded"],
          "biofortified": ["no", "yes"]}
TOL = 1e-5   # pladmm stops at its own tolerance in both languages


def reference(name):
    return pd.read_csv(os.path.join(HERE, "reference", name + ".csv"))


def features():
    f = pd.read_csv(os.path.join(ROOT, "data", "concept-features.csv"))
    for v, lv in LEVELS.items():
        f[v] = pd.Categorical(f[v], categories=lv)
    return f


def close(got, ref, cols):
    for c in cols:
        np.testing.assert_allclose(got[c].to_numpy(dtype=float), ref[c].to_numpy(dtype=float),
                                   atol=TOL, rtol=1e-4, err_msg=c, equal_nan=True)


@pytest.fixture(scope="module")
def fit():
    d = pd.read_csv(os.path.join(ROOT, "data", "synthetic-concept-test.csv"))
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        rk = build_rankings(d, ["item_A", "item_B", "item_C"], ["overall_pos", "overall_neg"])
    R = rk["rankings"]
    f = features()
    return R, d["group"].to_numpy()[rk["valid"]], f, fit_attribute_model(R, FORM, f)


def test_attribute_effects_match_r(fit):
    R, _, _, mod = fit
    ref = reference("attribute-effects")
    got = attribute_effects(mod)
    assert got["term"].tolist() == ref["term"].tolist()
    close(got, ref, ["estimate", "se", "lower", "upper"])
    np.testing.assert_allclose(np.log10(got["p_value"][1:]), np.log10(ref["p_value"][1:]),
                               atol=1e-3)
    close(attribute_adequacy(R, mod), reference("adequacy"),
          ["loglik_free", "loglik_attributes", "deviance", "df", "p_value"])


def test_group_effects_match_r(fit):
    R, group, f, _ = fit
    bg = attribute_effects_by_group(R, group, FORM, f)
    ref = reference("effects-by-group")
    assert bg["effects"]["group"].tolist() == ref["group"].tolist()
    close(bg["effects"], ref, ["estimate", "se"])
    close(bg["test"], reference("group-test"), ["deviance", "df"])


def test_predictions_match_r(fit):
    _, _, f, mod = fit
    new = pd.DataFrame({"concept": ["New 1", "New 2"], "price": [1, 2],
                        "cooking": ["short", "short"], "packaging": ["branded", "sack"],
                        "biofortified": ["yes", "yes"]})
    for v, lv in LEVELS.items():
        new[v] = pd.Categorical(new[v], categories=lv)
    close(predict_concepts(mod, f, new, reference="Concept D"), reference("predicted"),
          ["log_worth_vs_reference", "p_preferred_over_reference"])


def test_predictions_outside_tested_levels_are_refused(fit):
    _, _, f, mod = fit
    new = pd.DataFrame({"concept": ["Too dear"], "price": [5], "cooking": ["short"],
                        "packaging": ["sack"], "biofortified": ["no"]})
    with pytest.raises(ValueError, match="outside the tested levels"):
        predict_concepts(mod, f, new, reference="Concept D")


def test_features_are_matched_by_name(fit):
    R, _, f, mod = fit
    shuffled = f.sample(frac=1, random_state=3).reset_index(drop=True)
    e1 = attribute_effects(mod)
    e2 = attribute_effects(fit_attribute_model(R, FORM, shuffled))
    np.testing.assert_allclose(e1["estimate"], e2["estimate"], atol=1e-6)
