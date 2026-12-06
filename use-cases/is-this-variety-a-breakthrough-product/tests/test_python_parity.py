# Parity of the Python translation with the R workflow
#   python3 -m pytest tests/test_python_parity.py
#
# The R workflow is the source of truth. tests/make-reference.R writes the
# synthetic on-farm data, the farms R resamples and the R outputs, to data/
# and tests/reference/. The R tests fail when those files no longer match
# the R code. This file checks that script/python/ gives the same trial
# contrasts, pooled gains, reliabilities, bootstrap interval, verdicts and
# preference on the same data and draws.

import os
import sys
import warnings

import numpy as np
import pandas as pd
import pytest

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(HERE)
sys.path.insert(0, os.path.join(ROOT, "script", "python"))

from functions import breakthrough_table, preference_reliability, trial_contrasts

TOL = 1e-6


def reference(name):
    return pd.read_csv(os.path.join(HERE, "reference", name + ".csv"))


@pytest.fixture(scope="module")
def dat():
    return pd.read_csv(os.path.join(ROOT, "data", "synthetic-on-farm-yield.csv"))


def close(got, ref, skip=()):
    for c in ref.columns:
        if c in skip:
            continue
        if not pd.api.types.is_numeric_dtype(ref[c]) or pd.api.types.is_bool_dtype(ref[c]):
            assert got[c].tolist() == ref[c].tolist(), c
        else:
            np.testing.assert_allclose(got[c].to_numpy(dtype=float), ref[c].to_numpy(dtype=float),
                                       atol=TOL, rtol=TOL, err_msg=c)


def test_trial_contrasts_match_r(dat):
    con = trial_contrasts(dat, "Check", quiet=True)
    close(con, reference("contrasts"))
    assert con.attrs["sigma2"] == pytest.approx(reference("sigma2")["sigma2"].iloc[0], rel=TOL)


def test_breakthrough_table_matches_r(dat):
    b = pd.read_csv(os.path.join(HERE, "reference", "draws-boot.csv.gz"))
    draws = [g["key"].to_numpy() for _, g in b.groupby("boot")]
    got = breakthrough_table(dat, "Check", threshold=0.25, draws=draws)
    close(got, reference("breakthrough"))


def test_preference_matches_r(dat):
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        close(preference_reliability(dat, "Check"), reference("preference"))


def test_a_trial_without_the_check_is_skipped(dat):
    d = dat[~((dat["trial"] == "T1") & (dat["genotype"] == "Check"))]
    con = trial_contrasts(d, "Check", quiet=True)
    assert con.attrs["skipped"]["trial"].tolist() == ["T1"]
