# Parity of the Python translation with the R workflow
#   python3 -m pytest tests/test_python_parity.py
#
# The R workflow is the source of truth. tests/make-reference.R writes its
# outputs and the bootstrap resamples R draws to tests/reference/, and the R
# tests fail when those files no longer match the R code. This file checks
# that script/python/ gives the same numbers on the same data. With R's
# resamples, the intervals and the backward selection agree too.

import os
import sys
import warnings

import numpy as np
import pandas as pd
import pytest

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(HERE)
sys.path.insert(0, os.path.join(ROOT, "script", "python"))

from functions import (average_tau, backward_selection, build_trait_rankings,
                       check_connectivity, row_kendall_all, tau_to_partial,
                       trait_association)

ITEMS = ["item_A", "item_B", "item_C"]
TRAITS = {"overall": ["overall_pos", "overall_neg"],
          "yield": ["yield_pos", "yield_neg"],
          "taste": ["taste_pos", "taste_neg"],
          "colour": ["colour_pos", "colour_neg"],
          "drought": ["drought_pos", "drought_neg"]}
TOL = 1e-6


def reference(name):
    return pd.read_csv(os.path.join(HERE, "reference", name + ".csv"))


def assert_frame_close(got, ref, key="trait"):
    assert got[key].tolist() == ref[key].tolist()
    for col in ref.columns:
        if col == key:
            continue
        np.testing.assert_allclose(got[col].to_numpy(dtype=float),
                                   ref[col].to_numpy(dtype=float),
                                   atol=TOL, rtol=TOL, err_msg=col)


@pytest.fixture(scope="module")
def dat():
    return pd.read_csv(os.path.join(ROOT, "data", "synthetic-tricot.csv"))


@pytest.fixture(scope="module")
def draws():
    # R indices are 1-based
    return pd.read_csv(os.path.join(HERE, "reference", "draws.csv.gz")).to_numpy() - 1


@pytest.fixture(scope="module")
def fit(dat):
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        tr = build_trait_rankings(dat, ITEMS, TRAITS)
    return tr, row_kendall_all(tr["rankings"])


def test_valid_rows_match_r(fit):
    tr, _ = fit
    ref = reference("n-valid")
    np.testing.assert_array_equal(tr["n_valid"][ref["trait"]].to_numpy(),
                                  ref["n_valid"].to_numpy())


def test_average_tau_and_partial_match_r(fit):
    _, rk = fit
    tau = average_tau(rk)
    for name, got in [("average-tau", tau), ("partial", tau_to_partial(tau))]:
        ref = reference(name).set_index("trait")
        np.testing.assert_allclose(got.loc[ref.index, ref.columns].to_numpy(),
                                   ref.to_numpy(), atol=TOL, err_msg=name)


def test_trait_association_matches_r(fit, draws):
    _, rk = fit
    got = trait_association(rk, "overall", draws=draws)
    assert_frame_close(got, reference("trait-association"))


def test_backward_selection_matches_r(fit, draws):
    _, rk = fit
    sel = backward_selection(rk, "overall", draws=draws)
    assert_frame_close(sel["selected"], reference("backward-selection"))
    assert sel["removed"] == reference("removed")["trait"].tolist()


def test_numpy_draws_recover_the_known_drivers(fit):
    _, rk = fit
    sel = backward_selection(rk, "overall", nboot=200)
    assert set(sel["selected"]["trait"]) == {"yield", "taste"}


def test_disconnected_rankings_are_flagged(dat):
    d = dat.head(200).copy()
    a = [f"Variety {i:02d}" for i in range(1, 7)]
    b = [f"Variety {i:02d}" for i in range(7, 13)]
    rng = np.random.default_rng(1)
    half = np.arange(len(d)) < len(d) / 2
    d.loc[half, ITEMS] = [rng.choice(a, 3, replace=False) for _ in range(half.sum())]
    d.loc[~half, ITEMS] = [rng.choice(b, 3, replace=False) for _ in range((~half).sum())]
    R = build_trait_rankings(d, ITEMS, {"overall": TRAITS["overall"]})["rankings"]["overall"]
    with pytest.warns(UserWarning, match="disconnected"):
        assert not check_connectivity(R)


def test_invalid_entries_are_dropped_and_counted(dat):
    d = dat.head(100).copy()
    d.loc[0:9, "yield_neg"] = d.loc[0:9, "yield_pos"].to_numpy()
    d.loc[10:14, "taste_pos"] = "D"
    d.loc[15:19, "colour_neg"] = np.nan
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        x = build_trait_rankings(d, ITEMS, TRAITS)
    assert x["n_valid"].to_dict() == {"overall": 100, "yield": 90, "taste": 95,
                                      "colour": 95, "drought": 100}


def test_traits_never_ranked_together_stop_the_analysis(dat):
    d = dat.head(100).copy()
    d.loc[0:49, ["yield_pos", "yield_neg"]] = np.nan
    d.loc[50:99, ["taste_pos", "taste_neg"]] = np.nan
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        x = build_trait_rankings(d, ITEMS, {k: TRAITS[k] for k in ["overall", "yield", "taste"]})
    with pytest.raises(ValueError, match="never ranked"):
        tau_to_partial(average_tau(row_kendall_all(x["rankings"])))
