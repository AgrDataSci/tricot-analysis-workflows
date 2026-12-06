# Parity of the Python translation with the R workflow
#   python3 -m pytest tests/test_python_parity.py
#
# The R workflow is the source of truth. tests/make-reference.R writes the
# synthetic trial and the R outputs on it and on the groundnut data of
# Tanzania, to data/ and tests/reference/. The R tests fail when those files
# no longer match the R code. This file checks that script/python/ gives the
# same Kendall tau, reliabilities, profile weights, gate verdicts and
# indices.

import os
import sys
import warnings

import numpy as np
import pandas as pd
import pytest

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(HERE)
sys.path.insert(0, os.path.join(ROOT, "script", "python"))

from functions import (profile_gate, profile_weights, trait_kendall,
                       trait_matrix, trait_reliability)

TOL = 1e-6
GN_TRAITS = ["grain_color", "marketability", "grain_size", "yield_rank", "haulm_yield",
             "pod_yield_rank", "oil_content", "maturity", "drought_tolerance",
             "harvest_labour", "shelling", "vigor", "disease_resistance",
             "germination", "flowering"]


def reference(name):
    return pd.read_csv(os.path.join(HERE, "reference", name + ".csv"), keep_default_na=False,
                       na_values=["NA"])


def read(name):
    return pd.read_csv(os.path.join(ROOT, "data", name))


def close(got, ref):
    assert len(got) == len(ref)
    for c in ref.columns:
        if pd.api.types.is_numeric_dtype(ref[c]) and not pd.api.types.is_bool_dtype(ref[c]):
            np.testing.assert_allclose(got[c].to_numpy(dtype=float), ref[c].to_numpy(dtype=float),
                                       atol=TOL, rtol=TOL, err_msg=c)
        else:
            assert got[c].astype(str).tolist() == ref[c].astype(str).tolist(), c


def run(dat, tpp, tmap, traits, check, drop_overall):
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        kt = trait_kendall(dat, traits)
        trs = list(dict.fromkeys(tmap["tricot_trait"])) + (["overall_performance"] if drop_overall else [])
        rel = pd.concat([trait_reliability(trait_matrix(dat, t), ref=check).assign(trait=t)
                         for t in trs], ignore_index=True)
    rel = rel[["trait", "genotype", "reliability", "se", "n"]]
    w = profile_weights(tpp, tmap, kt)
    gate = profile_gate(rel[rel["trait"] != "overall_performance"], w)
    return kt, rel, w, gate


def test_synthetic_trial_matches_r():
    dat = read("synthetic-rankings.csv")
    tmap = read("synthetic-trait-map.csv")
    kt, rel, w, gate = run(dat, read("synthetic-tpp.csv"), tmap,
                           list(dict.fromkeys(tmap["tricot_trait"])), "Check", True)
    for got, name in [(kt, "kendall"), (rel, "reliability"), (w, "weights"), (gate, "gate")]:
        close(got, reference(name))


def test_groundnut_tanzania_matches_r():
    dat = read("groundnut-tza-rankings.csv")
    kt, rel, w, gate = run(dat, read("tpp-groundnut-eaf.csv"), read("tpp-trait-map.csv"),
                           GN_TRAITS, "Mnanje 2009", False)
    for got, name in [(kt, "gn-kendall"), (rel, "gn-reliability"), (w, "gn-weights"),
                      (gate, "gn-gate")]:
        close(got, reference(name))


def test_groundnut_tree_matches_r():
    import pyplackettluce as pl
    from functions import as_rankings
    dat = read("groundnut-tza-rankings.csv")
    reg = read("site-regions.csv")
    zone = dict(zip(reg["site_id"], reg["zone"]))
    season = dat.groupby("site_id")["season"].first()
    mo = trait_matrix(dat, "overall_performance")
    ids = [i for i in mo.index if zone.get(i) in
           {"Central", "Southern highlands", "Southern", "Western", "Lake", "Eastern"}]
    G = pl.group(as_rankings(mo.loc[ids]), np.arange(1, len(ids) + 1))
    cov = pd.DataFrame({"season": pd.Categorical([str(season[i]) for i in ids]),
                        "zone": pd.Categorical([zone[i] for i in ids])}).assign(G=list(G))
    tree = pl.pltree("G ~ season + zone", data=cov, npseudo=0.5, alpha=0.05,
                     bonferroni=True, minsize=int(np.ceil(0.1 * len(ids))))
    ref = reference("gn-tree")
    assert len(ids) == ref["n_sites"].iloc[0]
    assert len(tree.nodeids(terminal=True)) == ref["terminal_nodes"].iloc[0]
