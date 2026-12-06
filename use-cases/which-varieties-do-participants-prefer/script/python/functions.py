# Functions for the use case "Which varieties do participants prefer, and how sure are we?"
# Python translation of script/helper/functions.R
#
# The R script is the source of truth. This file translates it function by
# function with the Python ports of the R packages, pyPlackettLuce (of
# PlackettLuce) and pygosset (of gosset), for people and AI agents that
# cannot run R. tests/test_python_parity.py checks every deterministic
# output against the reference values that the R workflow writes in
# tests/reference/. Change the R script first, regenerate the reference with
# tests/make-reference.R, then update this file until the parity test passes.
#
# Status: tested against R on synthetic data (tests/test_python_parity.py)
# Decision record: decisions/ranking.md
#
# Scientific intent, approach, assumptions, alternatives and limits are those
# of script/helper/functions.R. Read them there.
#
# Install the ports with
#   pip install "pygosset @ git+https://github.com/AgrDataSci/pygosset"
# which installs pyPlackettLuce too.

import warnings

import numpy as np
import pandas as pd
from scipy import stats

import pyplackettluce as pl
import pygosset as pg


def build_rankings(data, items, input):
    """Build tricot rankings and report data loss.

    Translates build_rankings() in R. Rows with fewer than two ranked items
    after validation carry no information and are dropped, and the counts
    say how many were lost.
    """
    R = pg.rank_tricot(data=data, items=list(items), input=list(input),
                       validate_rankings=True)

    m = np.asarray(R.as_matrix())
    valid = (m > 0).sum(axis=1) >= 2

    n_per_item = pd.Series((m[valid] > 0).sum(axis=0), index=R.items)

    return {"rankings": R[valid],
            "n_valid": int(valid.sum()),
            "n_rows": len(data),
            "n_per_item": n_per_item}


def check_connectivity(R):
    """Check that the comparison network is connected.

    Translates check_connectivity() in R. Worth estimates are only
    comparable among items linked, directly or through other items, by the
    comparisons participants made.
    """
    conn = pl.connectivity(R, verbose=False)

    connected = conn["no"] == 1

    if not connected:
        warnings.warn(f"the comparison network has {conn['no']} disconnected "
                      "clusters of items. Worth estimates are not comparable "
                      "across clusters")

    return connected


def worth_table(mod, ref, level=0.95):
    """Worth table with quasi-standard errors and probability of beating a check.

    Translates worth_table() in R. Quasi-standard errors (qvcalc) give
    intervals that can be compared between any two varieties, not only
    against the reference.
    """
    qv = pl.qvcalc(mod, ref=ref).qvframe

    z = stats.norm.ppf(1 - (1 - level) / 2)

    rel = pg.reliability(mod, ref=ref).set_index("item")["reliability"]

    est = qv["estimate"].to_numpy()
    qse = qv["quasiSE"].to_numpy()

    out = pd.DataFrame({"item": qv.index.to_list(),
                        "log_worth": est,
                        "quasi_se": qse,
                        "lower": est - z * qse,
                        "upper": est + z * qse,
                        "worth": np.exp(est) / np.exp(est).sum(),
                        "p_beat_check": rel.reindex(qv.index).to_numpy()})

    return (out.sort_values("log_worth", ascending=False, kind="stable")
               .reset_index(drop=True))


def top_probability(R, k=3, nboot=200, seed=1):
    """Probability that each variety ranks first or within the top k.

    Translates top_probability() in R. Refits the model on bootstrap
    resamples of participants, which shows how stable the order of
    varieties is. Draws come from NumPy, so the values differ from R within
    sampling error, never in what they estimate.
    """
    items = list(R.items)
    n = len(R)

    rng = np.random.default_rng(seed)

    ranks = np.empty((len(items), nboot))
    for b in range(nboot):
        i = rng.integers(0, n, size=n)
        co = pd.Series(pl.coef(pl.PlackettLuce(R[i]), log=True))
        # items absent from a resample get the lowest rank
        co = co.reindex(items).fillna(-np.inf).to_numpy()
        # rank(-co, ties.method = "random") in R
        jitter = rng.random(len(items))
        order = np.lexsort((jitter, -co))
        r = np.empty(len(items))
        r[order] = np.arange(1, len(items) + 1)
        ranks[:, b] = r

    return pd.DataFrame({"item": items,
                         "p_first": (ranks == 1).mean(axis=1),
                         "p_top_k": (ranks <= k).mean(axis=1)})


def model_adequacy(mod):
    """McFadden pseudo R2 and likelihood-ratio test against equal preference.

    Translates model_adequacy() in R. A low value is common for tricot data
    and does not mean the ranking of varieties is wrong. It means individual
    choices are noisy, which is why many participants are needed.
    """
    ll = mod.loglik
    ll0 = mod.null_loglik
    df = mod.df_null - mod.df_residual

    dev = -2 * (ll0 - ll)

    return pd.DataFrame({"loglik": [ll],
                         "null_loglik": [ll0],
                         "mcfadden_r2": [1 - ll / ll0],
                         "deviance": [dev],
                         "df": [df],
                         "p_value": [stats.chi2.sf(dev, df)]})
