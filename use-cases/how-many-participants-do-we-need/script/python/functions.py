# Functions for the use case "How many participants do we need?"
# Python translation of script/helper/functions.R
#
# The R script is the source of truth. This file translates it function by
# function with pyPlackettLuce and pygosset, for people and AI agents that
# cannot run R. tests/test_python_parity.py checks it against the reference
# outputs that tests/make-reference.R writes. Change the R script first,
# regenerate the reference, then update this file until the parity test
# passes.
#
# Status: tested against R on synthetic data (tests/test_python_parity.py)
# Decision record: decisions/ranking.md
#
# Scientific intent, approach, assumptions, alternatives and limits are those
# of script/helper/functions.R. Read them there.
#
# Simulations and subsamples take NumPy draws by default, so the design
# curve differs from R within Monte Carlo error. design_curve() accepts the
# simulated rankings to use (`samples`) and naive_subsample_agreement() the
# subsamples (`draws`), which is how the parity test reproduces R exactly.

import numpy as np
import pandas as pd
from scipy import stats

import pyplackettluce as pl
import pygosset as pg


def build_rankings(data, items=("item_A", "item_B", "item_C"),
                   input=("overall_pos", "overall_neg")):
    """tricot rankings with validation (build_rankings in R)."""
    return pg.rank_tricot(data=data, items=list(items), input=list(input),
                          validate_rankings=True)


def simulate_tricot_rankings(logworth, n, k=3, rng=None):
    """Rankings of k random items per participant under a Plackett-Luce model.

    Translates simulate_tricot_rankings() in R, with the Gumbel trick, the
    utility of an item is its log-worth plus Gumbel noise.
    """
    rng = np.random.default_rng() if rng is None else rng
    logworth = pd.Series(logworth)
    items = list(logworth.index)
    p = len(items)
    if p < k:
        raise ValueError(f"logworth must be a named vector with at least {k} items")

    m = np.zeros((n, p), dtype=int)
    lw = logworth.to_numpy(dtype=float)
    for r in range(n):
        s = rng.choice(p, k, replace=False)
        u = lw[s] - np.log(-np.log(rng.random(k)))
        m[r, s] = stats.rankdata(-u).astype(int)

    return pl.as_rankings(m, items=items)


def _log_coef(R, names):
    return pd.Series(pl.coef(pl.PlackettLuce(R), log=True)).reindex(names)


def _tau(a, b):
    return stats.kendalltau(a, b)[0]


def design_curve(logworth, sizes, nsim=100, top=3, k=3, seed=1, samples=None):
    """Accuracy of the estimated ranking against the number of participants.

    Translates design_curve() in R. `samples`, if given, is a dict from n to
    a list of simulated rankings, used in place of new simulations.
    """
    logworth = pd.Series(logworth)
    names = list(logworth.index)
    rng = np.random.default_rng(seed)

    best = logworth.idxmax()
    true_top = list(logworth.sort_values(ascending=False, kind="stable").index[:top])

    rows = []
    for n in sizes:
        sims = samples[n] if samples is not None else \
            [simulate_tricot_rankings(logworth, n, k, rng) for _ in range(nsim)]
        r = []
        for R in sims:
            est = _log_coef(R, names)
            est_top = list(est.sort_values(ascending=False, kind="stable").index[:top])
            r.append((_tau(est, logworth),
                      float(est.idxmax() == best),
                      len(set(est_top) & set(true_top)) / top))
        r = np.array(r)
        rows.append({"n": n,
                     "tau": r[:, 0].mean(),
                     "tau_lower": np.quantile(r[:, 0], 0.10),
                     "tau_upper": np.quantile(r[:, 0], 0.90),
                     "p_winner": r[:, 1].mean(),
                     "top_found": r[:, 2].mean()})

    return pd.DataFrame(rows)


def n_for_target(curve, target=0.8, what="p_winner"):
    """Smallest n on the curve that reaches the target, None when out of reach."""
    ok = curve["n"][curve[what] >= target]
    return None if ok.empty else int(ok.min())


def naive_subsample_agreement(R, sizes, nsim=50, seed=1, draws=None):
    """Agreement of subsamples with the full data, which overstates accuracy.

    Translates naive_subsample_agreement() in R. `draws`, if given, is a dict
    from n to a matrix of 0-based row indices, one row per subsample.
    """
    full = pd.Series(pl.coef(pl.PlackettLuce(R), log=True))
    rng = np.random.default_rng(seed)
    N = len(R)
    out = []
    for n in sizes:
        idx = draws[n] if draws is not None else \
            [rng.choice(N, n, replace=False) for _ in range(nsim)]
        out.append(np.mean([_tau(_log_coef(R[i], full.index), full) for i in idx]))
    return np.array(out)
