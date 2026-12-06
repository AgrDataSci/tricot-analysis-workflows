# Functions for the use case "Can trials with different measurements and designs be combined?"
# Python translation of script/helper/functions.R
#
# The R script is the source of truth. This file translates it function by
# function with pyPlackettLuce, pygosset and pyclimatrends, for people and
# AI agents that cannot run R. tests/test_python_parity.py checks it against
# the reference outputs that tests/make-reference.R writes. Change the R
# script first, regenerate the reference, then update this file until the
# parity test passes.
#
# Status: tested against R on synthetic data (tests/test_python_parity.py)
# Decision record: decisions/data-synthesis.md
#
# Scientific intent, approach, assumptions, alternatives and limits are those
# of script/helper/functions.R. Read them there.
#
# Two steps draw random numbers, the choice of which tied entry to keep and
# the subsamples of the split stability. They take NumPy draws by default,
# so they differ from R within sampling error. resolve_ties() accepts the
# picks (`picks`) and split_stability() the subsamples (`draws`), which is
# how the parity test reproduces R exactly.

import warnings

import numpy as np
import pandas as pd
from scipy import stats

import pyclimatrends as pc
import pyplackettluce as pl
import pygosset as pg


def screen_trials(meta, obs, metrics, min_overlap=1):
    """Which trials have a response, coordinates, dates and shared genotypes."""
    trials = list(meta["trial"])
    has_response = [bool(len(obs[obs["trial"] == t]) and
                         obs.loc[obs["trial"] == t, list(metrics)].notna().to_numpy().any())
                    for t in trials]
    start = pd.to_datetime(meta["start"])
    end = pd.to_datetime(meta["end"])
    has_coords = (meta["lon"].notna() & meta["lat"].notna()).to_numpy()
    has_dates = (start.notna() & end.notna() & (end > start)).to_numpy()
    overlap = [len(set(obs.loc[obs["trial"] == t, "genotype"]) &
                   set(obs.loc[obs["trial"] != t, "genotype"])) for t in trials]
    out = pd.DataFrame({"trial": trials, "has_response": has_response,
                        "has_coords": has_coords, "has_dates": has_dates,
                        "overlap": overlap})
    out["include"] = (out["has_response"] & out["has_coords"] & out["has_dates"] &
                      (out["overlap"] >= min_overlap))
    return out


def choose_metric(obs, priority):
    """Per trial, the metric with most values, the first in priority on ties."""
    rows = []
    for t, x in sorted(obs.groupby("trial"), key=lambda kv: kv[0]):
        n = {m: int(x[m].notna().sum()) for m in priority}
        best = [m for m in priority if n[m] == max(n.values())][0]
        rows.append({"trial": t, "metric": best, "n": n[best]})
    return pd.DataFrame(rows)


def rank_within_units(obs, higher_is_better):
    """Rank genotypes within each unit, best first, ties take the minimum rank."""
    obs = obs.copy()
    obs["higher_is_better"] = (np.repeat(higher_is_better, len(obs))
                               if np.ndim(higher_is_better) == 0 else np.asarray(higher_is_better))
    obs = obs[obs["value"].notna()]
    out = {}
    for u, x in sorted(obs.groupby("unit"), key=lambda kv: kv[0]):
        if x["higher_is_better"].nunique() > 1:
            raise ValueError("the metric direction must be the same within a unit")
        v = -x["value"] if x["higher_is_better"].iloc[0] else x["value"]
        out[u] = pd.Series(stats.rankdata(v, method="min").astype(int),
                           index=x["genotype"].to_numpy())
    return out


def rank_matrix(ranks):
    """Units x genotypes matrix of ranks, 0 when not evaluated."""
    genotypes = sorted({g for r in ranks.values() for g in r.index})
    M = pd.DataFrame(0, index=list(ranks), columns=genotypes)
    for u, r in ranks.items():
        M.loc[u, r.index] = r.to_numpy()
    return M


def resolve_ties(M, method="keep_one", seed=123, picks=None):
    """Resolve tied ranks within a unit by keeping one tied entry, or none.

    `picks`, if given, is the sequence of 0-based positions of the tied entry
    to keep, one per tie, in the order R meets them.
    """
    if method == "keep":
        return {"M": M, "dropped": 0}
    rng = np.random.default_rng(seed)
    picks = iter(picks) if picks is not None else None
    M = M.copy()
    dropped = 0
    for i in range(len(M)):
        r = M.iloc[i].to_numpy().copy()
        present = r > 0
        vals = r[present]
        tied = list(dict.fromkeys(vals[pd.Series(vals).duplicated().to_numpy()]))
        for v in tied:
            idx = np.flatnonzero(r == v)
            if method == "keep_one":
                k = next(picks) if picks is not None else rng.integers(len(idx))
                drop = np.delete(idx, k)
            else:
                drop = idx
            r[drop] = 0
            dropped += len(drop)
        present = r > 0
        r[present] = stats.rankdata(r[present], method="min")
        M.iloc[i] = r.astype(int)
    return {"M": M, "dropped": dropped}


def _rerank(M):
    M = M.copy()
    for i in range(len(M)):
        r = M.iloc[i].to_numpy()
        p = r > 0
        r = r.copy()
        r[p] = stats.rankdata(r[p], method="min")
        M.iloc[i] = r.astype(int)
    return M


def filter_network(M, min_presence=0.05):
    """Drop rare genotypes and those outside the main comparison network."""
    removed = []
    while True:
        changed = False
        presence = (M > 0).mean()
        rare = list(presence.index[presence < min_presence])
        if rare:
            removed += [(g, "rare") for g in rare]
            M = M.drop(columns=rare)
            changed = True
        M = M[(M > 0).sum(axis=1) >= 2]
        R = pl.as_rankings(M.to_numpy(), items=list(M.columns))
        conn = pl.connectivity(pl.adjacency(R), verbose=False)
        mem = conn["membership"]
        main = np.bincount(mem.to_numpy())[1:].argmax() + 1
        out = list(mem.index[mem != main])
        if out:
            removed += [(g, "disconnected") for g in out]
            M = M.drop(columns=out)
            M = M[(M > 0).sum(axis=1) >= 2]
            changed = True
        if not changed:
            break
    return {"M": _rerank(M).astype(int),
            "removed": pd.DataFrame(removed, columns=["genotype", "reason"])}


def evaluation_window(units):
    """Each later cycle of a trial starts when the previous one ended."""
    units = units.sort_values(["trial", "cycle"], kind="stable").reset_index(drop=True)
    units["start"] = pd.to_datetime(units["start"])
    units["end"] = pd.to_datetime(units["end"])
    for t in pd.unique(units["trial"]):
        i = np.flatnonzero(units["trial"] == t)
        for k in range(1, len(i)):
            units.loc[i[k], "start"] = units.loc[i[k - 1], "end"]
    units["span"] = (units["end"] - units["start"]).dt.days.astype(int)
    return units


def climate_indices(rain, temp, start, span):
    """Rainfall and temperature indices over each evaluation window."""
    start = pd.to_datetime(pd.Series(start)).dt.date.to_numpy()
    span = np.asarray(span, dtype=int)
    rr = pc.rainfall(rain.reset_index(drop=True), day_one=start, span=span)
    tt = pc.temperature(temp, day_one=start, span=span)
    rr = rr.drop(columns=[c for c in ("id",) if c in rr.columns]).reset_index(drop=True)
    tt = tt.drop(columns=[c for c in ("id",) if c in tt.columns]).reset_index(drop=True)
    return pd.concat([rr, tt], axis=1)


def screen_covariates(x, freq_cutoff=95 / 5, unique_cutoff=10, cor_cutoff=0.9):
    """Remove near-zero-variance covariates and list highly correlated pairs."""
    nzv = {}
    for c in x.columns:
        v = x[c].dropna()
        tab = v.value_counts()
        freq_ratio = tab.iloc[0] / tab.iloc[1] if len(tab) > 1 else np.inf
        pct_unique = 100 * len(tab) / len(v)
        nzv[c] = bool(freq_ratio > freq_cutoff and pct_unique < unique_cutoff)
    kept = x[[c for c in x.columns if not nzv[c]]]
    cm = kept.corr()
    pairs = [(cm.index[i], cm.columns[j], cm.iloc[i, j])
             for j in range(cm.shape[1]) for i in range(cm.shape[0])
             if i > j and abs(cm.iloc[i, j]) > cor_cutoff]
    return {"covariates": kept, "removed": [c for c in x.columns if nzv[c]],
            "correlated": pd.DataFrame(pairs, columns=["a", "b", "r"])}


def fit_synthesis_tree(M, covariates, alpha=0.05, bonferroni=True,
                       minsize_prop=0.35, npseudo=2):
    """Plackett-Luce tree of the synthesised rankings on climate covariates."""
    R = pl.as_rankings(M.to_numpy(), items=list(M.columns))
    G = pl.group(R, np.arange(1, len(M) + 1))
    d = covariates.reset_index(drop=True).assign(G=list(G))
    f = "G ~ " + " + ".join(covariates.columns)
    return pl.pltree(f, data=d, alpha=alpha, bonferroni=bonferroni,
                     minsize=int(np.floor(len(M) * minsize_prop)), npseudo=npseudo)


def split_variables(tree):
    """Variables of the inner nodes, in node order."""
    cols = list(tree.data.columns)
    return [cols[n.split.varid] for n in tree.nodes() if not n.terminal]


def first_cutpoint(tree):
    """Cut point of the first split, NaN when the tree does not split."""
    root = tree.node(1)
    if root.terminal or root.split.breaks is None:
        return np.nan
    return float(np.atleast_1d(root.split.breaks)[0])


def stability_draws(n, B, v=0.8, seed=123):
    """Subsamples of the rankings (0-based, sorted), one per refit."""
    rng = np.random.default_rng(seed)
    size = int(np.floor(n * v))
    return [np.sort(rng.choice(n, size, replace=False)) for _ in range(B)]


def split_stability(M, covariates, B=100, v=0.8, seed=123, draws=None, **kwargs):
    """How often each covariate splits the tree over subsamples of the rankings."""
    if draws is None:
        draws = stability_draws(len(M), B, v, seed)
    B = len(draws)
    res = []
    for i in draws:
        Mi = M.iloc[i]
        Mi = Mi.loc[:, (Mi > 0).sum() > 0]
        tree = fit_synthesis_tree(Mi, covariates.iloc[i], **kwargs)
        res.append((split_variables(tree), first_cutpoint(tree)))

    counts = pd.Series(0, index=list(covariates.columns), dtype=float)
    for vars_, _ in res:
        for v_ in dict.fromkeys(vars_):
            counts[v_] += 1
    freq = counts.sort_values(ascending=False, kind="stable")
    freq = pd.DataFrame({"variable": freq.index, "frequency": freq.to_numpy() / B})
    freq = freq[freq["frequency"] > 0].reset_index(drop=True)

    first = [vars_[0] if vars_ else None for vars_, _ in res]
    cuts = pd.DataFrame({"variable": first, "cutpoint": [c for _, c in res]})
    cuts = cuts[cuts["variable"].notna()].reset_index(drop=True)
    return {"frequency": freq, "cutpoints": cuts, "no_split": sum(f is None for f in first)}


def worth_by_node(tree, ref):
    """Log-worth per terminal node relative to the reference genotype."""
    w = tree.coef(ref=ref, log=True)
    if isinstance(w, pd.Series):
        w = w.to_frame().T
        w.index = tree.nodeids(terminal=True)
    w = w.T
    w.columns = [f"node_{i}" for i in tree.nodeids(terminal=True)]
    return w.rename_axis("genotype").reset_index()


def node_reliability(tree, ref):
    """Probability of beating the reference in each terminal node."""
    try:
        out = pg.reliability(tree, ref=ref)
        return out[["node", "item", "reliability", "reliabilitySE", "worth"]].reset_index(drop=True)
    except Exception:
        pass

    warnings.warn("quasi-variances could not be computed, reliability is reported "
                  "from the worth without standard errors")
    rows = []
    for k in tree.nodeids(terminal=True):
        lw = tree.coef(node=k, ref=ref, log=True)
        lw = lw.iloc[0] if isinstance(lw, pd.DataFrame) else lw
        worth = np.exp(lw) / np.exp(lw).sum()
        rows.append(pd.DataFrame({"node": k, "item": worth.index,
                                  "reliability": (worth / (worth[ref] + worth)).to_numpy(),
                                  "reliabilitySE": np.nan, "worth": worth.to_numpy()}))
    return pd.concat(rows, ignore_index=True)


def evaluations_by_node(tree, M):
    """How many rankings evaluated each genotype in each terminal node."""
    node = np.asarray(tree.predict(type="node")).astype(int)
    nodes = sorted(set(node))
    out = pd.DataFrame({f"node_{k}": (M[node == k] > 0).sum().to_numpy() for k in nodes},
                       index=M.columns)
    return out.rename_axis("genotype").reset_index()


def goodness_of_fit(tree, M):
    """Pseudo R2 of the tree and Kendall tau between observed and predicted ranks."""
    pr2 = pg.pseudoR2(tree)
    pred = tree.predict(type="rank")
    pred = pd.DataFrame(pred).reindex(columns=list(M.columns)) if not isinstance(pred, pd.DataFrame) \
        else pred[list(M.columns)]
    kt = pg.kendallTau(M.to_numpy(), pred.to_numpy())
    return pd.DataFrame({"loglik": pr2["logLik"].to_numpy(),
                         "loglik_null": pr2["logLikNull"].to_numpy(),
                         "mcfadden": pr2["McFadden"].to_numpy(),
                         "cragg_uhler": pr2["CraggUhler"].to_numpy(),
                         "kendall_tau": kt["kendallTau"].to_numpy()})
