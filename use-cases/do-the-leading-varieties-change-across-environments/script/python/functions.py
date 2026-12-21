# Functions for the use case "Do the leading varieties change across
# environments?"
# Python translation of script/helper/functions.R
#
# The R script is the source of truth. This file translates it function by
# function with pyPlackettLuce, for people and AI agents that cannot run R.
# tests/test_python_parity.py checks it against the reference outputs that
# tests/make-reference.R writes. Change the R script first, regenerate the
# reference, then update this file until the parity test passes.
#
# Status: tested against R on synthetic data (tests/test_python_parity.py)
# Decision record: decisions/gxe-among-leaders.md
#
# Scientific intent, approach, assumptions, alternatives and limits are those
# of script/helper/functions.R. Read them there.
#
# What is not translated
#   top_set_tree() with a top set. pyPlackettLuce v0.4.5.0 accepts the
#   argument parm of pltree() but does not use it: the instability tests
#   still run on every parameter, so the tree would silently be the tree
#   over all varieties. The function raises an error instead. Run the
#   top-set tree in R. The tree over all varieties (top=None) is
#   translated and checked.
#
# Permutations and simulations take NumPy draws by default, so permutation
# p-values and power differ from R within sampling error. The functions
# accept the permutations or simulated rankings to use (`perms`,
# `simulated`), which is how the parity test reproduces R exactly.

import itertools

import numpy as np
import pandas as pd
from scipy import stats

import pyplackettluce as pl


# Rankings --------------------------------------------------------------------

def build_rankings(data, traits=None):
    """Rankings from long tricot data (build_rankings in R).

    One row per participant and trait, sorted by participant and trait,
    items sorted by name. Returns the rankings, the participant and the
    trait of each row.
    """
    d = data
    if traits is not None:
        d = d[d["trait"].isin(list(traits))]
    d = d[d["rank"].notna() & (d["rank"] > 0)]
    key = d["id"].astype(str) + "\r" + d["trait"].astype(str)
    keys = sorted(pd.unique(key))
    items = sorted(pd.unique(d["item"].astype(str)))
    Rm = np.zeros((len(keys), len(items)))
    kpos = {k: i for i, k in enumerate(keys)}
    ipos = {k: i for i, k in enumerate(items)}
    Rm[[kpos[k] for k in key], [ipos[k] for k in d["item"].astype(str)]] = d["rank"].to_numpy()
    keep = (Rm > 0).sum(axis=1) >= 2
    parts = [k.split("\r") for k in keys]
    return {"rankings": pl.as_rankings(pd.DataFrame(Rm[keep], columns=items)),
            "id": np.array([p[0] for p, k in zip(parts, keep) if k]),
            "trait": np.array([p[1] for p, k in zip(parts, keep) if k])}


def rank_matrix(R):
    """Numeric matrix of a rankings object, as a data frame."""
    m = R.as_matrix()
    return pd.DataFrame(np.asarray(m, dtype=float), columns=list(m.columns))


def _pl(Rm):
    """Plackett-Luce model on the items ranked in a rank matrix."""
    it = [c for c in Rm.columns if (Rm[c] > 0).any()]
    return pl.PlackettLuce(pl.as_rankings(Rm[it]))


def pl_loglik(Rm):
    return float(_pl(Rm).loglik)


def _sorted_unique(x):
    return sorted(pd.unique(np.asarray(x, dtype=str)))


# Top sets --------------------------------------------------------------------

def tested_everywhere(R, env, min_rankings=1):
    """Varieties ranked in every environment (tested_everywhere in R)."""
    Rm = rank_matrix(R)
    n = (Rm > 0).astype(int).groupby(np.asarray(env, dtype=str)).sum()
    return [c for c in Rm.columns if (n[c] >= min_rankings).all()]


def top_set(R, candidates, k):
    """First k candidates of the pooled model, best first (top_set in R)."""
    co = pl.coef(pl.PlackettLuce(R), log=True)[list(candidates)]
    order = sorted(range(len(co)), key=lambda i: -co.iloc[i])
    return [co.index[i] for i in order][:min(k, len(co))]


def leaders(R, env, candidates):
    """Best candidate of the pooled model, then of each environment."""
    Rm = rank_matrix(R)
    env = np.asarray(env, dtype=str)

    def best(rows):
        x = Rm.iloc[rows].reset_index(drop=True)
        co = pl.coef(_pl(x), log=True)
        co = co[[c for c in candidates if c in co.index]]
        return co.index[int(np.argmax(co.to_numpy()))]

    out = [best(np.arange(len(Rm)))]
    for e in _sorted_unique(env):
        b = best(np.flatnonzero(env == e))
        if b not in out:
            out.append(b)
    return out


# Tests -----------------------------------------------------------------------

def expand_varieties(Rm, env, split):
    """One column per environment for `split`, one column for the others."""
    env = np.asarray(env, dtype=str)
    out = Rm[[c for c in Rm.columns if c not in split]].copy()
    if len(split) > 0:
        for e in _sorted_unique(env):
            x = Rm[list(split)].copy()
            x.loc[env != e, :] = 0
            x.columns = [f"{s} | {e}" for s in split]
            out = pd.concat([out, x], axis=1)
    return out[[c for c in out.columns if (out[c] > 0).any()]]


def top_set_deviance(R, env, top):
    """Deviance of G x E within a top set (top_set_deviance in R)."""
    Rm = rank_matrix(R)
    env = np.asarray(env, dtype=str)
    ll1 = 0.0
    np1 = 0
    for e in _sorted_unique(env):
        x = Rm[env == e].reset_index(drop=True)
        ll1 += pl_loglik(x)
        np1 += int((x > 0).any().sum()) - 1
    X0 = expand_varieties(Rm, env, [c for c in Rm.columns if c not in top])
    ll0 = pl_loglik(X0)
    return {"deviance": 2 * (ll1 - ll0), "df": np1 - (X0.shape[1] - 1)}


def all_varieties_deviance(R, env):
    return top_set_deviance(R, env, list(rank_matrix(R).columns))


def permutation_draws(n, strata=None, nperm=199, seed=1):
    """Permutations of participants, freely or within strata, 0-based.

    NumPy draws, so they differ from R. Pass R's draws to reproduce it.
    """
    rng = np.random.default_rng(seed)
    if strata is None:
        return np.array([rng.permutation(n) for _ in range(nperm)])
    strata = np.asarray(strata, dtype=str)
    idx = [np.flatnonzero(strata == s) for s in _sorted_unique(strata)]
    out = []
    for _ in range(nperm):
        p = np.arange(n)
        for i in idx:
            p[i] = i[rng.permutation(len(i))]
        out.append(p)
    return np.array(out)


def top_set_test(R, id, env_by_id, top=None, candidates=None, strata_by_id=None,
                 nperm=199, seed=1, perms=None):
    """Test of G x E within a top set (top_set_test in R).

    `env_by_id` and `strata_by_id` are dicts or Series keyed by participant.
    `perms` holds 0-based permutations of the participants, in their order
    of first appearance in `id`.
    """
    id = np.asarray(id, dtype=str)
    participants = list(pd.unique(id))
    lab = np.array([str(env_by_id[p]) for p in participants])
    pos = {p: i for i, p in enumerate(participants)}
    row = np.array([pos[i] for i in id])
    if candidates is None:
        candidates = tested_everywhere(R, lab[row])

    def stat(l):
        tp = leaders(R, l[row], candidates) if top is None else list(top)
        return top_set_deviance(R, l[row], tp)

    obs = stat(lab)
    top_obs = leaders(R, lab[row], candidates) if top is None else list(top)

    if perms is None and nperm > 0:
        st = None if strata_by_id is None else [strata_by_id[p] for p in participants]
        perms = permutation_draws(len(participants), st, nperm, seed)

    # compare chi-squared P-values on the log scale, as in R, since the
    # degrees of freedom can change between permutations
    def neglogp(x):
        # a set of one variety has no degrees of freedom and no G x E, so P = 1
        if x["df"] < 1:
            return 0.0
        return -stats.chi2.logsf(x["deviance"], x["df"])

    p_perm = np.nan
    n_valid = 0
    if perms is not None:
        st = []
        for p in np.asarray(perms):
            try:
                st.append(neglogp(stat(lab[p])))
            except Exception:
                st.append(np.nan)
        st = np.array(st, dtype=float)
        n_valid = int(np.sum(~np.isnan(st)))
        p_perm = (np.sum(st[~np.isnan(st)] >= neglogp(obs) - 1e-9) + 1) / (n_valid + 1)

    return pd.DataFrame([{
        "rule": "leaders of each environment" if top is None else f"first {len(top)}",
        "top_set": ", ".join(top_obs),
        "n_participants": len(participants),
        "n_rankings": len(rank_matrix(R)),
        "deviance": obs["deviance"],
        "df": obs["df"],
        "p_chisq": float(np.exp(-neglogp(obs))),
        "p_permutation": p_perm,
        "nperm": n_valid}])


def all_varieties_test(R, id, env_by_id, strata_by_id=None, nperm=199, seed=1, perms=None):
    """Test of G x E over all varieties, with the same permutations."""
    out = top_set_test(R, id, env_by_id, top=list(rank_matrix(R).columns),
                       strata_by_id=strata_by_id, nperm=nperm, seed=seed, perms=perms)
    out["rule"] = "all varieties"
    out["top_set"] = ""
    return out


# Description -----------------------------------------------------------------

def leaders_by_environment(R, env, top):
    """Order of the top set in each environment (leaders_by_environment in R)."""
    Rm = rank_matrix(R)
    env = np.asarray(env, dtype=str)
    worth, pairs = [], []
    for e in _sorted_unique(env):
        x = Rm[env == e].reset_index(drop=True)
        co = pl.coef(_pl(x), log=True)
        tp = [t for t in top if t in co.index]
        lw = co[tp] - co[tp[0]]
        order = [lw.index[i] for i in sorted(range(len(lw)), key=lambda i: -lw.iloc[i])]
        for t in tp:
            worth.append({"environment": e, "n_rankings": len(x), "item": t,
                          "log_worth": float(lw[t]), "rank": order.index(t) + 1})
        for a, b in itertools.combinations(tp, 2):
            pairs.append({"environment": e, "item_a": a, "item_b": b,
                          "p_a_over_b": 1 / (1 + np.exp(lw[b] - lw[a]))})
    return {"worth": pd.DataFrame(worth), "pairs": pd.DataFrame(pairs)}


def top_set_tree(R, id, covariates, top=None, ref=None, alpha=0.05, minsize=50):
    """Plackett-Luce tree with instability tests on a set of varieties.

    Only the tree over all varieties (top=None) is available in Python. The
    port ignores parm, so a top set raises NotImplementedError.
    """
    if top is not None:
        raise NotImplementedError(
            "pyPlackettLuce v0.4.5.0 ignores parm in pltree(), so the instability "
            "tests would use every variety. Run top_set_tree() with a top set in R.")
    id = np.asarray(id, dtype=str)
    participants = list(pd.unique(id))
    pos = {p: i for i, p in enumerate(participants)}
    G = pl.group(R, np.array([pos[i] + 1 for i in id]))
    d = covariates.reset_index(drop=True).copy()
    d.insert(0, "G", G)
    f = "G ~ " + " + ".join(covariates.columns)
    args = dict(data=d, alpha=alpha, minsize=minsize)
    if ref is not None:
        args["ref"] = ref
    tree = pl.pltree(f, **args)
    test = tree.info(1)["test"]
    pv = test.loc["p.value"]
    j = int(np.nanargmin(pv.to_numpy(dtype=float)))
    root = tree.node(1)
    split = "none" if root.terminal else covariates.columns[root.split.varid]
    return {"tree": tree,
            "summary": pd.DataFrame([{
                "tests_on": "all varieties" if top is None else ", ".join(top),
                "n_participants": len(participants),
                "terminal_nodes": len(tree.nodeids(terminal=True)),
                "first_split": split,
                "lowest_p_variable": pv.index[j],
                "lowest_p": float(pv.iloc[j])}])}


# Power -----------------------------------------------------------------------

def simulate_rankings(R, env, mu, tau, rng=None):
    """Rankings simulated with G x E on the design of observed rankings."""
    rng = np.random.default_rng() if rng is None else rng
    Rm = rank_matrix(R)
    items = list(Rm.columns)
    env = np.asarray(env, dtype=str)
    envs = _sorted_unique(env)
    sd = np.array([tau[i] for i in items])
    theta = np.array([mu[i] for i in items])[:, None] + \
        rng.normal(0, 1, (len(items), len(envs))) * sd[:, None]
    e = np.array([envs.index(x) for x in env])
    out = np.zeros(Rm.shape)
    M = Rm.to_numpy()
    for r in range(len(M)):
        it = np.flatnonzero(M[r] > 0)
        u = theta[it, e[r]] - np.log(-np.log(rng.uniform(size=len(it))))
        out[r, it] = stats.rankdata(-u)
    return pl.as_rankings(pd.DataFrame(out, columns=items))


def power_top_set(R, env, k_true, tau, sizes=(2, 3, 5), nsim=40, seed=1, simulated=None):
    """Power of tests on the first k varieties (power_top_set in R)."""
    env = np.asarray(env, dtype=str)
    cand = tested_everywhere(R, env)
    co = pl.coef(pl.PlackettLuce(R), log=True)
    mu = co - co.mean()
    lead_true = top_set(R, cand, max(1, k_true))
    t = pd.Series(0.0, index=mu.index)
    if k_true > 0:
        t[lead_true] = tau
    if simulated is None:
        rng = np.random.default_rng(seed)
        simulated = [simulate_rankings(R, env, mu, t, rng) for _ in range(nsim)]
    rows = []
    for s, Rs in enumerate(simulated, start=1):
        cs = tested_everywhere(Rs, env)
        row = {"simulation": s, "k_true": k_true, "tau": tau}
        for k in sizes:
            d = top_set_deviance(Rs, env, top_set(Rs, cs, k))
            row[f"p_first_{k}"] = stats.chi2.sf(d["deviance"], d["df"])
        a = all_varieties_deviance(Rs, env)
        row["p_all_varieties"] = stats.chi2.sf(a["deviance"], a["df"])
        rows.append(row)
    return pd.DataFrame(rows)


def power_summary(sims, alpha=0.05):
    """Share of simulations with P < alpha, by test."""
    out = {"k_true": sims["k_true"].iloc[0], "tau": sims["tau"].iloc[0],
           "n_simulations": len(sims)}
    for c in [c for c in sims.columns if c.startswith("p_")]:
        out[c.replace("p_", "power_", 1)] = float(np.mean(sims[c] < alpha))
    return pd.DataFrame([out])
