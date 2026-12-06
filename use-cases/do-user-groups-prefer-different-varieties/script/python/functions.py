# Functions for the use case "Do different groups of users prefer different varieties?"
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
# Decision record: decisions/socioeconomic-heterogeneity.md, decisions/ranking.md
#
# Scientific intent, approach, assumptions, alternatives and limits are those
# of script/helper/functions.R. Read them there.
#
# What is not translated
#   cluster_varsel() runs model-based clustering with variable selection
#   through the R package VarSelLCM, which has no Python port. It raises an
#   error here. Run it in R, or pass its labels to the functions below. The
#   Gower and PAM search and the FAMD scores, kept in R for comparison, are
#   translated (daisy, pam and FAMD written out to match the R packages
#   cluster and FactoMineR).
#
# Bootstraps and permutations take NumPy draws by default, so p-values and
# stability differ from R within sampling error. The functions accept the
# resamples or permutations to use (`draws`, `perms`), which is how the
# parity test reproduces R exactly. script/other-language/user_groups.py is
# an older reference run, written before the ports, and not a checked
# translation.

import itertools
import warnings

import numpy as np
import pandas as pd
from scipy import stats

import pyplackettluce as pl
import pygosset as pg


# Rankings --------------------------------------------------------------------

def build_rankings(data, items, input):
    """Build tricot rankings and keep the valid rows (build_rankings in R)."""
    R = pg.rank_tricot(data=data, items=list(items), input=list(input),
                       validate_rankings=True)
    valid = (np.asarray(R.as_matrix()) > 0).sum(axis=1) >= 2
    return {"rankings": R[valid], "valid": valid}


def _rows(group):
    """Row indices per group, in sorted group order, as split() in R."""
    g = pd.Series(np.asarray(group))
    return {k: np.asarray(v) for k, v in sorted(g.groupby(g).indices.items(),
                                                 key=lambda kv: str(kv[0]))}


def _split_sorted(group):
    g = np.asarray(group)
    keys = sorted(pd.unique(g), key=lambda x: (str(type(x)), x))
    return {k: np.flatnonzero(g == k) for k in keys}


# Cluster agreement and search -----------------------------------------------

def adjusted_rand(a, b):
    """Adjusted Rand index between two partitions (adjusted_rand in R)."""
    tab = pd.crosstab(np.asarray(a), np.asarray(b)).to_numpy(dtype=float)
    n = tab.sum()

    def comb2(x):
        return x * (x - 1) / 2

    sum_ij = comb2(tab).sum()
    sum_a = comb2(tab.sum(axis=1)).sum()
    sum_b = comb2(tab.sum(axis=0)).sum()

    expected = sum_a * sum_b / comb2(n)
    maximum = (sum_a + sum_b) / 2

    if maximum == expected:
        return 1.0

    return (sum_ij - expected) / (maximum - expected)


def daisy(x, metric="gower"):
    """Dissimilarity matrix as cluster::daisy() computes it.

    Gower: numeric columns scaled by their range, factors 0 or 1, averaged
    over variables. Euclidean: plain distance on numeric columns, unscaled.
    """
    x = pd.DataFrame(x).reset_index(drop=True)
    n = len(x)
    if metric == "euclidean":
        a = x.to_numpy(dtype=float)
        return np.sqrt(((a[:, None, :] - a[None, :, :]) ** 2).sum(axis=2))
    if metric != "gower":
        raise ValueError("metric must be 'gower' or 'euclidean'")
    d = np.zeros((n, n))
    for c in x.columns:
        v = x[c]
        if pd.api.types.is_numeric_dtype(v) and not pd.api.types.is_bool_dtype(v):
            a = v.to_numpy(dtype=float)
            rng = a.max() - a.min()
            d += np.abs(a[:, None] - a[None, :]) / (rng if rng > 0 else 1)
        else:
            a = v.astype(str).to_numpy()
            d += (a[:, None] != a[None, :]).astype(float)
    return d / x.shape[1]


def pam(d, k):
    """Partitioning around medoids, BUILD then SWAP, as cluster::pam().

    Returns 1-based cluster labels numbered by the order of their medoids'
    first appearance, the medoids (0-based) and the average silhouette width.
    """
    d = np.asarray(d, dtype=float)
    n = d.shape[0]

    # BUILD
    med = [int(np.argmin(d.sum(axis=1)))]
    dnear = d[:, med[0]].copy()
    for _ in range(1, k):
        gain = np.array([np.maximum(dnear - d[:, j], 0).sum() if j not in med
                         else -np.inf for j in range(n)])
        j = int(np.argmax(gain))
        med.append(j)
        dnear = np.minimum(dnear, d[:, j])

    # SWAP
    while True:
        dm = d[:, med]
        order = np.argsort(dm, axis=1)
        dn = dm[np.arange(n), order[:, 0]]
        ds = dm[np.arange(n), order[:, 1]] if k > 1 else np.full(n, np.inf)
        best, best_swap = -1e-10 * d.max(), None
        for i_m, m in enumerate(med):
            near_m = order[:, 0] == i_m
            for h in range(n):
                if h in med:
                    continue
                dh = d[:, h]
                delta = np.where(near_m, np.minimum(dh, ds) - dn,
                                 np.minimum(dh - dn, 0)).sum()
                if delta < best:
                    best, best_swap = delta, (i_m, h)
        if best_swap is None:
            break
        med[best_swap[0]] = best_swap[1]

    dm = d[:, med]
    lab0 = np.argmin(dm, axis=1)
    lab0[med] = np.arange(k)

    # number clusters in order of appearance of their members, as R does
    order_seen = list(dict.fromkeys(lab0))
    relabel = {c: i + 1 for i, c in enumerate(order_seen)}
    labels = np.array([relabel[c] for c in lab0])
    medoids = [med[c] for c in order_seen]

    return {"clustering": labels, "medoids": medoids,
            "silhouette": silhouette_width(d, labels)}


def silhouette_width(d, labels):
    """Average silhouette width, as fit$silinfo$avg.width in R."""
    labels = np.asarray(labels)
    ks = np.unique(labels)
    if len(ks) < 2:
        return np.nan
    s = np.zeros(len(labels))
    for i in range(len(labels)):
        own = labels == labels[i]
        if own.sum() == 1:
            s[i] = 0
            continue
        a = d[i, own].sum() / (own.sum() - 1)
        b = min(d[i, labels == k].mean() for k in ks if k != labels[i])
        s[i] = (b - a) / max(a, b) if max(a, b) > 0 else 0
    return float(s.mean())


def bootstrap_draws(n, nboot, seed=1):
    """Resamples of rows (0-based indices), one row per resample."""
    return np.random.default_rng(seed).integers(0, n, size=(nboot, n))


def cluster_search(covariates, k=(2, 3, 4, 5), nboot=30, min_share=0.10,
                   min_stability=0.75, metric="gower", seed=1, draws=None):
    """Gower (or Euclidean) distance and PAM with a stability search.

    Translates cluster_search() in R. `draws`, if given, is a dict from k to
    a matrix of 0-based resampled rows.
    """
    covariates = pd.DataFrame(covariates).reset_index(drop=True)
    d = daisy(covariates, metric)
    n = len(covariates)
    rng = np.random.default_rng(seed)

    labels = {}
    crit = []
    for kk in k:
        fit = pam(d, kk)
        lab = fit["clustering"]
        labels[kk] = lab
        dr = draws[kk] if draws is not None else rng.integers(0, n, size=(nboot, n))
        ari = []
        for i in dr:
            db = daisy(covariates.iloc[i], metric)
            lb = pam(db, kk)["clustering"]
            ari.append(adjusted_rand(lab[i], lb))
        crit.append({"k": kk, "silhouette": fit["silhouette"],
                     "stability": float(np.mean(ari)),
                     "min_share": np.bincount(lab)[1:].min() / n})

    crit = pd.DataFrame(crit)
    crit["defensible"] = (crit["stability"] >= min_stability) & (crit["min_share"] >= min_share)

    if crit["defensible"].any():
        ok = crit[crit["defensible"]].copy()
        ok["_s"] = ok["stability"].round(2)
        ok = ok.sort_values(["_s", "silhouette", "k"], ascending=[False, False, True])
        chosen = int(ok["k"].iloc[0])
    else:
        chosen = None
        print("no cluster solution meets the stability and representation criteria")

    return {"criteria": crit, "k": chosen, "labels": labels}


def cluster_varsel(covariates, k=(2, 3, 4, 5), criterion="ICL", seed=1):
    """Not translated. VarSelLCM has no Python port.

    Run cluster_varsel() in R (script/helper/functions.R) and pass its labels
    to the other functions.
    """
    raise NotImplementedError(
        "cluster_varsel() needs the R package VarSelLCM, which has no Python "
        "port. Run it in R and pass its labels on, or report that the default "
        "clustering step was not run.")


def variable_influence(covariates, labels, cluster_fun, max_factor_ari=0.8,
                       min_loo_ari=0.5):
    """Which variables drive a partition (variable_influence in R)."""
    covariates = pd.DataFrame(covariates).reset_index(drop=True)
    vs = list(covariates.columns)

    loo = [adjusted_rand(labels, cluster_fun(covariates[[u for u in vs if u != v]]))
           if len(vs) >= 2 else np.nan for v in vs]
    reproduced = [np.nan if pd.api.types.is_numeric_dtype(covariates[v])
                  else adjusted_rand(labels, covariates[v]) for v in vs]

    out = pd.DataFrame({"variable": vs, "ari_without": loo,
                        "ari_with_variable": reproduced})
    out["drives_partition"] = ((out["ari_with_variable"].notna() &
                                (out["ari_with_variable"] > max_factor_ari)) |
                               (out["ari_without"].notna() &
                                (out["ari_without"] < min_loo_ari)))

    if out["drives_partition"].any():
        warnings.warn("the partition is driven by: " +
                      ", ".join(out["variable"][out["drives_partition"]]) +
                      ". Check whether this is the structure you want, or use "
                      "a method that weighs variables by relevance "
                      "(cluster_varsel)")
    return out


def famd_scores(covariates, ncp=None):
    """FAMD component scores, as FactoMineR::FAMD() computes them.

    Numeric columns are standardised (variance with 1/n), categories become
    indicators scaled by the square root of their proportion, and the
    principal components are taken with equal row weights. Component signs
    are arbitrary, as in any PCA.
    """
    x = pd.DataFrame(covariates).reset_index(drop=True)
    n = len(x)
    blocks = []
    for c in x.columns:
        v = x[c]
        if pd.api.types.is_numeric_dtype(v) and not pd.api.types.is_bool_dtype(v):
            a = v.to_numpy(dtype=float)
            blocks.append(((a - a.mean()) / a.std())[:, None])
        else:
            dmy = pd.get_dummies(v.astype(str)).to_numpy(dtype=float)
            p = dmy.mean(axis=0)
            blocks.append((dmy - p) / np.sqrt(p))
    Z = np.hstack(blocks)
    U, s, Vt = np.linalg.svd(Z / np.sqrt(n), full_matrices=False)
    eig = s ** 2
    keep = eig > 1e-10
    eig = eig[keep]
    coord = (U[:, keep] * s[keep]) * np.sqrt(n)

    if ncp is None:
        ncp = max(1, int((eig > 1).sum()))

    scores = pd.DataFrame(coord[:, :ncp],
                          columns=[f"Dim.{i + 1}" for i in range(ncp)])
    scores.attrs["eigenvalues"] = eig
    return scores


def cluster_profile(covariates, group):
    """Mean of numeric covariates and shares of categories per cluster."""
    covariates = pd.DataFrame(covariates).reset_index(drop=True)
    g = pd.Series(np.asarray(group))
    rows = []
    for v in covariates.columns:
        x = covariates[v]
        if pd.api.types.is_numeric_dtype(x):
            m = x.groupby(g).mean()
            rows.append(pd.DataFrame([m.to_numpy()], columns=m.index).assign(variable=v))
        else:
            tab = pd.crosstab(x, g, normalize="columns")
            df = tab.reset_index(drop=True)
            df["variable"] = [f"{v} = {lvl}" for lvl in tab.index]
            rows.append(df)
    out = pd.concat(rows, ignore_index=True)
    cols = [c for c in out.columns if c != "variable"]
    out = out[["variable"] + cols]
    out.columns = ["variable"] + [f"cluster_{c}" for c in cols]
    return out


# Preference tests --------------------------------------------------------------

def _loglik(R, weights=None):
    return pl.PlackettLuce(R, weights=weights).loglik


def preference_heterogeneity(R, group, nperm=200, seed=1, perms=None):
    """One model for everyone against one model per group.

    Translates preference_heterogeneity() in R, with the likelihood-ratio
    test of gosset and a permutation test. `perms`, if given, is a matrix of
    0-based permutations of the rows.
    """
    group = np.asarray(group)
    G = pl.group(R, np.arange(1, len(R) + 1))
    lr = pg.likelihood_ratio(G, split=group)

    ll_all = _loglik(R)

    def fit_dev(g):
        ll_g = sum(_loglik(R[i]) for i in _split_sorted(g).values())
        return -2 * (ll_all - ll_g)

    obs = fit_dev(group)

    if perms is None:
        rng = np.random.default_rng(seed)
        perms = [rng.permutation(len(group)) for _ in range(nperm)]
    perm = np.array([fit_dev(group[p]) for p in perms])

    return pd.DataFrame({"deviance": [obs],
                         "df": [float(lr["DF_delta"].iloc[0])],
                         "p_chisq": [float(lr["Pr(>Chisq)"].iloc[0])],
                         "p_permutation": [((perm >= obs).sum() + 1) / (len(perm) + 1)]})


def worth_by_group(R, group, ref):
    """Log-worth per group relative to a reference item."""
    out = {}
    for g, i in _split_sorted(group).items():
        co = pd.Series(pl.coef(pl.PlackettLuce(R[i]), ref=ref, log=True))
        out[f"cluster_{g}"] = co
    out = pd.DataFrame(out)
    return out.rename_axis("item").reset_index()


def pairwise_heterogeneity(R, group):
    """Likelihood-ratio test for every pair of clusters."""
    group = np.asarray(group)
    rows = []
    for a, b in itertools.combinations(sorted(pd.unique(group)), 2):
        keep = np.isin(group, [a, b])
        Rj = R[keep]
        G = pl.group(Rj, np.arange(1, len(Rj) + 1))
        lr = pg.likelihood_ratio(G, split=group[keep])
        rows.append({"cluster_a": a, "cluster_b": b,
                     "deviance": float(lr["deviance"].iloc[0]),
                     "df": float(lr["DF_delta"].iloc[0]),
                     "p_value": float(lr["Pr(>Chisq)"].iloc[0])})
    return pd.DataFrame(rows)


# Predefined groups -------------------------------------------------------------

def group_eligibility(group, min_n=20, exclude=("Not specified", "")):
    """Answers per group, and which groups have enough to be compared."""
    g = pd.Series(group).dropna().astype(str)
    tb = g.value_counts().sort_index()
    labelled = tb[~tb.index.isin(exclude)].sum()

    out = pd.DataFrame({"group": tb.index, "n": tb.to_numpy(),
                        "share": tb.to_numpy() / labelled})
    out["eligible"] = (out["n"] >= min_n) & ~out["group"].isin(exclude)
    out["reason"] = np.where(out["group"].isin(exclude), "no_label",
                             np.where(out["n"] < min_n, "too_few", "ok"))
    out.loc[out["group"].isin(exclude), "share"] = np.nan

    return out.sort_values("n", ascending=False, kind="stable").reset_index(drop=True)


def confounding_check(group, stratum, max_v=0.3):
    """Cramer's V between group and stratum, with a warning when high."""
    tab = pd.crosstab(pd.Series(np.asarray(group), name="group"),
                      pd.Series(np.asarray(stratum), name="stratum"))
    chi = stats.chi2_contingency(tab.to_numpy(), correction=False)[0]
    v = float(np.sqrt(chi / (tab.to_numpy().sum() * (min(tab.shape) - 1))))

    if v > max_v:
        warnings.warn(f"group and stratum are associated (Cramer's V = "
                      f"{v:.2f}). Read group differences from "
                      "stratified_heterogeneity()")

    return {"counts": tab, "cramers_v": v, "confounded": v > max_v}


def cell_loglik(R, cell):
    """Summed log-likelihood and parameters of one model per cell."""
    ll, df = 0.0, 0.0
    for i in _split_sorted(cell).values():
        l = pl.logLik(pl.PlackettLuce(R[i]))
        ll += float(l)
        df += l.df
    return ll, df


def stratification_perms(group, stratum, nperm, seed=1):
    """Permutations of the group within each stratum (0-based row indices)."""
    rng = np.random.default_rng(seed)
    idx = list(_split_sorted(stratum).values())
    out = []
    for _ in range(nperm):
        p = np.arange(len(group))
        for i in idx:
            p[i] = i[rng.permutation(len(i))]
        out.append(p)
    return out


def stratified_heterogeneity(R, group, stratum, min_cell=10, nperm=200,
                             seed=1, perms=None):
    """Test the group within strata, so a site effect is not read as a group effect.

    Translates stratified_heterogeneity() in R. `perms`, if given, are
    permutations of the kept rows within strata (0-based).
    """
    group = np.asarray(group).astype(str)
    stratum = np.asarray(stratum).astype(str)

    cells = pd.crosstab(stratum, group)
    ok = [s for s in cells.index if (cells.loc[s] >= min_cell).all()]
    dropped = [s for s in cells.index if s not in ok]

    if not ok:
        raise ValueError(f"no stratum has at least {min_cell} answers in every group")

    keep = np.isin(stratum, ok)
    R = R[keep]
    group = group[keep]
    stratum = stratum[keep]

    l0, d0 = cell_loglik(R, stratum)

    def dev(g):
        l1, d1 = cell_loglik(R, np.char.add(np.char.add(stratum, "::"), g))
        return 2 * (l1 - l0), d1 - d0

    obs, df = dev(group)

    p_perm = np.nan
    if nperm > 0 or perms is not None:
        if perms is None:
            perms = stratification_perms(group, stratum, nperm, seed)
        perm = np.array([dev(group[p])[0] for p in perms])
        p_perm = ((perm >= obs).sum() + 1) / (len(perm) + 1)

    return pd.DataFrame({"deviance": [obs], "df": [df],
                         "p_chisq": [stats.chi2.sf(obs, df)],
                         "p_permutation": [p_perm], "n": [len(R)],
                         "strata_used": [", ".join(ok)],
                         "strata_dropped": [", ".join(dropped)]})


def worth_with_intervals(R, group, ref, level=0.95):
    """Log-worth per group with quasi-standard errors and the n behind it."""
    z = stats.norm.ppf(1 - (1 - level) / 2)
    M = np.asarray(R.as_matrix())
    items_all = list(R.items)
    out = []
    for g, i in _split_sorted(np.asarray(group).astype(str)).items():
        m = pl.PlackettLuce(R[i])
        est = pd.Series(pl.coef(m, ref=ref, log=True))
        est = est[~est.index.str.startswith("tie")]
        try:
            qv = pl.qvcalc(m, ref=ref).qvframe
            qse = qv["quasiSE"].reindex(est.index).to_numpy()
        except Exception:
            warnings.warn("quasi-standard errors could not be computed for a "
                          "group, estimates are reported without them")
            qse = np.full(len(est), np.nan)
        cols = [items_all.index(it) for it in est.index]
        out.append(pd.DataFrame({"group": g, "n": len(i), "item": est.index,
                                 "estimate": est.to_numpy(), "quasi_se": qse,
                                 "lower": est.to_numpy() - z * qse,
                                 "upper": est.to_numpy() + z * qse,
                                 "n_ranked": (M[i][:, cols] > 0).sum(axis=0)}))
    return pd.concat(out, ignore_index=True)


def agreement_between_groups(R, group, top=3):
    """Kendall tau between group worths and the overlap of their top items."""
    w = {}
    for g, i in _split_sorted(np.asarray(group).astype(str)).items():
        x = pd.Series(pl.coef(pl.PlackettLuce(R[i]), log=False))
        w[g] = x[~x.index.str.startswith("tie")]
    rows = []
    for a, b in itertools.combinations(list(w), 2):
        common = [it for it in w[a].index if it in w[b].index]
        ta = w[a][common].sort_values(ascending=False, kind="stable").index[:top]
        tb = w[b][common].sort_values(ascending=False, kind="stable").index[:top]
        rows.append({"group_a": a, "group_b": b,
                     "kendall_tau": stats.kendalltau(w[a][common], w[b][common])[0],
                     "shared_top": len(set(ta) & set(tb)), "top": top})
    return pd.DataFrame(rows)


def balanced_ranking(R, group):
    """Pooled ranking beside one where every group has the same total weight."""
    g = pd.Series(np.asarray(group))
    n = g.value_counts()
    wt = 1 / g.map(n).to_numpy(dtype=float)
    wt = wt / wt.mean()

    wp = pd.Series(pl.coef(pl.PlackettLuce(R), log=False))
    wb = pd.Series(pl.coef(pl.PlackettLuce(R, weights=wt), log=False))
    items = [it for it in wp.index if not it.startswith("tie")]

    out = pd.DataFrame({"item": items,
                        "worth_pooled": 100 * wp[items].to_numpy() / wp[items].sum(),
                        "worth_balanced": 100 * wb[items].to_numpy() / wb[items].sum()})
    out["rank_pooled"] = out["worth_pooled"].rank(ascending=False, method="min").astype(int)
    out["rank_balanced"] = out["worth_balanced"].rank(ascending=False, method="min").astype(int)

    return out.sort_values("rank_balanced", kind="stable").reset_index(drop=True)
