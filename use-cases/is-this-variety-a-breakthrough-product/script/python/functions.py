# Functions for the use case "Is this variety a breakthrough product?"
# Python translation of script/helper/functions.R
#
# The R script is the source of truth. This file translates it function by
# function, with pyPlackettLuce and pygosset for the preference step, for
# people and AI agents that cannot run R. tests/test_python_parity.py checks
# it against the reference outputs that tests/make-reference.R writes.
# Change the R script first, regenerate the reference, then update this
# file until the parity test passes.
#
# Status: tested against R on synthetic data (tests/test_python_parity.py)
# Decision record: decisions/breakthrough-product.md
#
# Scientific intent, approach, assumptions, alternatives and limits are those
# of script/helper/functions.R. Read them there.
#
# The bootstrap of farms takes NumPy draws by default, so its interval
# differs from R within sampling error. breakthrough_table() accepts the
# resampled farms to use (`draws`), which is how the parity test reproduces
# R exactly. script/other-language/ holds an older Python reference run,
# written before the ports, and not a checked translation.

import numpy as np
import pandas as pd
from scipy import stats

import pyplackettluce as pl
import pygosset as pg


def connected_to_check(farm, genotype, check):
    """Genotypes linked to the check through farms that grew both."""
    farm = np.asarray(farm)
    genotype = np.asarray(genotype)
    seen = [check]
    new = [check]
    while new:
        f = set(farm[np.isin(genotype, new)])
        hit = list(dict.fromkeys(genotype[np.isin(farm, list(f))]))
        new = [g for g in hit if g not in seen]
        seen += new
    return seen


def _ols(X, y):
    """lm() fit dropping aliased columns in order, as R does."""
    # Gram-Schmidt in column order, dropping a column whose residual on the
    # previous ones is negligible (the tolerance of R's dqrdc2, 1e-7)
    keep, Q = [], []
    for j in range(X.shape[1]):
        x = X[:, j].astype(float)
        r = x.copy()
        for q in Q:
            r -= (q @ r) * q
        nx = np.linalg.norm(x)
        if nx > 0 and np.linalg.norm(r) > 1e-7 * nx:
            keep.append(j)
            Q.append(r / np.linalg.norm(r))
    Xk = X[:, keep]
    XtX_inv = np.linalg.inv(Xk.T @ Xk)
    b = XtX_inv @ Xk.T @ y
    coef = np.full(X.shape[1], np.nan)
    coef[keep] = b
    v = np.full(X.shape[1], np.nan)
    v[keep] = np.diag(XtX_inv)
    res = y - Xk @ b
    return coef, v, res, len(y) - len(keep)


def _farms_with_two(d):
    c = d["farm"].value_counts()
    return d[d["farm"].isin(c.index[c >= 2])]


def trial_contrasts(data, check, quiet=False):
    """Log-yield contrast of each genotype with the check, per trial."""
    rows, skipped = [], []
    rss, dfres = 0.0, 0

    for tr in sorted(pd.unique(data["trial"])):
        d = data[data["trial"] == tr]
        n_in = len(d)
        d = d[d["yield"].notna() & (d["yield"] > 0)]
        d = _farms_with_two(d)

        if check not in set(d["genotype"]):
            skipped.append((tr, "check not grown"))
            continue

        d = d[d["genotype"].isin(connected_to_check(d["farm"], d["genotype"], check))]
        d = _farms_with_two(d)

        items = [check] + sorted(set(d["genotype"]) - {check})
        if len(items) < 2:
            skipped.append((tr, "no variety shares a farm network with the check"))
            continue

        farms = sorted(pd.unique(d["farm"]))
        g = d["genotype"].to_numpy()
        f = d["farm"].to_numpy()
        X = np.column_stack([np.ones(len(d))] +
                            [(g == it).astype(float) for it in items[1:]] +
                            [(f == fa).astype(float) for fa in farms[1:]])
        coef, v, res, df = _ols(X, np.log(d["yield"].to_numpy(dtype=float)))
        b = coef[1:len(items)]

        if np.isnan(b).any():
            skipped.append((tr, "contrasts to the check not estimable"))
            continue

        rss += (res ** 2).sum()
        dfres += df
        counts = d["genotype"].value_counts()
        rows.append(pd.DataFrame({"trial": tr, "genotype": items[1:], "d": b,
                                  "v": v[1:len(items)],
                                  "n_plots": counts[items[1:]].to_numpy(),
                                  "plots_in": n_in, "plots_used": len(d)}))

    out = pd.concat(rows, ignore_index=True) if rows else pd.DataFrame()
    sigma2 = rss / dfres if dfres > 0 else np.nan
    if len(out):
        out["se"] = np.sqrt(sigma2 * out["v"])
        out = out.drop(columns="v")

    skipped = pd.DataFrame(skipped, columns=["trial", "reason"])
    if len(skipped) and not quiet:
        print("Trials left out of step 1: " +
              ", ".join(f"{t} ({r})" for t, r in skipped.itertuples(index=False)))

    out.attrs["skipped"] = skipped
    out.attrs["sigma2"] = sigma2
    return out


def pool_trials(contrasts):
    """Random-effects pooling of the trial contrasts (DerSimonian-Laird)."""
    rows = []
    for g, x in sorted(contrasts.groupby("genotype"), key=lambda kv: kv[0]):
        w = 1 / x["se"].to_numpy() ** 2
        d = x["d"].to_numpy()
        k = len(x)
        mu_f = (w * d).sum() / w.sum()
        tau2 = 0.0
        if k > 1:
            q = (w * (d - mu_f) ** 2).sum()
            tau2 = max(0.0, (q - (k - 1)) / (w.sum() - (w ** 2).sum() / w.sum()))
        ws = 1 / (x["se"].to_numpy() ** 2 + tau2)
        rows.append({"genotype": g, "log_gain": (ws * d).sum() / ws.sum(),
                     "se": np.sqrt(1 / ws.sum()), "tau2": tau2, "n_trials": k,
                     "n_plots": int(x["n_plots"].sum())})
    return pd.DataFrame(rows)


def reliability_normal(log_gain, sd_diff, threshold=0):
    """Probability that the variety beats the check by the threshold on a farm."""
    return stats.norm.cdf((np.asarray(log_gain) - np.log1p(threshold)) / np.asarray(sd_diff))


def wilson(x, n, level=0.95):
    """Wilson score interval of a proportion."""
    if n == 0:
        return (np.nan, np.nan)
    z = stats.norm.ppf(1 - (1 - level) / 2)
    p = x / n
    centre = (p + z ** 2 / (2 * n)) / (1 + z ** 2 / n)
    half = z * np.sqrt(p * (1 - p) / n + z ** 2 / (4 * n ** 2)) / (1 + z ** 2 / n)
    return (centre - half, centre + half)


def direct_reliability(data, check, threshold=0.25):
    """Share of farms where the variety beats the check, counted directly."""
    data = data.assign(key=data["trial"].astype(str) + "::" + data["farm"].astype(str))
    chk = data[data["genotype"] == check].groupby("key")["yield"].mean().rename("check_yield")
    rows = []
    for g in sorted(set(data["genotype"]) - {check}):
        x = data[data["genotype"] == g].groupby("key")["yield"].mean()
        x = pd.concat([x, chk], axis=1, join="inner")
        n = len(x)
        win0 = int((x["yield"] > x["check_yield"]).sum())
        wint = int(((x["yield"] >= (1 + threshold) * x["check_yield"]) & (x["yield"] > 0)).sum())
        lo, hi = wilson(wint, n)
        rows.append({"genotype": g, "n_pairs": n, "wins": win0, "wins_threshold": wint,
                     "direct_rel": win0 / n if n else np.nan,
                     "direct_rel_threshold": wint / n if n else np.nan,
                     "direct_lower": lo, "direct_upper": hi})
    return pd.DataFrame(rows)


def harvest_failure(data):
    """Plots harvested with zero yield, per genotype."""
    g = data.groupby("genotype")["yield"]
    return pd.DataFrame({"genotype": g.size().index, "n_plots_all": g.size().to_numpy(),
                         "n_failed": g.apply(lambda y: (y <= 0).sum()).to_numpy(),
                         "share_failed": g.apply(lambda y: (y <= 0).mean()).to_numpy()})


def farm_draws(data, nboot, seed=1):
    """Resamples of farms within each trial, as lists of trial::farm keys."""
    rng = np.random.default_rng(seed)
    d = data[data["yield"].notna()]
    key = (d["trial"].astype(str) + "::" + d["farm"].astype(str)).drop_duplicates()
    trial = d.loc[key.index, "trial"]
    keys = {t: key[trial == t].to_numpy() for t in sorted(pd.unique(trial))}
    return [np.concatenate([k[rng.integers(0, len(k), len(k))] for k in keys.values()])
            for _ in range(nboot)]


def breakthrough_table(data, check, threshold=0.25, nboot=200, min_plots=30,
                       min_pairs=16, p_supported=0.8, seed=1, draws=None):
    """Gain over the check, reliabilities and a verdict per variety.

    `draws`, if given, is a list of resamples, each an array of trial::farm
    keys, used in place of new bootstrap draws.
    """
    data = data.loc[data["yield"].notna(), ["trial", "farm", "genotype", "yield"]].reset_index(drop=True)

    con = trial_contrasts(data, check)
    if len(con) == 0:
        raise ValueError(f"no trial has data on the check {check}")

    sigma2 = con.attrs["sigma2"]
    res = pool_trials(con)
    z = stats.norm.ppf(0.975)

    res["gain_ratio"] = np.exp(res["log_gain"])
    res["lower"] = np.exp(res["log_gain"] - z * res["se"])
    res["upper"] = np.exp(res["log_gain"] + z * res["se"])
    res["p_mean_gain"] = stats.norm.cdf((res["log_gain"] - np.log1p(threshold)) / res["se"])
    res["sd_diff"] = np.sqrt(2 * sigma2 + res["tau2"])
    res["rel"] = reliability_normal(res["log_gain"], res["sd_diff"], 0)
    res["rel_threshold"] = reliability_normal(res["log_gain"], res["sd_diff"], threshold)

    data["key"] = data["trial"].astype(str) + "::" + data["farm"].astype(str)
    rows = data.groupby("key").indices
    if draws is None:
        draws = farm_draws(data, nboot, seed)

    boot = []
    for pick in draws:
        idx = [rows[k] for k in pick]
        bd = data.iloc[np.concatenate(idx)].copy()
        bd["farm"] = np.repeat(np.arange(1, len(idx) + 1), [len(i) for i in idx])
        bc = trial_contrasts(bd, check, quiet=True)
        out = np.full(len(res), np.nan)
        if len(bc):
            bp = pool_trials(bc)
            r = reliability_normal(bp["log_gain"], np.sqrt(2 * bc.attrs["sigma2"] + bp["tau2"]), threshold)
            pos = res.reset_index().set_index("genotype")["index"]
            out[pos[bp["genotype"]].to_numpy()] = r
        boot.append(out)
    boot = np.array(boot).T

    res["rel_threshold_lower"] = np.nanquantile(boot, 0.025, axis=1)
    res["rel_threshold_upper"] = np.nanquantile(boot, 0.975, axis=1)

    res = res.merge(direct_reliability(data, check, threshold), on="genotype", how="left")
    res = res.merge(harvest_failure(data), on="genotype", how="left")
    res["enough_pairs"] = res["n_pairs"] >= min_pairs
    res["verdict"] = np.where(res["n_plots"] < min_plots, "insufficient data",
                     np.where(res["p_mean_gain"] >= p_supported, "supported",
                     np.where(res["gain_ratio"] >= 1 + threshold, "indicative",
                              "not supported")))

    res = res.sort_values("log_gain", ascending=False, kind="stable").reset_index(drop=True)
    res.attrs.update(skipped=con.attrs["skipped"], sigma2=sigma2,
                     plots_in=len(data), plots_zero=int((data["yield"] <= 0).sum()))
    return res


def preference_reliability(rankings, check):
    """Probability that farmers rank each variety above the check."""
    rankings = rankings[rankings["rank"].notna()]
    items = sorted(pd.unique(rankings["genotype"]))
    farms = list(pd.unique(rankings["farm"]))

    m = np.zeros((len(farms), len(items)))
    m[[farms.index(f) for f in rankings["farm"]],
      [items.index(g) for g in rankings["genotype"]]] = rankings["rank"].to_numpy()

    ok = np.array([sorted(r[r > 0].tolist()) == [1, 2, 3] for r in m])
    R = pl.as_rankings(m[ok].astype(int), items=items)

    rel = pg.reliability(pl.PlackettLuce(R), ref=check)
    counts = pd.Series((m[ok] > 0).sum(axis=0), index=items)

    out = pd.DataFrame({"genotype": rel["item"].to_numpy(),
                        "p_preferred": rel["reliability"].to_numpy(),
                        "n_rankings": counts[rel["item"]].to_numpy()})
    return out[out["genotype"] != check].reset_index(drop=True)
