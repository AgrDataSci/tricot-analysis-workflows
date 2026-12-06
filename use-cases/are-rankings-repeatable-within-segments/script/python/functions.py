# Functions for the use case "Are rankings repeatable within segments?"
# Python translation of script/helper/functions.R and script/helper/envirotypes.R
#
# The R scripts are the source of truth. This file translates them function
# by function with pyPlackettLuce, for people and AI agents that cannot run
# R. tests/test_python_parity.py checks it against the reference outputs
# that tests/make-reference.R writes. Change the R scripts first, regenerate
# the reference, then update this file until the parity test passes.
#
# Status: tested against R on synthetic data (tests/test_python_parity.py)
# Decision record: decisions/repeatability.md
#
# Scientific intent, approach, assumptions, alternatives and limits are those
# of the R scripts. Read them there.
#
# Resampling. Every resampling function takes NumPy draws by default, so
# its values differ from R within sampling error. Each accepts the draws to
# use (`draws`, `perms` or `folds`), which is how the parity test reproduces
# R exactly.
#
# k-means. build_segments() runs Lloyd's k-means from many random starts,
# where R's stats::kmeans() runs Hartigan-Wong. On well-separated segments
# both reach the same partition, which the parity test checks. The
# stability of the segments is a resampling statistic and differs from R
# within sampling error. script/other-language/ holds an older Python
# reference run, written before the ports, and not a checked translation.

import numpy as np
import pandas as pd
from scipy import optimize, stats

import pyplackettluce as pl


class Ordered:
    """Best, middle and worst item per participant (0-based item indices)."""

    def __init__(self, x, levels, rows=None, dropped=0):
        self.x = np.asarray(x, dtype=int).reshape(-1, 3)
        self.levels = list(levels)
        self.rows = rows
        self.dropped = dropped

    def __len__(self):
        return len(self.x)

    def __getitem__(self, i):
        return Ordered(self.x[i], self.levels)


def as_ordered(data, items=("item_1", "item_2", "item_3"), best="best",
               worst="worst", levels=None):
    """Order the three items of each participant from best to worst."""
    pos = {"A": 0, "B": 1, "C": 2}
    b = data[best].map(pos).to_numpy(dtype=float)
    w = data[worst].map(pos).to_numpy(dtype=float)
    it = data[list(items)]
    ok = ~np.isnan(b) & ~np.isnan(w) & (b != w) & it.notna().all(axis=1).to_numpy()

    b = b[ok].astype(int)
    w = w[ok].astype(int)
    m = 3 - b - w
    it = it[ok].to_numpy()
    r = np.arange(len(it))

    levels = sorted(pd.unique(it.ravel())) if levels is None else list(levels)
    idx = {l: i for i, l in enumerate(levels)}
    x = np.column_stack([[idx[v] for v in it[r, b]], [idx[v] for v in it[r, m]],
                         [idx[v] for v in it[r, w]]])
    return Ordered(x, levels, rows=np.flatnonzero(ok), dropped=int((~ok).sum()))


def pl_estimates(ord, k):
    """Log-worth (sum to zero) and its variance from a Plackett-Luce fit."""
    n = len(ord)
    m = np.zeros((n, k), dtype=int)
    r = np.arange(n)
    for j in range(3):
        m[r, ord.x[:, j]] = j + 1
    names = [f"i{i + 1}" for i in range(k)]
    mod = pl.PlackettLuce(pl.as_rankings(m, items=names))
    est = pd.Series(np.asarray(pl.coef(mod, ref=None)), index=list(pl.coef(mod, ref=None).index))
    var = pd.Series(np.diag(np.asarray(pl.vcov(mod, ref=None))), index=est.index)
    return {"est": est.reindex(names).to_numpy(dtype=float),
            "var": var.reindex(names).to_numpy(dtype=float)}


def repeatability(est, var, cullis=False):
    """Share of the variance of item means that is real, with REML for sigma2."""
    est = np.asarray(est, dtype=float)
    var = np.asarray(var, dtype=float)

    def reml(s2):
        w = 1 / (s2 + var)
        mu = (w * est).sum() / w.sum()
        return 0.5 * (np.log(s2 + var).sum() + np.log(w.sum()) + (w * (est - mu) ** 2).sum())

    hi = max(np.var(est, ddof=1) * 4, 1e-6)
    s2 = optimize.minimize_scalar(reml, bounds=(0, hi), method="bounded",
                                  options={"xatol": 1e-10}).x

    if s2 < 1e-8 or reml(0) <= reml(s2):
        return 0.0, 0.0

    if cullis:
        w = 1 / (s2 + var)
        P = np.diag(w) - np.outer(w, w) / w.sum()
        out = 1 - np.mean(s2 - s2 ** 2 * np.diag(P)) / s2
    else:
        out = np.mean(s2 / (s2 + var))
    return float(out), float(s2)


def group_repeatability(ord, k):
    e = pl_estimates(ord, k)
    return repeatability(e["est"], e["var"])[0]


def loglik_ordered(ord, est):
    """Log-likelihood of the best-middle-worst orders under the worths."""
    a, b, c = (np.asarray(est)[ord.x[:, j]] for j in range(3))
    return float((a - np.log(np.exp(a) + np.exp(b) + np.exp(c)) + b -
                  np.log(np.exp(b) + np.exp(c))).sum())


def _q(x, p):
    return float(np.quantile(x, p))


def repeatability_curve(ord, sizes=(50, 100, 200, 400, 800, 1600), B=200,
                        seed=1, draws=None):
    """Repeatability of item means against the number of participants.

    `draws`, if given, is a dict from n to a list of 0-based row samples.
    """
    rng = np.random.default_rng(seed)
    k = len(ord.levels)
    sizes = [m for m in sizes if m <= len(ord)]
    rows = []
    for m in sizes:
        idx = draws[m] if draws is not None else \
            [rng.choice(len(ord), m, replace=False) for _ in range(B)]
        x = [group_repeatability(ord[i], k) for i in idx]
        rows.append({"n": m, "repeatability": np.mean(x),
                     "lower": _q(x, 0.025), "upper": _q(x, 0.975)})
    rows.append({"n": len(ord), "repeatability": group_repeatability(ord, k),
                 "lower": np.nan, "upper": np.nan})
    return pd.DataFrame(rows)


def _groups(n, segment):
    seg = np.asarray(segment).astype(str)
    out = {"pooled": np.arange(n)}
    for g in sorted(set(seg)):
        out[g] = np.flatnonzero(seg == g)
    return out


def equal_n(ord, segment, m, B=200, seed=1, draws=None):
    """Repeatability and split-half agreement per segment at the same n.

    `draws`, if given, is a dict from group to a dict with "single" (samples
    of m rows) and "split" (samples of 2m rows), 0-based.
    """
    rng = np.random.default_rng(seed)
    k = len(ord.levels)
    rows = []
    for g, idx in _groups(len(ord), segment).items():
        row = {"group": g, "n": len(idx), "m": m, "repeatability": np.nan,
               "lower": np.nan, "upper": np.nan, "split_half_r": np.nan,
               "split_half_lower": np.nan, "split_half_upper": np.nan,
               "split_half_tau": np.nan}
        if len(idx) >= m:
            ss = draws[g]["single"] if draws is not None else \
                [rng.choice(idx, m, replace=False) for _ in range(B)]
            x = [group_repeatability(ord[s], k) for s in ss]
            row.update(repeatability=np.mean(x), lower=_q(x, 0.025), upper=_q(x, 0.975))
        if len(idx) >= 2 * m:
            ss = draws[g]["split"] if draws is not None else \
                [rng.choice(idx, 2 * m, replace=False) for _ in range(B)]
            r, t = [], []
            for s in ss:
                e1 = pl_estimates(ord[s[:m]], k)["est"]
                e2 = pl_estimates(ord[s[m:2 * m]], k)["est"]
                r.append(np.corrcoef(e1, e2)[0, 1])
                t.append(stats.kendalltau(e1, e2)[0])
            row.update(split_half_r=np.mean(r), split_half_lower=_q(r, 0.025),
                       split_half_upper=_q(r, 0.975), split_half_tau=np.mean(t))
        rows.append(row)
    return pd.DataFrame(rows)


def segment_test(ord, segment, B=500, seed=1, perms=None):
    """Fair test of a segmentation, against random labels of the same sizes.

    `perms`, if given, is a list of 0-based permutations of the kept rows.
    """
    k = len(ord.levels)
    seg = pd.Series(segment)
    keep = seg.notna().to_numpy()
    ord = ord[np.flatnonzero(keep)]
    lab = seg[keep].astype(str).to_numpy()

    ll0 = loglik_ordered(ord, pl_estimates(ord, k)["est"])

    def stats_for(lab):
        dev = -2 * ll0
        rep = 0.0
        for g in pd.unique(lab):
            og = ord[np.flatnonzero(lab == g)]
            e = pl_estimates(og, k)
            dev += 2 * loglik_ordered(og, e["est"])
            rep += len(og) * repeatability(e["est"], e["var"])[0]
        return dev, rep / len(lab)

    obs = stats_for(lab)
    if perms is None:
        rng = np.random.default_rng(seed)
        perms = [rng.permutation(len(lab)) for _ in range(B)]
    null = np.array([stats_for(lab[p]) for p in perms]).T
    B = null.shape[1]

    return pd.DataFrame({"n": [len(ord)], "segments": [len(set(lab))],
                         "smallest": [pd.Series(lab).value_counts().min()],
                         "deviance": [obs[0]],
                         "p_deviance": [(1 + (null[0] >= obs[0]).sum()) / (B + 1)],
                         "repeatability_pooled": [group_repeatability(ord, k)],
                         "repeatability_segments": [obs[1]],
                         "repeatability_random": [null[1].mean()],
                         "random_lower": [_q(null[1], 0.025)],
                         "random_upper": [_q(null[1], 0.975)],
                         "p_repeatability": [(1 + (null[1] >= obs[1]).sum()) / (B + 1)]})


def cv_gain(ord, segment, blocks=None, k_folds=10, reps=5, seed=1, folds=None):
    """Out-of-sample gain in log-likelihood per ranking from segment worths.

    `folds`, if given, is a list of fold assignments, one per repetition.
    """
    k = len(ord.levels)
    seg = pd.Series(segment)
    keep = seg.notna().to_numpy()
    ord = ord[np.flatnonzero(keep)]
    lab = seg[keep].astype(str).to_numpy()

    if blocks is not None:
        folds = [pd.factorize(np.asarray(blocks)[keep], sort=True)[0] + 1]
    elif folds is not None:
        reps = len(folds)
    else:
        rng = np.random.default_rng(seed)
        folds = [rng.permutation(len(ord)) % k_folds + 1 for _ in range(reps)]

    gains = []
    for fold in folds:
        fold = np.asarray(fold)
        g = 0.0
        for f in pd.unique(fold):
            tr = fold != f
            te = fold == f
            pooled = pl_estimates(ord[np.flatnonzero(tr)], k)["est"]
            g -= loglik_ordered(ord[np.flatnonzero(te)], pooled)
            for s in pd.unique(lab):
                if (te & (lab == s)).any():
                    est = pooled
                    if (tr & (lab == s)).sum() >= 20:
                        est = pl_estimates(ord[np.flatnonzero(tr & (lab == s))], k)["est"]
                    g += loglik_ordered(ord[np.flatnonzero(te & (lab == s))], est)
        gains.append(g / len(ord))

    return pd.DataFrame({"gain_per_ranking": [np.mean(gains)],
                         "gain_sd": [np.std(gains, ddof=1) if len(gains) > 1 else np.nan],
                         "folds": ["blocks" if blocks is not None
                                   else f"{k_folds} random folds x {reps}"]})


def individual_fit(ord, segment=None):
    """Pseudo R2 of single answers, pooled and with segment worths."""
    k = len(ord.levels)
    ll0 = len(ord) * np.log(1 / 6)
    out = {"n": len(ord),
           "pseudo_r2_pooled": 1 - loglik_ordered(ord, pl_estimates(ord, k)["est"]) / ll0,
           "pseudo_r2_segments": np.nan}
    if segment is not None:
        seg = pd.Series(segment)
        keep = seg.notna().to_numpy()
        lab = seg.astype(str).to_numpy()
        ll = 0.0
        for g in pd.unique(lab[keep]):
            og = ord[np.flatnonzero(keep & (lab == g))]
            ll += loglik_ordered(og, pl_estimates(og, k)["est"])
        out["pseudo_r2_segments"] = 1 - ll / (keep.sum() * np.log(1 / 6))
    return pd.DataFrame([out])


def benchmark_reliability(ord, ref, segment=None, B=300, seed=1, draws=None):
    """Probability that each item beats a reference item, with bootstrap intervals.

    `draws`, if given, is a dict from group to a list of 0-based resamples.
    """
    rng = np.random.default_rng(seed)
    lev = ord.levels
    k = len(lev)
    r = lev.index(ref)
    groups = {"pooled": np.arange(len(ord))} if segment is None else _groups(len(ord), segment)

    def rel(e):
        return 1 / (1 + np.exp(-(e - e[r])))

    out = []
    for g, idx in groups.items():
        p = rel(pl_estimates(ord[idx], k)["est"])
        bs = draws[g] if draws is not None else \
            [rng.choice(idx, len(idx), replace=True) for _ in range(B)]
        bt = np.array([rel(pl_estimates(ord[s], k)["est"]) for s in bs]).T
        keep = [i for i in range(k) if i != r]
        out.append(pd.DataFrame({"group": g, "n": len(idx),
                                 "item": [lev[i] for i in keep], "reliability": p[keep],
                                 "lower": np.quantile(bt, 0.025, axis=1)[keep],
                                 "upper": np.quantile(bt, 0.975, axis=1)[keep]}))
    return pd.concat(out, ignore_index=True)


def adjusted_rand(a, b):
    """Adjusted Rand index between two partitions."""
    tab = pd.crosstab(np.asarray(a), np.asarray(b)).to_numpy(dtype=float)
    c2 = lambda x: x * (x - 1) / 2
    s = c2(tab).sum()
    ra = c2(tab.sum(axis=1)).sum()
    rb = c2(tab.sum(axis=0)).sum()
    e = ra * rb / c2(tab.sum())
    if (ra + rb) / 2 == e:
        return 1.0
    return (s - e) / ((ra + rb) / 2 - e)


def _kmeans(z, k, nstart, rng):
    best, best_ss = None, np.inf
    for _ in range(nstart):
        c = z[rng.choice(len(z), k, replace=False)]
        for _ in range(100):
            lab = ((z[:, None, :] - c[None]) ** 2).sum(axis=2).argmin(axis=1)
            new = np.array([z[lab == j].mean(axis=0) if (lab == j).any() else c[j]
                            for j in range(k)])
            if np.allclose(new, c):
                break
            c = new
        ss = ((z - c[lab]) ** 2).sum()
        if ss < best_ss:
            best, best_ss = lab, ss
    return best + 1


def build_segments(x, k, log=(), seed=1, stability_runs=50):
    """Segments from covariates by k-means on standardised values.

    Lloyd's k-means from many random starts stands in for R's Hartigan-Wong
    (see the file header). Segments are numbered from largest to smallest.
    """
    rng = np.random.default_rng(seed)
    x = x.apply(pd.to_numeric).reset_index(drop=True)
    z = x.copy()
    for v in log:
        z[v] = np.log1p(np.maximum(z[v], 0))
    for v in z.columns:
        z[v] = z[v].fillna(z[v].median())
    sd = z.std(ddof=1)
    z = ((z - z.mean()) / sd.replace(0, 1)).to_numpy()
    z[:, (sd == 0).to_numpy()] = 0

    lab = _kmeans(z, k, 20, rng)

    ari = []
    for _ in range(stability_runs):
        idx = rng.choice(len(z), int(np.floor(0.8 * len(z))), replace=False)
        ari.append(adjusted_rand(lab[idx], _kmeans(z[idx], k, 5, rng)))

    counts = np.bincount(lab, minlength=k + 1)[1:]
    order = np.argsort(-counts, kind="stable") + 1
    segment = np.array([list(order).index(l) + 1 for l in lab])

    profile = x.groupby(segment).mean().rename_axis("segment").reset_index()
    profile["n"] = np.bincount(segment)[1:]
    return {"segment": segment, "profile": profile, "stability": float(np.mean(ari))}


def czekanowski(p, q):
    """Proportional similarity of two worth distributions."""
    p, q = np.asarray(p), np.asarray(q)
    return float(np.minimum(p / p.sum(), q / q.sum()).sum())


def worth_shares(ord, k):
    p = np.exp(pl_estimates(ord, k)["est"])
    return p / p.sum()


def cross_dataset_similarity(ord, dataset, sizes=(50, 100, 200, 400), B=300,
                             seed=1, draws=None):
    """Similarity between two data sets against the noise floor within each.

    `draws`, if given, is a dict from n to a list of (permutation of the rows
    of the first data set, permutation of the rows of the second), 0-based
    positions within each data set.
    """
    rng = np.random.default_rng(seed)
    k = len(ord.levels)
    dataset = np.asarray(dataset).astype(str)
    names_d = sorted(set(dataset))
    if len(names_d) != 2:
        raise ValueError("dataset must hold exactly two labels")
    ia = np.flatnonzero(dataset == names_d[0])
    ib = np.flatnonzero(dataset == names_d[1])
    sizes = [m for m in sizes if 2 * m <= min(len(ia), len(ib))]

    rows = []
    for m in sizes:
        dr = draws[m] if draws is not None else \
            [(rng.permutation(len(ia)), rng.permutation(len(ib))) for _ in range(B)]
        d = []
        for pa_i, pb_i in dr:
            a, b = ia[pa_i], ib[pb_i]
            pa = worth_shares(ord[a[:m]], k)
            pb = worth_shares(ord[b[:m]], k)
            d.append((czekanowski(pa, pb),
                      czekanowski(pa, worth_shares(ord[a[m:2 * m]], k)),
                      czekanowski(pb, worth_shares(ord[b[m:2 * m]], k))))
        d = np.array(d).T
        within = (d[1].mean() + d[2].mean()) / 2
        rows.append({"n": m, "between": d[0].mean(),
                     "between_lower": _q(d[0], 0.025), "between_upper": _q(d[0], 0.975),
                     f"within_{names_d[0]}": d[1].mean(), f"within_{names_d[1]}": d[2].mean(),
                     "p_below_within": float((d[0] < np.minimum(d[1], d[2])).mean()),
                     "noise_share": min(1, (1 - within) / (1 - d[0].mean()))})
    return pd.DataFrame(rows)


# Envirotypes -------------------------------------------------------------------

INDEX_COLUMNS = ["rain_total", "rain_days", "heavy_rain_days", "max_dry_spell",
                 "rain_seasonality", "tmax_mean", "tmin_mean", "dtr_mean",
                 "hot_days", "warm_nights"]


def _max_run(x):
    best = run = 0
    for v in x:
        run = run + 1 if v else 0
        best = max(best, run)
    return best


def climate_indices(rain, temp=None, wet_day=1, heavy_rain=20, hot_day=30,
                    warm_night=20, min_days=350):
    """Yearly rainfall and temperature indices averaged per point."""
    r = rain.loc[rain["precip_mm"].notna(), ["id", "date", "precip_mm"]].copy()
    r["date"] = pd.to_datetime(r["date"])
    r = r.sort_values(["id", "date"], kind="stable")
    r["year"] = r["date"].dt.year
    r["month"] = r["date"].dt.month
    r["key"] = r["id"].astype(str) + " " + r["year"].astype(str)
    n = r["key"].value_counts()
    r = r[r["key"].isin(n.index[n >= min_days])]

    by_year = r.groupby("key", sort=True).apply(lambda d: pd.Series({
        "id": d["id"].iloc[0],
        "rain_total": d["precip_mm"].sum(),
        "rain_days": (d["precip_mm"] >= wet_day).sum(),
        "heavy_rain_days": (d["precip_mm"] >= heavy_rain).sum(),
        "max_dry_spell": _max_run((d["precip_mm"] < wet_day).to_numpy())}), include_groups=False)
    out = by_year.groupby("id").mean(numeric_only=False).astype(float)
    out["years_rain"] = by_year.groupby("id").size()
    monthly = r.groupby(["id", "year", "month"])["precip_mm"].sum().groupby(["id", "month"]).mean()
    out["rain_seasonality"] = monthly.groupby("id").apply(lambda x: np.std(x) / np.mean(x))
    out = out.reset_index()

    if temp is not None:
        t = temp.loc[temp["tmax_c"].notna() & temp["tmin_c"].notna(),
                     ["id", "date", "tmax_c", "tmin_c"]].copy()
        t["year"] = pd.to_datetime(t["date"]).dt.year
        t["key"] = t["id"].astype(str) + " " + t["year"].astype(str)
        n = t["key"].value_counts()
        t = t[t["key"].isin(n.index[n >= min_days])]
        ty = t.groupby("key", sort=True).apply(lambda d: pd.Series({
            "id": d["id"].iloc[0],
            "tmax_mean": d["tmax_c"].mean(), "tmin_mean": d["tmin_c"].mean(),
            "dtr_mean": (d["tmax_c"] - d["tmin_c"]).mean(),
            "hot_days": (d["tmax_c"] >= hot_day).sum(),
            "warm_nights": (d["tmin_c"] >= warm_night).sum()}), include_groups=False)
        tm = ty.groupby("id").mean(numeric_only=False).astype(float)
        tm["years_temp"] = ty.groupby("id").size()
        out = out.merge(tm.reset_index(), on="id", how="outer")

    return out.sort_values("id", kind="stable").reset_index(drop=True)


def screen_indices(indices, min_cv=0.01):
    """Keep indices that vary across points, and list highly correlated pairs."""
    x = indices[[c for c in INDEX_COLUMNS if c in indices.columns]]
    cv = {}
    for c in x.columns:
        v = x[c].dropna()
        m = abs(v.mean())
        cv[c] = 0.0 if m == 0 else float(np.sqrt(((v - v.mean()) ** 2).mean()) / m)
    keep = [c for c in x.columns if cv[c] >= min_cv]
    r = x[keep].corr()
    pairs = [(keep[i], keep[j], round(r.iloc[i, j], 2))
             for j in range(len(keep)) for i in range(j) if abs(r.iloc[i, j]) >= 0.9]
    return {"keep": keep, "cv": pd.Series(cv).round(3),
            "pairs": pd.DataFrame(pairs, columns=["a", "b", "r"])}


def envirotypes(indices, k, seed=1):
    """Envirotypes of points from their screened climate indices."""
    keep = screen_indices(indices)["keep"]
    seg = build_segments(indices[keep], k, seed=seed)
    env = pd.Series([f"envirotype {s}" for s in seg["segment"]], index=indices["id"].to_numpy())
    return {"envirotype": env, "profile": seg["profile"], "stability": seg["stability"],
            "used": keep}
