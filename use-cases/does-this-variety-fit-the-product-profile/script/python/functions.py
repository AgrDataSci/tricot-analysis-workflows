# Functions for the use case "Does this variety fit the target product profile?"
# Python translation of script/helper/functions.R
#
# The R script is the source of truth. This file translates it function by
# function with pyPlackettLuce and pygosset, for people and AI agents that
# cannot run R. tests/test_python_parity.py checks it against the reference
# outputs that tests/make-reference.R writes, on the synthetic trial and on
# the groundnut data of Tanzania. Change the R script first, regenerate the
# reference, then update this file until the parity test passes.
#
# Status: tested against R on synthetic and open data (tests/test_python_parity.py)
# Decision record: decisions/product-profile.md
#
# Scientific intent, approach, assumptions, alternatives and limits are those
# of script/helper/functions.R. Read them there. script/other-language/ holds
# an older Python reference run, written before the ports, and not a checked
# translation.

import numpy as np
import pandas as pd

import pyplackettluce as pl
import pygosset as pg

TIERS = {"Essential: Improve": 3, "Essential: Maintain": 2, "Nice to Have": 1}


def trait_matrix(dat, trait, sites=None, items=None):
    """Sites x genotypes matrix of the latest valid ranking of one trait."""
    d = dat[dat["trait"] == trait]
    if sites is not None:
        d = d[d["site_id"].isin(sites)]

    key = d["site_id"].astype(str) + " " + d["moment_days"].astype(str)
    ok = d.groupby(key)["rank"].apply(lambda r: len(r) >= 2 and not r.duplicated().any())
    d = d[key.isin(ok.index[ok])]

    last = d.groupby("site_id")["moment_days"].transform("max")
    d = d[d["moment_days"] == last].copy()
    d["rank"] = d.groupby("site_id")["rank"].rank(method="average")

    items = sorted(pd.unique(d["genotype"])) if items is None else list(items)
    ids = sorted(pd.unique(d["site_id"]))
    m = pd.DataFrame(0.0, index=ids, columns=items)
    for s, g, r in d[["site_id", "genotype", "rank"]].itertuples(index=False):
        if g in m.columns:
            m.loc[s, g] = r
    return m


def as_rankings(m):
    """Rankings from a trait matrix, dropping genotypes never ranked."""
    m = m.loc[:, m.sum(axis=0) > 0]
    return pl.as_rankings(m.to_numpy().astype(int), items=list(m.columns))


def trait_reliability(m, ref, npseudo=0.5):
    """Probability that each genotype is preferred over the check, for one trait."""
    R = as_rankings(m)
    rel = pg.reliability(pl.PlackettLuce(R, npseudo=npseudo), ref=ref)
    n = (m > 0).sum(axis=0)
    return pd.DataFrame({"genotype": rel["item"].to_numpy(),
                         "reliability": rel["reliability"].to_numpy(),
                         "se": rel["reliabilitySE"].to_numpy(),
                         "n": n[rel["item"]].to_numpy()})


def trait_kendall(dat, traits, overall="overall_performance"):
    """Kendall tau of each trait ranking with overall performance."""
    items = sorted(pd.unique(dat["genotype"]))
    mo = trait_matrix(dat, overall, items=items)
    rows = []
    for tr in traits:
        mt = trait_matrix(dat, tr, items=items)
        s = [i for i in mt.index if i in set(mo.index)]
        if len(s) < 10:
            continue
        kt = pg.kendallTau(mt.loc[s].to_numpy(), mo.loc[s].to_numpy())
        rows.append({"trait": tr, "kendall_tau": float(kt["kendallTau"].iloc[0]), "n": len(s)})
    out = pd.DataFrame(rows)
    return out.sort_values("kendall_tau", ascending=False, kind="stable").reset_index(drop=True)


def profile_weights(tpp, tmap, kendall, tiers=TIERS):
    """Weights per tricot trait from the profile tiers and from farmer choice."""
    out = []
    for pid, p in sorted(tpp.groupby("tpp_id"), key=lambda kv: kv[0]):
        req = dict(zip(p["tpp_trait"], p["requirement"]))
        rows = []
        for tt, s in sorted(tmap.groupby("tricot_trait"), key=lambda kv: kv[0]):
            r = {t: req[t] for t in s["tpp_trait"] if t in req}
            if not r:
                continue
            top = max(r, key=lambda t: tiers[r[t]])
            rows.append({"tricot_trait": tt,
                         "tpp_trait": "several" if len(s) > 1 and len(r) > 1 else top,
                         "requirement": r[top], "tier": tiers[r[top]]})
        w = pd.DataFrame(rows)
        w["share"] = w.groupby("tpp_trait")["tier"].transform("size").astype(float)
        w.loc[w["tpp_trait"] == "several", "share"] = 1.0
        w["w_profile"] = w["tier"] / w["share"]
        w["w_profile"] = w["w_profile"] / w["w_profile"].sum()
        kt = pd.Series(np.maximum(kendall["kendall_tau"].to_numpy(), 0),
                       index=kendall["trait"])
        w["w_farmer"] = w["tricot_trait"].map(kt).fillna(0.0)
        w["w_farmer"] = w["w_farmer"] / w["w_farmer"].sum()
        out.append(w.assign(tpp_id=pid)[["tpp_id"] + list(w.columns)])
    return pd.concat(out, ignore_index=True)


def profile_gate(rel, weights, k=1, n_min=50):
    """Essential traits as a gate against the check, then a weighted index."""
    out = []
    for pid, w in sorted(weights.groupby("tpp_id"), key=lambda kv: kv[0]):
        essential = w["tricot_trait"][w["requirement"].str.startswith("Essential")]
        for g in sorted(pd.unique(rel["genotype"])):
            r = rel[(rel["genotype"] == g) & rel["trait"].isin(w["tricot_trait"])]
            r = r.merge(w, left_on="trait", right_on="tricot_trait")
            ess = r["requirement"].str.startswith("Essential")
            fails = sorted(r["trait"][ess & (r["reliability"] + k * r["se"] < 0.5)])
            thin = sorted(r["trait"][ess & (r["n"] < n_min)])
            missing = [t for t in essential if t not in set(r["trait"])]
            verdict = "fails" if fails else ("insufficient data" if thin or missing else "passes")
            out.append({"tpp_id": pid, "genotype": g, "passes": not fails,
                        "verdict": verdict, "fails": ";".join(fails), "thin": ";".join(thin),
                        "index_profile": (r["w_profile"] * r["reliability"]).sum() / r["w_profile"].sum(),
                        "index_farmer": (r["w_farmer"] * r["reliability"]).sum() / r["w_farmer"].sum()})
    out = pd.DataFrame(out)
    return out.sort_values(["tpp_id", "index_farmer"], ascending=[True, False],
                           kind="stable").reset_index(drop=True)
