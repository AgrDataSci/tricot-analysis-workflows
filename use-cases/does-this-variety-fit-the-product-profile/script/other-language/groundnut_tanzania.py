"""Python reference for the worked example on open data: groundnut in Tanzania.

Produces every number and figure in the README section "Worked example on
open data" and in the training slides. Run from the use-case folder:

    python3 script/other-language/groundnut_tanzania.py /path/to/tricot-data

Plackett-Luce is fitted with pl.py, which reproduces PlackettLuce(npseudo =
0.5) point estimates (checked against the cassava data in gosset). Standard
errors of reliability come from the delta method on the Hessian, whereas
gosset::reliability() uses quasi-standard errors from qvcalc, so intervals
differ slightly from the R script. No Plackett-Luce tree is fitted here,
because no faithful Python equivalent of pltree exists. Seasons and
agroecological zones are examined as prespecified groups
instead, and the tree is left to script/02-groundnut-tanzania.R.
Zones are the agroecological zones TARI uses, from data/site-regions.csv
(script/other-language/assign_regions.py).
"""
import json, sys, collections, os
import numpy as np, pandas as pd
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt

sys.path.insert(0, os.path.dirname(__file__))
import pl

TD = sys.argv[1] if len(sys.argv) > 1 else "../../../tricot-data"
TRIALS = {"b22faa486952": "2021", "6cb1e0412309": "2021-22", "7525d0c24f31": "2022-23",
          "f9d88801f7fa": "2023-24", "c3c46a31b5cb": "2024-25"}
CHECK = "Mnanje 2009"
OUT = "output/groundnut-tanzania"
os.makedirs(OUT, exist_ok=True)

# Set1, RdBu and YlGnBu from ColorBrewer
SET1 = ["#E41A1C", "#377EB8", "#4DAF4A", "#984EA3", "#FF7F00"]
RDBU = {"neg": "#B2182B", "pos": "#2166AC", "mid": "#F7F7F7"}

# ---- read ----------------------------------------------------------------
rank = collections.defaultdict(dict)
moment_day = {}
sites = {}
for t, season in TRIALS.items():
    d = json.load(open(f"{TD}/data/groundnut/groundnut-TZA-{t}.json"))
    for s in d["site_data"]:
        sites[s["site_id"]] = {"season": season}
    for r in d["plot_data"]:
        if r["value_type"] == "rank" and r["value"] not in (None, ""):
            rank[(r["site_id"], r["trait"], r["collection_moment"])][r["genotype_name"]] = int(r["value"])
            moment_day[(r["site_id"], r["trait"], r["collection_moment"])] = r["moment_days"] or 0


def orderings(trait, keep=None):
    """One ordering per site, best first. When a trait was ranked at two
    moments, the later moment is kept. Sites with tied or missing ranks are
    dropped."""
    best = {}
    for key, v in rank.items():
        s, tr, mo = key
        if tr != trait or (keep is not None and s not in keep): continue
        if len(v) < 2 or len(set(v.values())) != len(v): continue
        if s not in best or moment_day[key] > moment_day[best[s][0]]:
            best[s] = (key, sorted(v, key=v.get))
    return {s: o for s, (k, o) in best.items()}


def fit(per):
    R = list(per.values())
    its = sorted({g for r in R for g in r})
    return pl.fit(R, its)


import csv
region = {r["site_id"]: r for r in csv.DictReader(open("data/site-regions.csv"))}
SEASONS = list(TRIALS.values())
ZONES = ["Central", "Southern highlands", "Southern", "Western"]   # zones with 100 or more farmers

ov = orderings("overall_performance")
res = {"check": CHECK, "n_overall": {k: sum(sites[s]["season"] == k for s in ov) for k in TRIALS.values()}}

# ---- 1. design -------------------------------------------------------------
design = collections.defaultdict(lambda: collections.Counter())
for s, o in ov.items():
    for g in o: design[g][sites[s]["season"]] += 1
pd.DataFrame(design).T.fillna(0).astype(int).sort_index().to_csv(f"{OUT}/design.csv")

# ---- 2. beat the check -----------------------------------------------------
rel_rows = []
for season in SEASONS + ["pooled"]:
    per = {s: o for s, o in ov.items() if season == "pooled" or sites[s]["season"] == season}
    m = fit(per)
    for g, (r, se) in pl.reliability(m, CHECK).items():
        rel_rows.append({"season": season, "genotype": g, "reliability": r, "se": se, "n": len(per)})
rel = pd.DataFrame(rel_rows)
rel.round(4).to_csv(f"{OUT}/reliability-overall.csv", index=False)

# ---- 3. trait drivers ------------------------------------------------------
TRAITS = ["grain_color", "marketability", "grain_size", "yield_rank", "haulm_yield", "pod_yield_rank",
          "oil_content", "maturity", "drought_tolerance", "harvest_labour", "shelling", "vigor",
          "disease_resistance", "germination", "flowering"]
kt = []
for tr in TRAITS:
    per = orderings(tr)
    pairs = [(per[s], ov[s]) for s in per if s in ov]
    taus, npairs = [], []
    for a, b in pairs:
        t_ = pl.kendall3(a, b)
        k = len([g for g in a if g in b])
        if not np.isnan(t_):
            taus.append(t_); npairs.append(k * (k - 1) / 2)
    # pair-weighted mean, as gosset::kendallTau() averages rows
    kt.append({"trait": tr, "kendall_tau": float(np.average(taus, weights=npairs)), "n": len(taus)})
kt = pd.DataFrame(kt).sort_values("kendall_tau", ascending=False)
kt.round(3).to_csv(f"{OUT}/kendall-tau.csv", index=False)

# ---- 4. seasons and agroecological zones, prespecified groups ------------
zone_of = {s: region.get(s, {}).get("zone", "") for s in ov}
zone_n = collections.Counter(zone_of.values())
groups = {"season": {s: sites[s]["season"] for s in ov},
          "zone": {s: z for s, z in zone_of.items() if z in ZONES}}
clim = {"zone_n": dict(zone_n),
        "assigned_far_km25": sum(1 for s in ov if region.get(s, {}).get("distance_km") not in (None, "", "0", "0.0")
                                 and float(region[s]["distance_km"]) > 25)}
grp_rows = []
W = {}
for gname, gmap in groups.items():
    for lv in sorted(set(gmap.values())):
        m = fit({s: o for s, o in ov.items() if gmap.get(s) == lv})
        w = dict(zip(m["items"], pl.worth(m)))
        relg = pl.reliability(m, CHECK) if CHECK in m["items"] else {}
        W[(gname, lv)] = w
        for g in m["items"]:
            grp_rows.append({"grouping": gname, "group": lv, "genotype": g, "worth": w[g],
                             "reliability": relg.get(g, (np.nan, np.nan))[0],
                             "se": relg.get(g, (np.nan, np.nan))[1], "n": m["n"]})
grp = pd.DataFrame(grp_rows)
grp.round(4).to_csv(f"{OUT}/reliability-by-group.csv", index=False)

# regret across zones: worth normalised within zone, gosset::regret(bootstrap = FALSE) logic
common = sorted(set.intersection(*[set(W[("zone", z)]) for z in ZONES]))
reg = []
for g in common:
    r = [max(W[("zone", z)][h] for h in common) - W[("zone", z)][g] for z in ZONES]
    reg.append({"genotype": g, "worst_regret": max(r),
                "mean_worth": float(np.mean([W[("zone", z)][g] for z in ZONES])),
                "best_zone": ZONES[int(np.argmin(r))]})
reg = pd.DataFrame(reg).sort_values("worst_regret")
reg.round(4).to_csv(f"{OUT}/regret-zones.csv", index=False)

# ---- 5. profile gate and index ---------------------------------------------
tpp = pd.read_csv("data/tpp-groundnut-eaf.csv")
tmap = pd.read_csv("data/tpp-trait-map.csv")
tier = {"Essential: Improve": 3, "Essential: Maintain": 2, "Nice to Have": 1}

N_MIN = 50   # farmers who ranked the entry for a trait, below which no verdict
trait_rel, trait_n = {}, {}
for tr in tmap.tricot_trait.unique():
    per = orderings(tr)
    m = fit(per)
    trait_rel[tr] = (pl.reliability(m, CHECK), len(per))
    trait_n[tr] = collections.Counter(g for o in per.values() for g in o)
pd.DataFrame([{"trait": tr, "genotype": g, "reliability": v[0], "se": v[1], "n": trait_n[tr][g]}
              for tr, (d_, n) in trait_rel.items() for g, v in d_.items()]).round(4).to_csv(
    f"{OUT}/reliability-traits.csv", index=False)

kt_map = dict(zip(kt.trait, kt.kendall_tau))
gate_rows, weight_rows = [], []
for tid, prof in tpp.groupby("tpp_id"):
    req = prof.set_index("tpp_trait").requirement
    rows = []
    for tr, sub in tmap.groupby("tricot_trait"):
        reqs = [req[x] for x in sub.tpp_trait if x in req.index]
        if not reqs: continue
        top = max(reqs, key=lambda r: tier[r])
        rows.append({"tricot_trait": tr, "tpp_trait": sub.tpp_trait.iloc[0] if tr != "disease_resistance" else "Leaf spot and rosette",
                     "requirement": top, "tier": tier[top]})
    w = pd.DataFrame(rows)
    # tricot traits mapped to the same profile trait share its tier
    w["share"] = w.groupby("tpp_trait").tricot_trait.transform("count")
    w["w_profile"] = w.tier / w.share
    w["w_profile"] /= w.w_profile.sum()
    w["w_farmer"] = w.tricot_trait.map(lambda t: max(kt_map.get(t, 0), 0))
    w["w_farmer"] /= w.w_farmer.sum()
    w.insert(0, "tpp_id", tid)
    weight_rows.append(w)
    genos = sorted({g for d_, n in trait_rel.values() for g in d_})
    for g in genos:
        rec = {"tpp_id": tid, "genotype": g, "fails": [], "thin": []}
        for _, t in w.iterrows():
            d_ = trait_rel[t.tricot_trait][0]
            if g not in d_: continue
            r, se = d_[g]
            rec[t.tricot_trait] = r
            if t.requirement.startswith("Essential") and r + se < 0.5:
                rec["fails"].append(t.tricot_trait)
            if t.requirement.startswith("Essential") and trait_n[t.tricot_trait][g] < N_MIN:
                rec["thin"].append(t.tricot_trait)
        for col in ["w_profile", "w_farmer"]:
            ww = w.set_index("tricot_trait")[col]
            have = [x for x in ww.index if x in rec]
            rec["index_" + col[2:]] = sum(ww[x] * rec[x] for x in have) / sum(ww[x] for x in have)
        rec["passes"] = len(rec["fails"]) == 0
        rec["verdict"] = ("fails" if rec["fails"] else
                          "insufficient data" if rec["thin"] or any(
                              x not in rec for x in w.tricot_trait[w.requirement.str.startswith("Essential")])
                          else "passes")
        rec["fails"] = ";".join(rec["fails"]); rec["thin"] = ";".join(rec["thin"])
        gate_rows.append(rec)
weights = pd.concat(weight_rows)
weights.round(3).to_csv(f"{OUT}/weights.csv", index=False)
gate = pd.DataFrame(gate_rows)
gate.round(4).to_csv(f"{OUT}/gate-and-index.csv", index=False)

json.dump({**res, "climate": clim}, open(f"{OUT}/summary.json", "w"), indent=1, default=float)

# ---- figures ---------------------------------------------------------------
plt.rcParams.update({"font.family": "DejaVu Sans", "font.size": 14, "axes.spines.top": False,
                     "axes.spines.right": False})

def relplot(df, fname, title=None):
    df = df.sort_values("reliability")
    fig, ax = plt.subplots(figsize=(7, 7.6))
    col = [RDBU["pos"] if r - s > 0.5 else (RDBU["neg"] if r + s < 0.5 else "#878787")
           for r, s in zip(df.reliability, df.se)]
    ax.errorbar(df.reliability, range(len(df)), xerr=df.se, fmt="none", ecolor="#878787", capsize=3, lw=1)
    ax.scatter(df.reliability, range(len(df)), c=col, s=45, zorder=3)
    ax.axvline(0.5, color="#4d4d4d", lw=1.5)
    ax.set_yticks(range(len(df))); ax.set_yticklabels(df.genotype)
    ax.set_xlabel(f"Probability of being preferred over {CHECK}")
    if title: ax.set_title(title, loc="left", fontsize=11)
    fig.tight_layout(); fig.savefig(fname, dpi=200); plt.close(fig)

n_ov = collections.Counter(g for o in ov.values() for g in o)
relplot(rel[(rel.season == "pooled") & (rel.genotype != CHECK) & rel.genotype.map(lambda g: n_ov[g] >= 50)],
        f"{OUT}/reliability-pooled.png")

fig, ax = plt.subplots(figsize=(7, 6))
k = kt.sort_values("kendall_tau")
ax.barh(k.trait.str.replace("_", " "), k.kendall_tau, color=SET1[1], height=0.65)
ax.set_xlabel("Kendall tau with overall preference")
fig.tight_layout(); fig.savefig(f"{OUT}/kendall-tau.png", dpi=200); plt.close(fig)

# reliability by zone for the released varieties and the leading new entries
show = ["Naliendele 2016", "TARIKA 2", "Tanzanut 2016", "Mangaka 2009", "TARIKA 1"]
fig, ax = plt.subplots(figsize=(11, 5.6))
for i, z in enumerate(ZONES):
    sub = grp[(grp.grouping == "zone") & (grp.group == z)].set_index("genotype")
    for j, g in enumerate(show):
        if g not in sub.index: continue
        y = j + (i - 1.5) * 0.17
        ax.errorbar(sub.reliability[g], y, xerr=sub.se[g], fmt="o", color=SET1[i], ms=8, capsize=3,
                    label=f"{z} ({zone_n[z]} farmers)" if j == 0 else None)
ax.axvline(0.5, color="#4d4d4d", lw=1.5)
ax.set_yticks(range(len(show))); ax.set_yticklabels(show); ax.invert_yaxis()
ax.set_xlabel(f"Probability of being preferred over {CHECK}")
ax.legend(frameon=False, loc="center left", bbox_to_anchor=(1, 0.5))
fig.tight_layout(); fig.savefig(f"{OUT}/zones.png", dpi=200); plt.close(fig)

n_ov = collections.Counter(g for o in ov.values() for g in o)
g1 = gate[(gate.tpp_id == "TPP00420") & gate.genotype.map(lambda g: n_ov[g] >= N_MIN)].sort_values("index_farmer")
fig, ax = plt.subplots(figsize=(7, 7.6))
ax.scatter(g1.index_profile, range(len(g1)), marker="s", s=40, color=SET1[3], label="Profile weights", zorder=3)
ax.scatter(g1.index_farmer, range(len(g1)), marker="o", s=45,
           color=[{"passes": RDBU["pos"], "fails": RDBU["neg"]}.get(v, "#bababa") for v in g1.verdict],
           label="Farmer weights (blue no flag, red flagged, grey too few farmers)", zorder=3)
for i, (a, b) in enumerate(zip(g1.index_profile, g1.index_farmer)):
    ax.plot([a, b], [i, i], color="#bababa", lw=1, zorder=1)
ax.axvline(0.5, color="#4d4d4d", lw=1)
ax.set_yticks(range(len(g1))); ax.set_yticklabels(g1.genotype)
ax.set_xlabel(f"Selection index (0.5 = {CHECK})")
ax.legend(frameon=False, loc="upper center", bbox_to_anchor=(0.35, -0.1), ncol=1, fontsize=11)
ax.set_xticks([0.40, 0.45, 0.50, 0.55])
fig.tight_layout(); fig.savefig(f"{OUT}/index.png", dpi=200); plt.close(fig)

print(json.dumps({**res, "climate": clim}, indent=1, default=float))
