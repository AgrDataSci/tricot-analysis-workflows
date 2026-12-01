"""Python reference for the worked example on open data: groundnut in Tanzania.

Produces every number and figure in the README section "Worked example on
open data" and in the training slides. Run from the use-case folder:

    python3 script/other-language/groundnut_tanzania.py /path/to/tricot-data

Plackett-Luce is fitted with pl.py, which reproduces PlackettLuce(npseudo =
0.5) point estimates (checked against the cassava data in gosset). Standard
errors of reliability come from the delta method on the Hessian, whereas
gosset::reliability() uses quasi-standard errors from qvcalc, so intervals
differ slightly from the R script. No Plackett-Luce tree is fitted here,
because no faithful Python equivalent of pltree exists. Climate is examined
with prespecified groups (median rainfall, median temperature, season)
instead, and the tree is left to script/02-groundnut-tanzania.R.
"""
import json, sys, collections, os
import numpy as np, pandas as pd
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt

sys.path.insert(0, os.path.dirname(__file__))
import pl

TD = sys.argv[1] if len(sys.argv) > 1 else "../../../tricot-data"
TRIALS = {"f9d88801f7fa": "2023-24", "c3c46a31b5cb": "2024-25"}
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


weather = {}
for line in open("data/weather-groundnut-tza.txt"):
    if line.startswith("#"): continue
    t, n, p, tx = line.split()
    weather[f"{t}-{n}"] = (float(p), float(tx))

ov = orderings("overall_performance")
res = {"check": CHECK, "n_overall": {k: sum(sites[s]["season"] == k for s in ov) for k in TRIALS.values()}}

# ---- 1. design -------------------------------------------------------------
design = collections.defaultdict(lambda: collections.Counter())
for s, o in ov.items():
    for g in o: design[g][sites[s]["season"]] += 1
pd.DataFrame(design).T.fillna(0).astype(int).sort_index().to_csv(f"{OUT}/design.csv")

# ---- 2. beat the check -----------------------------------------------------
rel_rows = []
for season in ["2023-24", "2024-25", "pooled"]:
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

# ---- 4. climate and season, prespecified groups ----------------------------
ovw = {s: o for s, o in ov.items() if s in weather}
rain = {s: weather[s][0] for s in ovw}
tmax = {s: weather[s][1] for s in ovw}
groups = {
    "season": {s: sites[s]["season"] for s in ovw},
    "rainfall": {s: ("drier" if rain[s] <= np.median(list(rain.values())) else "wetter") for s in ovw},
    "temperature": {s: ("cooler" if tmax[s] <= np.median(list(tmax.values())) else "warmer") for s in ovw},
}
clim = {"n_sites": len(ovw), "rain_range": [min(rain.values()), max(rain.values())],
        "rain_median": float(np.median(list(rain.values()))),
        "tmax_range": [min(tmax.values()), max(tmax.values())],
        "tmax_median": float(np.median(list(tmax.values())))}
grp_rows = []
for gname, gmap in groups.items():
    levels = sorted(set(gmap.values()))
    W = {}
    for lv in levels:
        m = fit({s: o for s, o in ovw.items() if gmap[s] == lv})
        w = dict(zip(m["items"], pl.worth(m)))
        relg = pl.reliability(m, CHECK)
        W[lv] = w
        for g in m["items"]:
            grp_rows.append({"grouping": gname, "group": lv, "genotype": g, "worth": w[g],
                             "reliability": relg[g][0], "se": relg[g][1], "n": m["n"]})
    common = sorted(set.intersection(*[set(W[l]) for l in levels]))
    a = [W[levels[0]][g] for g in common]; b = [W[levels[1]][g] for g in common]
    from scipy.stats import kendalltau
    clim[f"{gname}_worth_tau"] = float(kendalltau(a, b)[0])
    # regret across the two groups, gosset::regret(bootstrap = FALSE) logic
    clim[f"{gname}_top"] = {l: max(common, key=lambda g: W[l][g]) for l in levels}
grp = pd.DataFrame(grp_rows)
grp.round(4).to_csv(f"{OUT}/reliability-by-group.csv", index=False)

# regret over the two seasons, worth normalised within season
W = {l: grp[(grp.grouping == "season") & (grp.group == l)].set_index("genotype").worth for l in ["2023-24", "2024-25"]}
common = sorted(set(W["2023-24"].index) & set(W["2024-25"].index))
reg = []
for g in common:
    r = [W[l][common].max() - W[l][g] for l in W]
    reg.append({"genotype": g, "worst_regret": max(r), "mean_worth": float(np.mean([W[l][g] for l in W]))})
reg = pd.DataFrame(reg).sort_values("worst_regret")
reg.round(4).to_csv(f"{OUT}/regret-seasons.csv", index=False)

# ---- 5. profile gate and index ---------------------------------------------
tpp = pd.read_csv("data/tpp-groundnut-eaf.csv")
tmap = pd.read_csv("data/tpp-trait-map.csv")
tier = {"Essential: Improve": 3, "Essential: Maintain": 2, "Nice to Have": 1}

trait_rel = {}
for tr in tmap.tricot_trait.unique():
    per = orderings(tr)
    m = fit(per)
    trait_rel[tr] = (pl.reliability(m, CHECK), len(per))
pd.DataFrame([{"trait": tr, "genotype": g, "reliability": v[0], "se": v[1], "n": n}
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
        rec = {"tpp_id": tid, "genotype": g, "fails": []}
        for _, t in w.iterrows():
            d_ = trait_rel[t.tricot_trait][0]
            if g not in d_: continue
            r, se = d_[g]
            rec[t.tricot_trait] = r
            if t.requirement.startswith("Essential") and r + se < 0.5:
                rec["fails"].append(t.tricot_trait)
        for col in ["w_profile", "w_farmer"]:
            ww = w.set_index("tricot_trait")[col]
            have = [x for x in ww.index if x in rec]
            rec["index_" + col[2:]] = sum(ww[x] * rec[x] for x in have) / sum(ww[x] for x in have)
        rec["passes"] = len(rec["fails"]) == 0
        rec["fails"] = ";".join(rec["fails"])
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
    fig, ax = plt.subplots(figsize=(7, 6.2))
    col = [RDBU["pos"] if r - s > 0.5 else (RDBU["neg"] if r + s < 0.5 else "#878787")
           for r, s in zip(df.reliability, df.se)]
    ax.errorbar(df.reliability, range(len(df)), xerr=df.se, fmt="none", ecolor="#878787", capsize=3, lw=1)
    ax.scatter(df.reliability, range(len(df)), c=col, s=45, zorder=3)
    ax.axvline(0.5, color="#4d4d4d", lw=1.5)
    ax.set_yticks(range(len(df))); ax.set_yticklabels(df.genotype)
    ax.set_xlabel(f"Probability of being preferred over {CHECK}")
    if title: ax.set_title(title, loc="left", fontsize=11)
    fig.tight_layout(); fig.savefig(fname, dpi=200); plt.close(fig)

relplot(rel[(rel.season == "pooled") & (rel.genotype != CHECK)], f"{OUT}/reliability-pooled.png")

fig, ax = plt.subplots(figsize=(7, 6))
k = kt.sort_values("kendall_tau")
ax.barh(k.trait.str.replace("_", " "), k.kendall_tau, color=SET1[1], height=0.65)
ax.set_xlabel("Kendall tau with overall preference")
fig.tight_layout(); fig.savefig(f"{OUT}/kendall-tau.png", dpi=200); plt.close(fig)

# worth in each season and climate group, for the five most preferred entries pooled
top = rel[(rel.season == "pooled") & (rel.genotype != CHECK)].sort_values("reliability", ascending=False).genotype.head(5).tolist()
fig, axes = plt.subplots(1, 3, figsize=(13, 4.6), sharey=True)
for ax, gname in zip(axes, ["season", "rainfall", "temperature"]):
    sub = grp[(grp.grouping == gname) & (grp.genotype.isin(top))]
    levels = sorted(sub.group.unique())
    for i, g in enumerate(top):
        y = [(sub[(sub.group == l) & (sub.genotype == g)].reliability.tolist() or [np.nan])[0] for l in levels]
        ax.plot([0, 1], y, marker="o", color=SET1[i], lw=2, label=g)
    ax.axhline(0.5, color="#4d4d4d", lw=1)
    ax.set_xticks([0, 1]); ax.set_xticklabels(levels); ax.set_xlim(-0.3, 1.3)
    ax.set_title(gname.capitalize(), loc="left", fontsize=11)
axes[0].set_ylabel(f"P(preferred over {CHECK})")
axes[2].legend(frameon=False, fontsize=12, loc="center left", bbox_to_anchor=(1, 0.5))
fig.tight_layout(); fig.savefig(f"{OUT}/stability.png", dpi=200); plt.close(fig)

g1 = gate[gate.tpp_id == "TPP00420"].sort_values("index_farmer")
fig, ax = plt.subplots(figsize=(7, 6.2))
ax.scatter(g1.index_profile, range(len(g1)), marker="s", s=40, color=SET1[3], label="Profile weights", zorder=3)
ax.scatter(g1.index_farmer, range(len(g1)), marker="o", s=45,
           color=[RDBU["pos"] if p else RDBU["neg"] for p in g1.passes], label="Farmer weights (blue passes the gate)", zorder=3)
for i, (a, b) in enumerate(zip(g1.index_profile, g1.index_farmer)):
    ax.plot([a, b], [i, i], color="#bababa", lw=1, zorder=1)
ax.axvline(0.5, color="#4d4d4d", lw=1)
ax.set_yticks(range(len(g1))); ax.set_yticklabels(g1.genotype)
ax.set_xlabel(f"Selection index (0.5 = {CHECK})")
ax.legend(frameon=False, loc="upper center", bbox_to_anchor=(0.4, -0.11), ncol=2, fontsize=11)
ax.set_xticks([0.40, 0.45, 0.50, 0.55])
fig.tight_layout(); fig.savefig(f"{OUT}/index.png", dpi=200); plt.close(fig)

print(json.dumps({**res, "climate": clim}, indent=1, default=float))
