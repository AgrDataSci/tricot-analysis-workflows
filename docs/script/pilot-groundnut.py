# Pilot of the working paper, groundnut in Tanzania
#
# Builds the figures, figure data and reference check of the pilot section in
# docs/content/report.md from the Python translation of the use case
# does-this-variety-fit-the-product-profile. Run from the repository root,
# after installing the ports pinned in requirements-python.txt and
# requirements-pygosset.txt, and after running the use case
#
#   cd use-cases/does-this-variety-fit-the-product-profile
#   python3 -m pytest -q tests/test_python_parity.py
#   python3 script/python/02-groundnut-tanzania.py
#   cd ../..
#   python3 docs/script/pilot-groundnut.py
#
# The R scripts of the use case are the source of truth. The reference check
# compares the Python outputs with the R reference values in tests/reference/.

import os

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np
import pandas as pd

uc = os.path.join("use-cases", "does-this-variety-fit-the-product-profile")
res = os.path.join(uc, "output", "groundnut-tanzania-python")
ref = os.path.join(uc, "tests", "reference")
docs_out = os.path.join("docs", "output")
for d in ("figures", "figure-data", "tables"):
    os.makedirs(os.path.join(docs_out, d), exist_ok=True)
check = "Mnanje 2009"

plt.rcParams.update({"font.size": 8, "axes.titlesize": 8, "axes.labelsize": 8,
                     "xtick.labelsize": 7, "ytick.labelsize": 7, "legend.fontsize": 7,
                     "axes.spines.top": False, "axes.spines.right": False,
                     "axes.titlelocation": "left", "legend.frameon": False,
                     "savefig.dpi": 400, "savefig.bbox": "tight"})

# 1. Beat the check -------------------------------------------------------
# Pooled reliability against the check for entries ranked by at least 50
# farmers, with 95% intervals of plus or minus 1.96 standard errors. An entry
# is above or below the check where its interval excludes 0.5.
ro = pd.read_csv(os.path.join(res, "reliability-overall.csv"))
p = ro[(ro.season == "pooled") & (ro.genotype != check) & (ro.n >= 50)].copy()
p["lo"] = p.reliability - 1.96 * p.se
p["hi"] = p.reliability + 1.96 * p.se
p["call"] = np.where(p.lo > 0.5, "above", np.where(p.hi < 0.5, "below", "level"))
p = p.sort_values("reliability").reset_index(drop=True)
p.to_csv(os.path.join(docs_out, "figure-data", "fig-beat-the-check.csv"), index=False)

sty = {"above": dict(color="#1b9e77", marker="o", mfc="#1b9e77", label="Preferred to the check"),
       "level": dict(color="#666666", marker="o", mfc="white", label="Not distinguishable"),
       "below": dict(color="#666666", marker="v", mfc="#666666", label="Less preferred")}
fig, ax = plt.subplots(figsize=(2.9, 4.3))
for c, s in sty.items():
    q = p[p.call == c]
    ax.errorbar(q.reliability, q.index, xerr=[q.reliability - q.lo, q.hi - q.reliability],
                fmt=s["marker"], color=s["color"], mfc=s["mfc"], mec=s["color"], ms=3, lw=0.7,
                capsize=0, label=s["label"])
ax.axvline(0.5, color="#d95f02", ls="--", lw=0.9)
ax.text(0.51, 1.5, "Mnanje 2009\n(check)", color="#a84802", fontsize=7, va="center")
ax.set_yticks(p.index)
ax.set_yticklabels(p.genotype)
ax.set_xlabel("Probability of being preferred\nto the check")
ax.set_title("Two entries beat the check")
ax.set_xlim(0.2, 0.8)
ax.set_xticks([0.2, 0.4, 0.5, 0.6, 0.8])
ax.margins(y=0.02)
ax.legend(loc="upper center", bbox_to_anchor=(0.3, -0.16), ncol=1, handletextpad=0.3)
fig.savefig(os.path.join(docs_out, "figures", "fig-beat-the-check.png"))
plt.close(fig)

# 2. What drives choice ---------------------------------------------------
# Kendall tau between each trait ranking and the overall ranking of the same
# farmer, with the number of farmers who ranked both.
kt = pd.read_csv(os.path.join(res, "kendall-tau.csv"))
kt.to_csv(os.path.join(docs_out, "figure-data", "fig-what-drives-choice.csv"), index=False)
lab = {"grain_color": "Grain colour", "marketability": "Marketability", "grain_size": "Grain size",
       "yield_rank": "Yield", "pod_yield_rank": "Pod yield", "oil_content": "Oil content",
       "haulm_yield": "Haulm yield", "maturity": "Maturity", "harvest_labour": "Harvest labour",
       "shelling": "Shelling", "drought_tolerance": "Drought tolerance",
       "disease_resistance": "Disease resistance", "vigor": "Vigour", "germination": "Germination",
       "flowering": "Flowering"}
k = kt.sort_values("kendall_tau").reset_index(drop=True)
fig, ax = plt.subplots(figsize=(2.9, 3.0))
ax.hlines(k.index, 0, k.kendall_tau, color="#9e9e9e", lw=0.8)
ax.plot(k.kendall_tau, k.index, "o", color="#1b9e77", ms=3.5)
for i, r in k.iterrows():
    ax.text(r.kendall_tau + 0.02, i, f"{r.kendall_tau:.2f}", va="center", fontsize=7)
ax.set_yticks(k.index)
ax.set_yticklabels([f"{lab[t]} ({n:,})".replace(",", " ") for t, n in zip(k.trait, k.n)])
ax.set_xlabel("Kendall tau with overall preference")
ax.set_title("Colour, market and size drive choice")
ax.set_xlim(0, 0.8)
ax.set_xticks([0, 0.2, 0.4, 0.6, 0.8])
ax.margins(y=0.03)
fig.savefig(os.path.join(docs_out, "figures", "fig-what-drives-choice.png"))
plt.close(fig)

# 3. Reference check against R -------------------------------------------
# Every reliability, Kendall tau, weight and index of the R reference for the
# groundnut data, compared with the Python outputs to 1e-6, plus the gate
# verdicts and the number of terminal nodes of the tree.
rows = []
rr = pd.read_csv(os.path.join(ref, "gn-reliability.csv"))
py_rel = pd.read_csv(os.path.join(res, "reliability-traits.csv"))
for _, r in rr.merge(py_rel, on=["trait", "genotype"], suffixes=("_r", "_py")).iterrows():
    for v in ("reliability", "se"):
        rows.append(("reliability", f"{r.trait}|{r.genotype}", v, r[v + "_r"], r[v + "_py"]))
for f_r, f_py, keys, vals in (("gn-kendall.csv", "kendall-tau.csv", ["trait"], ["kendall_tau"]),
                              ("gn-weights.csv", "weights.csv", ["tpp_id", "tricot_trait"], ["w_profile", "w_farmer"]),
                              ("gn-gate.csv", "gate-and-index.csv", ["tpp_id", "genotype"], ["index_profile", "index_farmer"])):
    a = pd.read_csv(os.path.join(ref, f_r))
    b = pd.read_csv(os.path.join(res, f_py))
    for _, r in a.merge(b, on=keys, suffixes=("_r", "_py")).iterrows():
        for v in vals:
            rows.append((f_r[3:-4], "|".join(str(r[x]) for x in keys), v, r[v + "_r"], r[v + "_py"]))
chk = pd.DataFrame(rows, columns=["output", "id", "index", "value", "got"])
chk["ok"] = np.isclose(chk.value.astype(float), chk.got.astype(float), atol=1e-6, rtol=0, equal_nan=True)
ga = pd.read_csv(os.path.join(ref, "gn-gate.csv")).merge(
    pd.read_csv(os.path.join(res, "gate-and-index.csv")), on=["tpp_id", "genotype"], suffixes=("_r", "_py"))
same = int((ga.verdict_r == ga.verdict_py).sum())
tr = int(pd.read_csv(os.path.join(ref, "gn-tree.csv")).terminal_nodes[0])
tp = int(pd.read_csv(os.path.join(res, "tree-summary.csv")).terminal_nodes[0])
chk = pd.concat([chk, pd.DataFrame([("gate", "all", "verdict", len(ga), same, same == len(ga)),
                                    ("tree", "all", "terminal_nodes", tr, tp, tr == tp)],
                                   columns=chk.columns)], ignore_index=True)
chk.to_csv(os.path.join(docs_out, "tables", "reference-check.csv"), index=False)
print(f"{int(chk.ok.sum())} of {len(chk)} reference values match R")
