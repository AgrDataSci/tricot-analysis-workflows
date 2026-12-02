"""Map the farmers who ranked overall preference in the five TARI groundnut
trials, coloured by season, over the agroecological zones TARI uses.

    python3 script/other-language/map_groundnut_tanzania.py /path/to/tricot-data /path/to/ne_10m_admin_1_states_provinces.geojson

Coordinates come from the site_data of the tricot-data JSON files, rounded to
two decimals as published. Region polygons come from Natural Earth admin-1
(public domain), whose lines predate the 2016 split of Songwe from Mbeya.
Zones follow data/tz-regions-zones.csv. Regions outside that table take the
zone usually given to them, listed in EXTRA_ZONES, and Zanzibar has none.
Equal Earth projection (Savric, Patterson and Jenny 2018), written out in
numpy. Seasons in ColorBrewer Set1, zones in ColorBrewer Pastel2.
Writes output/groundnut-tanzania/map-zones.png at 300 dpi.
"""
import csv, json, sys
import numpy as np, pandas as pd
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import matplotlib.patheffects as pe
from matplotlib.patches import Polygon
from matplotlib import font_manager as fm

TD, NE = sys.argv[1], sys.argv[2]
OUT = "output/groundnut-tanzania"
TRIALS = {"b22faa486952": "2021", "6cb1e0412309": "2021-22", "7525d0c24f31": "2022-23",
          "f9d88801f7fa": "2023-24", "c3c46a31b5cb": "2024-25"}
EXTRA_ZONES = {"Dar-Es-Salaam": "Eastern", "Pwani": "Eastern", "Kagera": "Lake",
               "Arusha": "Northern", "Kilimanjaro": "Northern", "Manyara": "Northern",
               "Tanga": "Northern", "Mbeya": "Southern highlands", "Njombe": "Southern highlands",
               "Rukwa": "Southern highlands"}
ZONE_FILL = {"Central": "#FDCDAC", "Southern highlands": "#B3E2CD", "Southern": "#CBD5E8",
             "Western": "#F4CAE4", "Lake": "#E6F5C9", "Eastern": "#FFF2AE", "Northern": "#F1E2CC"}
SEASON_COL = ["#E41A1C", "#377EB8", "#4DAF4A", "#984EA3", "#FF7F00"]
NEIGHBOURS = {"KEN", "UGA", "RWA", "BDI", "COD", "ZMB", "MWI", "MOZ"}
# label positions, longitude and latitude
LABELS = [("Lake", 32.9, -2.75), ("Western", 30.25, -5.2), ("Western", 34.75, -3.05),
          ("Central", 33.6, -5.55), ("Southern\nhighlands", 33.0, -8.15),
          ("Southern", 37.35, -10.2), ("Eastern", 37.6, -7.4), ("Northern", 36.6, -4.2)]

for f in fm.findSystemFonts():
    if "Inter" in f:
        fm.fontManager.addfont(f)
plt.rcParams["font.family"] = ["Inter", "DejaVu Sans"]

A1, A2, A3, A4 = 1.340264, -0.081106, 0.000893, 0.003796
M = np.sqrt(3) / 2


def equal_earth(lon, lat):
    lon = np.radians(np.asarray(lon, float)); lat = np.radians(np.asarray(lat, float))
    t = np.arcsin(M * np.sin(lat)); t2 = t * t; t6 = t2 ** 3
    x = 2 * np.sqrt(3) * lon * np.cos(t) / (3 * (9 * A4 * t6 * t2 + 7 * A3 * t6 + 3 * A2 * t2 + A1))
    y = t * (A4 * t6 * t2 + A3 * t6 + A2 * t2 + A1)
    return x, y


# farmers who ranked overall preference, as in the analysis
rk = pd.read_csv("data/groundnut-tza-rankings.csv")
farmers = rk[rk.trait.str.contains("overall")].drop_duplicates("site_id")[["season", "site_id"]]
xy = []
for t in TRIALS:
    d = json.load(open(f"{TD}/data/groundnut/groundnut-TZA-{t}.json"))
    xy += [(s["site_id"], s.get("longitude"), s.get("latitude")) for s in d["site_data"]]
farmers = farmers.merge(pd.DataFrame(xy, columns=["site_id", "lon", "lat"]), on="site_id", how="left")
n_season = farmers.groupby("season").size()
pts = farmers.dropna(subset=["lon", "lat"])
print(f"{len(farmers)} farmers, {len(pts)} with coordinates")

zone = {r["Region"]: r["Zone"] for r in csv.DictReader(open("data/tz-regions-zones.csv", encoding="utf-8-sig"))}
zone.update(EXTRA_ZONES)

fig, ax = plt.subplots(figsize=(13.6, 9.6))


def draw(geom, fc, ec, lw, z):
    polys = geom["coordinates"] if geom["type"] == "MultiPolygon" else [geom["coordinates"]]
    for p in polys:
        a = np.array(p[0]); x, y = equal_earth(a[:, 0], a[:, 1])
        ax.add_patch(Polygon(np.c_[x, y], closed=True, fc=fc, ec=ec, lw=lw, zorder=z))


for f in json.load(open(NE))["features"]:
    a = f["properties"].get("adm0_a3")
    if a == "TZA":
        draw(f["geometry"], ZONE_FILL.get(zone.get(f["properties"]["name"]), "white"), "#8C8C8C", 0.7, 2)
    elif a in NEIGHBOURS:
        draw(f["geometry"], "#EFF0EB", "#DDDDD8", 0.4, 1)

for season, col in zip(sorted(TRIALS.values()), SEASON_COL):
    d = pts[pts.season == season]; x, y = equal_earth(d.lon, d.lat)
    ax.scatter(x, y, s=30, c=col, ec="white", lw=0.6, zorder=3, label=f"{season} ({n_season[season]})")

for text, lo, la in LABELS:
    x, y = equal_earth(lo, la)
    ax.text(x, y, text, ha="center", va="center", fontsize=19, fontweight="bold", color="#3C3C3C",
            zorder=4, path_effects=[pe.withStroke(linewidth=3, foreground="white")])

x0, y0 = equal_earth(29.2, -11.9); x1, y1 = equal_earth(41.0, -0.9)
ax.set_xlim(x0, x1); ax.set_ylim(y0, y1); ax.set_aspect("equal"); ax.axis("off")
lg = ax.legend(loc="center left", bbox_to_anchor=(0.97, 0.5), title="Season (farmers)", frameon=True,
               facecolor="white", edgecolor="none", framealpha=0.9, fontsize=19, title_fontsize=19,
               handletextpad=0.3, markerscale=1.6)
lg._legend_box.align = "left"
fig.savefig(f"{OUT}/map-zones.png", dpi=300, bbox_inches="tight", facecolor="white")
