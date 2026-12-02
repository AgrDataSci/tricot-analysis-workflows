"""Give every groundnut site a region and an agroecological zone.

Only the 2024-25 trial records the region (adm1). Sites of the other trials
take the region of the nearest site with a recorded region anywhere in the
Tanzanian trials of tricot-data, and the distance to it is kept. Zones come
from data/tz-regions-zones.csv, the grouping of regions that TARI uses.

    python3 script/other-language/assign_regions.py /path/to/tricot-data
"""
import csv, glob, json, math, sys
TD = sys.argv[1]
FIX = {"Arumeru": "Arusha", "Bukoba": "Kagera", "Kagrra": "Kagera"}
zone = {r["Region"]: r["Zone"] for r in csv.DictReader(open("data/tz-regions-zones.csv"))}

ref = []
for f in glob.glob(f"{TD}/data/*/*-TZA-*.json"):
    for s in json.load(open(f))["site_data"]:
        if s.get("adm1") and s.get("longitude") is not None:
            ref.append((s["longitude"], s["latitude"], FIX.get(s["adm1"], s["adm1"])))


def km(x1, y1, x2, y2):
    p1, p2 = math.radians(y1), math.radians(y2)
    a = math.sin((p2 - p1) / 2) ** 2 + math.cos(p1) * math.cos(p2) * math.sin(math.radians(x2 - x1) / 2) ** 2
    return 2 * 6371 * math.asin(math.sqrt(a))


with open("data/site-regions.csv", "w", newline="") as out:
    w = csv.writer(out)
    w.writerow(["site_id", "region", "zone", "source", "distance_km"])
    for f in sorted(glob.glob(f"{TD}/data/groundnut/groundnut-TZA-*.json")):
        for s in json.load(open(f))["site_data"]:
            if s.get("adm1"):
                r, src, dist = s["adm1"], "recorded", 0
            elif s.get("longitude") is not None:
                x, y = s["longitude"], s["latitude"]
                b = min(ref, key=lambda p: (p[0] - x) ** 2 + (p[1] - y) ** 2)
                r, src, dist = b[2], "nearest site", round(km(x, y, b[0], b[1]), 1)
            else:
                r, src, dist = "", "no coordinates", ""
            w.writerow([s["site_id"], r, zone.get(r, ""), src, dist])
