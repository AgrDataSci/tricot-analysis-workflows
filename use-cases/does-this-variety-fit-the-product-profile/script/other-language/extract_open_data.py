"""Extract the farmer rankings of the five TARI groundnut trials from
tricot-data into one long CSV, so the R scripts and tests need no JSON reader.

    python3 script/other-language/extract_open_data.py /path/to/tricot-data
"""
import csv, json, sys
TD = sys.argv[1]
TRIALS = {"b22faa486952": "2021", "6cb1e0412309": "2021-22", "7525d0c24f31": "2022-23",
          "f9d88801f7fa": "2023-24", "c3c46a31b5cb": "2024-25"}
with open("data/groundnut-tza-rankings.csv", "w", newline="") as f:
    w = csv.writer(f)
    w.writerow(["season", "site_id", "trait", "moment_days", "genotype", "rank"])
    for t, season in TRIALS.items():
        d = json.load(open(f"{TD}/data/groundnut/groundnut-TZA-{t}.json"))
        for r in d["plot_data"]:
            if r["value_type"] != "rank" or r["value"] in (None, ""):
                continue
            w.writerow([season, r["site_id"], r["trait"], r["moment_days"] or 0,
                        r["genotype_name"], int(r["value"])])
