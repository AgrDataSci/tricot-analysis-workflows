# Which product concept do consumers prefer, and which attributes drive it?
# Python translation of script/01-analysis.R
#
# The R script is the source of truth. This file follows it step by step,
# for people and AI agents that cannot run R. tests/test_python_parity.py
# checks it against the reference values the R workflow writes. Report
# results from this file as "Python translation of the R workflow, checked
# against R reference outputs".
#
# Status: tested against R on synthetic data
# Decision record: decisions/consumer-concept-testing.md
#
# Run from the use-case folder with  python3 script/python/01-analysis.py

import os
import sys

import pandas as pd

import pyplackettluce as pl

sys.path.insert(0, os.path.join("script", "python"))
from functions import (attribute_adequacy, attribute_effects,
                       attribute_effects_by_group, build_rankings,
                       fit_attribute_model, predict_concepts)

os.makedirs("output", exist_ok=True)

# 1. Read data ------------------------------------------------------------
# The R workflow simulates the concept test with set.seed(). NumPy cannot
# reproduce R's random numbers, so this script reads the same data, written
# by tests/make-reference.R. To use your own data, read it here instead.
dat = pd.read_csv(os.path.join("data", "synthetic-concept-test.csv"))

# categorical attributes with the reference level first, as in R
levels = {"cooking": ["short", "long"], "packaging": ["sack", "branded"],
          "biofortified": ["no", "yes"]}
features = pd.read_csv(os.path.join("data", "concept-features.csv"))
for v, lv in levels.items():
    features[v] = pd.Categorical(features[v], categories=lv)

rk = build_rankings(dat, ["item_A", "item_B", "item_C"], ["overall_pos", "overall_neg"])
R = rk["rankings"]
group = dat["group"].to_numpy()[rk["valid"]]

print("Disconnected clusters:", pl.connectivity(R, verbose=False)["no"])

# 2. Free worths ----------------------------------------------------------
free = pl.PlackettLuce(R)
worth = pd.Series(pl.coef(free, log=True)).sort_values(ascending=False)
print((worth - worth.mean()).round(2))

# 3. Attribute model ------------------------------------------------------
form = "~ price + cooking + packaging + biofortified"
mod = fit_attribute_model(R, form, features)
ae = attribute_effects(mod)
print(ae.to_string(index=False, float_format="%.2f"))
print(attribute_adequacy(R, mod).to_string(index=False, float_format="%.3g"))

# 4. Do groups weigh the attributes differently? --------------------------
bg = attribute_effects_by_group(R, group, form, features)
print(bg["effects"].to_string(index=False, float_format="%.2f"))
print(bg["test"].to_string(index=False, float_format="%.3g"))

# 5. New concepts within the tested levels --------------------------------
new = pd.DataFrame({"concept": ["New 1", "New 2"], "price": [1, 2],
                    "cooking": ["short", "short"], "packaging": ["branded", "sack"],
                    "biofortified": ["yes", "yes"]})
for v, lv in levels.items():
    new[v] = pd.Categorical(new[v], categories=lv)
pc = predict_concepts(mod, features, new, reference="Concept D")
print(pc.to_string(index=False, float_format="%.2f"))

# 6. Outputs --------------------------------------------------------------
ae.to_csv(os.path.join("output", "attribute-effects.csv"), index=False)
bg["effects"].to_csv(os.path.join("output", "attribute-effects-by-group.csv"), index=False)
pc.to_csv(os.path.join("output", "predicted-concepts.csv"), index=False)
