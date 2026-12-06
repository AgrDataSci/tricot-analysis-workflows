# Which measured traits (lab or station) explain preference?
# Python translation of script/01-analysis.R
#
# The R script is the source of truth. This file follows it step by step,
# for people and AI agents that cannot run R. tests/test_python_parity.py
# checks it against the reference values the R workflow writes. Report
# results from this file as "Python translation of the R workflow, checked
# against R reference outputs". BLUPs come from lmm.py, a REML fit of the
# same model as lme4, checked against lme4 to 1e-4.
#
# Status: tested against R on synthetic data
# Decision record: decisions/trait-associations.md, decisions/genetic-gain.md
#
# Run from the use-case folder with  python3 script/python/01-analysis.py

import os
import sys

import pandas as pd

import pyplackettluce as pl
import pygosset as pg

sys.path.insert(0, os.path.join("script", "python"))
from functions import (check_genotype_names, collinearity_check,
                       covariate_sensitivity, covariate_table, fit_trait_model,
                       trait_effects, trait_estimates, trait_model_adequacy)

os.makedirs("output", exist_ok=True)

# 1. Read data ------------------------------------------------------------
# The R workflow simulates the lab and consumer data with set.seed(). NumPy
# cannot reproduce R's random numbers, so this script reads the same data,
# written by tests/make-reference.R. To use your own data, read it here
# instead, with observer, instrument, scale, timing and units recorded.
lab = pd.read_csv(os.path.join("data", "synthetic-lab.csv"))
consumers = pd.read_csv(os.path.join("data", "synthetic-consumers.csv"))

options = ["option_a", "option_b", "option_c"]
R = pg.rank_tricot(consumers, options, ["best_taste", "worst_taste"],
                   validate_rankings=True)

common = check_genotype_names(consumers[options].to_numpy().ravel(), lab["genotype"])
print("Genotypes in both data sets:", len(common))

# 2. Trait estimates per genotype -----------------------------------------
traits_all = ["hardness", "cohesiveness", "springiness", "colour_l",
              "soluble", "gumminess", "chewiness"]
te = trait_estimates(lab, traits_all, region="region")
print(te["repeatability"].to_string(index=False, float_format="%.2f"))

# 3. Collinearity ---------------------------------------------------------
cov_all = covariate_table(te, "blue")
cc_all = collinearity_check(cov_all)
print(cc_all["vif"].round(1))
print(cc_all["pairs"].to_string(index=False, float_format="%.2f"))

# derived texture traits (gumminess, chewiness) are products of the others
traits = ["hardness", "cohesiveness", "springiness", "colour_l", "soluble"]
cov = covariate_table(te, "blue")[["genotype"] + traits]
cc = collinearity_check(cov)
print(cc["vif"].round(1))

# 4. Trait model ----------------------------------------------------------
mod = fit_trait_model(R, cov, traits)
eff = trait_effects(mod)
print(eff.to_string(index=False, float_format="%.2f"))
print(trait_model_adequacy(R, mod).to_string(index=False, float_format="%.3g"))

# 5. BLUE against BLUP, standardized against raw --------------------------
mod_blup = fit_trait_model(R, covariate_table(te, "blup")[["genotype"] + traits], traits)


def raw(type):
    m = fit_trait_model(R, covariate_table(te, type, standardize=False)[["genotype"] + traits], traits)
    return pl.coef(m)[traits]


print(pd.DataFrame({"trait": traits,
                    "standardized_blue": pl.coef(mod)[traits].to_numpy(),
                    "standardized_blup": pl.coef(mod_blup)[traits].to_numpy(),
                    "raw_blue": raw("blue").to_numpy(),
                    "raw_blup": raw("blup").to_numpy()}).to_string(index=False, float_format="%.3g"))

# 6. Sensitivity to measurement error -------------------------------------
sens = covariate_sensitivity(R, te, traits, ndraw=50)
print(sens.to_string(index=False, float_format="%.2f"))

# 7. Outputs --------------------------------------------------------------
te["estimates"].to_csv(os.path.join("output", "trait-estimates.csv"), index=False)
te["repeatability"].to_csv(os.path.join("output", "trait-repeatability.csv"), index=False)
eff.to_csv(os.path.join("output", "trait-effects.csv"), index=False)
sens.to_csv(os.path.join("output", "trait-effects-sensitivity.csv"), index=False)
