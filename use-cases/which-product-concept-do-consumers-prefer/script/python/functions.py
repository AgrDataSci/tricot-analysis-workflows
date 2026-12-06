# Functions for the use case "Which product concept do consumers prefer?"
# Python translation of script/helper/functions.R
#
# The R script is the source of truth. This file translates it function by
# function with pyPlackettLuce (pladmm, the Plackett-Luce model with item
# attributes) and pygosset, for people and AI agents that cannot run R.
# tests/test_python_parity.py checks it against the reference outputs that
# tests/make-reference.R writes. Change the R script first, regenerate the
# reference, then update this file until the parity test passes.
#
# Status: tested against R on synthetic data (tests/test_python_parity.py)
# Decision record: decisions/consumer-concept-testing.md
#
# Scientific intent, approach, assumptions, alternatives and limits are those
# of script/helper/functions.R. Read them there.
#
# Attribute tables. Give categorical attributes as pandas Categorical with
# the reference level first, as factor levels in R, so the coefficients
# carry the same names (cookinglong, packagingbranded).

import numpy as np
import pandas as pd
from scipy import stats

import pyplackettluce as pl
import pygosset as pg


def build_rankings(data, items, input):
    """tricot rankings, keeping rows with at least two ranked items."""
    R = pg.rank_tricot(data=data, items=list(items), input=list(input),
                       validate_rankings=True)
    valid = (np.asarray(R.as_matrix()) > 0).sum(axis=1) >= 2
    return {"rankings": R[valid], "valid": valid}


def align_features(R, features, id="concept"):
    """Order the attribute table by the items of the rankings, by name."""
    items = list(R.items)
    missing = [i for i in items if i not in set(features[id])]
    if missing:
        raise ValueError("concepts without attributes: " + ", ".join(missing))
    return features.set_index(id, drop=False).loc[items].reset_index(drop=True)


def _formula(formula):
    return formula if isinstance(formula, str) else str(formula)


def fit_attribute_model(R, formula, features, id="concept", rho=8):
    """Plackett-Luce model with worth as a function of concept attributes."""
    return pl.pladmm(R, _formula(formula), data=align_features(R, features, id), rho=rho)


def attribute_effects(mod):
    """Attribute effects with standard errors, 95% intervals and p-values."""
    s = pl.summary(mod).coefficients
    est = s["Estimate"].to_numpy(dtype=float)
    se = s["Std. Error"].to_numpy(dtype=float)
    return pd.DataFrame({"term": list(s.index), "estimate": est, "se": se,
                         "lower": est - 1.96 * se, "upper": est + 1.96 * se,
                         "p_value": s["Pr(>|z|)"].to_numpy(dtype=float)})


def attribute_adequacy(R, mod):
    """Likelihood-ratio test of the attribute model against free worths."""
    free = pl.PlackettLuce(R, npseudo=0)
    ll_free = free.loglik
    ll_attr = float(pl.logLik(mod))
    df = (len(R.items) - 1) - mod.rank
    dev = 2 * (ll_free - ll_attr)
    return pd.DataFrame({"loglik_free": [ll_free], "loglik_attributes": [ll_attr],
                         "deviance": [dev], "df": [df],
                         "p_value": [stats.chi2.sf(dev, df)]})


def attribute_effects_by_group(R, group, formula, features, id="concept", rho=8):
    """Attribute effects per group and a test of one model for all groups."""
    pooled = fit_attribute_model(R, formula, features, id, rho)
    group = np.asarray(group)
    fits = {g: fit_attribute_model(R[np.flatnonzero(group == g)], formula,
                                   features, id, rho)
            for g in sorted(pd.unique(group))}

    effects = pd.concat([attribute_effects(m).assign(group=g) for g, m in fits.items()],
                        ignore_index=True)

    ll_groups = sum(float(pl.logLik(m)) for m in fits.values())
    dev = 2 * (ll_groups - float(pl.logLik(pooled)))
    df = (len(fits) - 1) * pooled.rank

    return {"effects": effects,
            "test": pd.DataFrame({"deviance": [dev], "df": [df],
                                  "p_value": [stats.chi2.sf(dev, df)]})}


def predict_concepts(mod, features, newdata, reference, id="concept"):
    """Predicted preference of new concepts against a reference concept.

    Refuses attribute values outside the tested levels or range, since that
    prediction is not supported by the data.
    """
    vars_ = [c for c in features.columns if c != id]
    for v in vars_:
        x, y = features[v], newdata[v]
        if pd.api.types.is_numeric_dtype(x):
            bad = (y < x.min()) | (y > x.max())
        else:
            bad = ~pd.Series(y).astype(str).isin(set(x.astype(str))).to_numpy()
        bad = np.asarray(bad)
        if bad.any():
            raise ValueError(f"attribute '{v}' of concepts "
                             + ", ".join(np.asarray(newdata[id])[bad])
                             + " is outside the tested levels, prediction is "
                             "not supported")

    both = pd.concat([features[[id] + vars_], newdata[[id] + vars_]], ignore_index=True)
    for v in vars_:
        if isinstance(features[v].dtype, pd.CategoricalDtype):
            both[v] = pd.Categorical(both[v].astype(str),
                                     categories=features[v].cat.categories)
    lw = pd.Series(mod.predict(both, type="lp").to_numpy(), index=both[id])

    diff = lw[list(newdata[id])].to_numpy() - lw[reference]
    return pd.DataFrame({"concept": list(newdata[id]),
                         "log_worth_vs_reference": diff,
                         "p_preferred_over_reference": 1 / (1 + np.exp(-diff))})
