# Functions for the use case "Do on-farm and on-station results agree?"
# Python translation of script/helper/functions.R
#
# The R script is the source of truth. This file translates it function by
# function, with pyPlackettLuce for the on-farm rankings and lmm.py, a REML
# fit of the same mixed model lme4 fits, for the station trial. lme4 has no
# Python port. tests/test_python_parity.py checks both against the reference
# outputs that tests/make-reference.R writes. Change the R script first,
# regenerate the reference, then update this file until the parity test
# passes.
#
# Status: tested against R on synthetic data (tests/test_python_parity.py)
# Decision record: decisions/genetic-gain.md
#
# Scientific intent, approach, assumptions, alternatives and limits are those
# of script/helper/functions.R. Read them there.
#
# Split halves and bootstraps take NumPy draws by default, so they differ
# from R within sampling error. The functions accept the splits (`splits`)
# and resamples (`draws`) to use, which is how the parity test reproduces R.

import warnings

import numpy as np
import pandas as pd
from scipy import stats

import pyplackettluce as pl

from lmm import lmer, treatment_matrix


def station_heritability(station):
    """Variance components, entry-mean heritability and genotype BLUPs.

    Translates station_heritability() in R, the model
      yield ~ location + (1 | location:rep) + (1 | genotype) + (1 | genotype:location)
    fitted by REML.
    """
    d = station.copy()
    for c in ["genotype", "location", "rep"]:
        d[c] = d[c].astype(str)

    X, _ = treatment_matrix(d, ["location"])
    fit = lmer(d["yield"], X, {"location:rep": d["location"] + ":" + d["rep"],
                               "genotype": d["genotype"],
                               "genotype:location": d["genotype"] + ":" + d["location"]})

    vg = fit["vc"]["genotype"]
    vgl = fit["vc"]["genotype:location"]
    ve = fit["sigma2"]

    L = d["location"].nunique()
    r = d.groupby("location")["rep"].nunique().mean()

    H2 = vg / (vg + vgl / L + ve / (L * r))

    b = fit["ranef"]["genotype"]
    return {"model": fit,
            "components": pd.DataFrame({"genotype": [vg], "genotype_location": [vgl],
                                        "residual": [ve], "locations": [L], "reps": [r]}),
            "H2": H2,
            "blup": pd.DataFrame({"genotype": b["grp"], "blup": b["condval"]})}


def on_farm_worth(R):
    """Log-worth per genotype, centred on the mean."""
    co = pd.Series(pl.coef(pl.PlackettLuce(R), log=True))
    return pd.DataFrame({"genotype": co.index, "log_worth": (co - co.mean()).to_numpy()})


def split_draws(n, nsplit, seed=1):
    """Random halves of the participants, one boolean row per split."""
    rng = np.random.default_rng(seed)
    return np.array([rng.permutation(n) < n / 2 for _ in range(nsplit)])


def on_farm_reliability(R, nsplit=50, seed=1, splits=None):
    """Split-half correlation of log-worth and its Spearman-Brown reliability."""
    if splits is None:
        splits = split_draws(len(R), nsplit, seed)
    r = []
    for half in splits:
        a = pd.Series(pl.coef(pl.PlackettLuce(R[half]), log=True))
        b = pd.Series(pl.coef(pl.PlackettLuce(R[~half]), log=True))
        common = [i for i in a.index if i in b.index]
        r.append(np.corrcoef(a[common], b[common])[0, 1])
    m = np.mean(r)
    return pd.DataFrame({"split_half": [m], "reliability": [2 * m / (1 + m)]})


def agreement(blup, worth, top=5, nboot=1000, seed=1, draws=None):
    """Spearman correlation between station BLUPs and on-farm worth."""
    only_station = sorted(set(blup["genotype"]) - set(worth["genotype"]))
    only_farm = sorted(set(worth["genotype"]) - set(blup["genotype"]))
    if only_station or only_farm:
        warnings.warn("genotypes not in both trials are excluded: " +
                      ", ".join(only_station + only_farm) +
                      ". Check that names are harmonized")

    d = blup.merge(worth, on="genotype").sort_values("genotype", kind="stable").reset_index(drop=True)
    if len(d) < 5:
        raise ValueError("fewer than 5 genotypes in common, agreement cannot be assessed")

    def spearman(i):
        return stats.spearmanr(d["blup"].to_numpy()[i], d["log_worth"].to_numpy()[i])[0]

    if draws is None:
        draws = np.random.default_rng(seed).integers(0, len(d), size=(nboot, len(d)))
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        boot = np.array([spearman(i) for i in draws])

    top_station = d.sort_values("blup", ascending=False, kind="stable")["genotype"][:top]
    top_farm = d.sort_values("log_worth", ascending=False, kind="stable")["genotype"][:top]

    return {"summary": pd.DataFrame({"genotypes": [len(d)],
                                     "spearman": [spearman(np.arange(len(d)))],
                                     "lower": [np.nanquantile(boot, 0.025)],
                                     "upper": [np.nanquantile(boot, 0.975)],
                                     "top_overlap": [len(set(top_station) & set(top_farm))],
                                     "top": [top]}),
            "table": d.sort_values("blup", ascending=False, kind="stable").reset_index(drop=True)}
