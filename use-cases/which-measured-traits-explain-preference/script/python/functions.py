# Functions for the use case "Which measured traits (lab or station) explain preference?"
# Python translation of script/helper/functions.R
#
# The R script is the source of truth. This file translates it function by
# function, with pyPlackettLuce (pladmm) for the preference model and
# lmm.py, a REML fit of the same model lme4 fits, for the genotype BLUPs.
# lme4 has no Python port. tests/test_python_parity.py checks both against
# the reference outputs that tests/make-reference.R writes. Change the R
# script first, regenerate the reference, then update this file until the
# parity test passes.
#
# Status: tested against R on synthetic data (tests/test_python_parity.py)
# Decision record: decisions/trait-associations.md, decisions/genetic-gain.md
#
# Scientific intent, approach, assumptions, alternatives and limits are those
# of script/helper/functions.R. Read them there.
#
# covariate_sensitivity() takes NumPy draws by default, so it differs from R
# within sampling error. It accepts the standard normal draws to use
# (`noise`), which is how the parity test reproduces R exactly.

import warnings

import numpy as np
import pandas as pd
from scipy import stats

import pyplackettluce as pl

from lmm import lmer, treatment_matrix


def check_genotype_names(ranked, measured):
    """Genotypes in both data sets, with a warning about the others."""
    ranked = list(dict.fromkeys(map(str, ranked)))
    measured = list(dict.fromkeys(map(str, measured)))
    only_ranked = [g for g in ranked if g not in measured]
    only_measured = [g for g in measured if g not in ranked]
    if only_ranked or only_measured:
        warnings.warn("genotypes not in both data sets. Ranked only: " +
                      ", ".join(only_ranked) + ". Measured only: " +
                      ", ".join(only_measured) + ". Check that names are harmonized")
    return [g for g in ranked if g in measured]


def _blue(d, use_region):
    """BLUE per genotype from y ~ 0 + g + region, region with sum contrasts."""
    gl = sorted(pd.unique(d["g"]))
    cols = [(d["g"] == g).to_numpy(dtype=float) for g in gl]
    if use_region:
        rl = sorted(pd.unique(d["region"]))
        last = (d["region"] == rl[-1]).to_numpy(dtype=float)
        for r in rl[:-1]:
            cols.append((d["region"] == r).to_numpy(dtype=float) - last)
    X = np.column_stack(cols)
    y = d["y"].to_numpy(dtype=float)
    beta, *_ = np.linalg.lstsq(X, y, rcond=None)
    res = y - X @ beta
    s2 = res @ res / (len(y) - X.shape[1])
    se = np.sqrt(s2 * np.diag(np.linalg.inv(X.T @ X)))
    return gl, beta[:len(gl)], se[:len(gl)]


def trait_estimates(lab, traits, genotype="genotype", region=None):
    """BLUE, BLUP and repeatability of each measured trait per genotype."""
    lab = lab.copy()
    lab[genotype] = lab[genotype].astype(str)
    geno = sorted(pd.unique(lab[genotype]))

    use_region = False
    if region is not None:
        lab[region] = lab[region].astype(str)
        spread = lab.groupby(genotype)[region].nunique()
        if lab[region].nunique() < 2:
            use_region = False
        elif (spread == 1).all():
            warnings.warn("each genotype was measured in one region only, so "
                          "region and genotype effects are confounded. Region "
                          "is left out and genotype estimates include regional "
                          "differences")
        else:
            use_region = True

    est, rep = [], []
    for tr in traits:
        cols = [tr, genotype] + ([region] if use_region else [])
        d = lab.loc[lab[tr].notna(), cols].reset_index(drop=True)
        d.columns = ["y", "g"] + (["region"] if use_region else [])

        g_names, blue, blue_se = _blue(d, use_region)

        X, _ = treatment_matrix(d, ["region"] if use_region else [])
        mix = lmer(d["y"], X, {"g": d["g"]})
        re = mix["ranef"]["g"].set_index("grp")
        vg, ve = mix["vc"]["g"], mix["sigma2"]
        counts = d["g"].value_counts()
        n_bar = counts.mean()

        est.append(pd.DataFrame({"genotype": g_names, "trait": tr,
                                 "blue": blue - blue.mean(), "blue_se": blue_se,
                                 "blup": re.loc[g_names, "condval"].to_numpy(),
                                 "blup_se": re.loc[g_names, "condsd"].to_numpy(),
                                 "n": counts[g_names].to_numpy()}))
        rep.append({"trait": tr, "vg": vg, "ve": ve, "samples": n_bar,
                    "repeatability": vg / (vg + ve / n_bar),
                    "region_in_model": use_region})

    return {"estimates": pd.concat(est, ignore_index=True),
            "repeatability": pd.DataFrame(rep), "genotypes": geno}


def covariate_table(te, type="blue", standardize=True):
    """Wide table of covariates, one row per genotype."""
    e = te["estimates"]
    w = e.pivot(index="genotype", columns="trait", values=type)
    w = w[list(dict.fromkeys(e["trait"]))]
    w = w.loc[list(dict.fromkeys(e["genotype"]))]
    if standardize:
        w = (w - w.mean()) / w.std(ddof=1)
    w = w.reset_index()
    w.columns.name = None
    return w


def collinearity_check(covariates, max_cor=0.85, max_vif=10):
    """Variance inflation factors and highly correlated pairs of traits."""
    X = covariates.drop(columns="genotype")
    r = X.corr()
    try:
        vif = pd.Series(np.diag(np.linalg.inv(r.to_numpy())), index=r.columns)
    except np.linalg.LinAlgError:
        vif = pd.Series(np.inf, index=r.columns)

    pairs = [(r.index[i], r.columns[j], r.iloc[i, j])
             for j in range(r.shape[1]) for i in range(j)
             if abs(r.iloc[i, j]) > max_cor]
    pairs = pd.DataFrame(pairs, columns=["trait_1", "trait_2", "correlation"])

    flagged = list(vif.index[vif > max_vif])
    if flagged:
        warnings.warn(f"collinear covariates (VIF > {max_vif}): " + ", ".join(flagged) +
                      ". Their coefficients cannot be interpreted separately. "
                      "Drop derived traits or keep one trait per correlated group")

    return {"vif": vif, "pairs": pairs, "flagged": flagged}


def align_covariates(R, covariates):
    """Order the covariate table by the items of the rankings, by name."""
    items = list(R.items)
    miss = [i for i in items if i not in set(covariates["genotype"])]
    if miss:
        raise ValueError("ranked genotypes without measured traits: " + ", ".join(miss))
    return covariates.set_index("genotype", drop=False).loc[items].reset_index(drop=True)


def fit_trait_model(R, covariates, traits, min_df=2, rho=8):
    """Plackett-Luce model with worth as a function of measured traits."""
    n_items = len(R.items)
    df = (n_items - 1) - len(traits)
    if df < min_df:
        raise ValueError(f"{len(traits)} covariates for {n_items} genotypes leaves "
                         f"{df} degrees of freedom. Use fewer traits")
    f = "~ " + " + ".join(traits)
    return pl.pladmm(R, f, data=align_covariates(R, covariates), rho=rho)


def trait_effects(mod):
    """Trait effects with standard errors, 95% intervals and p-values."""
    s = pl.summary(mod).coefficients
    s = s[s.index != "(Intercept)"]
    est = s["Estimate"].to_numpy(dtype=float)
    se = s["Std. Error"].to_numpy(dtype=float)
    return pd.DataFrame({"trait": list(s.index), "estimate": est, "se": se,
                         "lower": est - 1.96 * se, "upper": est + 1.96 * se,
                         "p_value": s["Pr(>|z|)"].to_numpy(dtype=float)})


def trait_model_adequacy(R, mod):
    """Likelihood-ratio test of the trait model against free worths."""
    free = pl.PlackettLuce(R, npseudo=0)
    dev = 2 * (free.loglik - float(pl.logLik(mod)))
    df = (len(R.items) - 1) - mod.rank
    return pd.DataFrame({"deviance": [dev], "df": [df],
                         "p_value": [stats.chi2.sf(dev, df)]})


def covariate_sensitivity(R, te, traits, ndraw=50, seed=1, rho=8, noise=None):
    """How much trait effects move when BLUEs are redrawn within their error.

    `noise`, if given, is a matrix of standard normal draws, one row per draw
    and one column per row of te["estimates"].
    """
    base = trait_effects(fit_trait_model(R, covariate_table(te), traits, rho=rho))
    if noise is None:
        noise = np.random.default_rng(seed).standard_normal((ndraw, len(te["estimates"])))

    draws = []
    for z in noise:
        e = {**te, "estimates": te["estimates"].copy()}
        e["estimates"]["blue"] = e["estimates"]["blue"] + e["estimates"]["blue_se"] * z
        eff = trait_effects(fit_trait_model(R, covariate_table(e), traits, rho=rho))
        draws.append(eff.set_index("trait").loc[base["trait"], "estimate"].to_numpy())
    draws = np.array(draws).T

    return pd.DataFrame({"trait": base["trait"], "estimate": base["estimate"],
                         "draw_sd": draws.std(axis=1, ddof=1),
                         "same_sign": (np.sign(draws) == np.sign(base["estimate"].to_numpy())[:, None]).mean(axis=1)})
