# Functions for the use case "How do climate and environment shape variety performance?"
# Python translation of script/helper/functions.R
#
# The R script is the source of truth. This file translates it function by
# function with pyclimatrends (of climatrends), pyPlackettLuce (of
# PlackettLuce) and pygosset (of gosset), for people and AI agents that
# cannot run R. tests/test_python_parity.py checks it against the reference
# outputs that tests/make-reference.R writes. Change the R script first,
# regenerate the reference, then update this file until the parity test
# passes.
#
# Status: tested against R on synthetic data (tests/test_python_parity.py)
# Decision record: decisions/climate-environment.md
#
# Scientific intent, approach, assumptions, alternatives and limits are those
# of script/helper/functions.R. Read them there.
#
# Climate data. temp is a pyclimatrends.ClimaArray (points x days x 2, tmax
# and tmin), built with ClimaArray.from_frames(tmax, tmin), and rain a data
# frame of points x days, both with dates as column names. For real sites,
# fetch them with environment-data, the environment layer of maniva.

import warnings

import numpy as np
import pandas as pd
from scipy import stats

import pyclimatrends as pc
import pyplackettluce as pl


def phenology_window(temp, planting, tbase=None, degree_days=None, max_days=150):
    """Days from planting to the degree days of the crop stage.

    Translates phenology_window() in R. Phenology is required, with no
    default, because a guessed window can create or hide an effect.
    """
    if tbase is None or degree_days is None:
        raise ValueError("phenology is required, provide 'tbase' and "
                         "'degree_days' from a documented source for this "
                         "crop and these varieties")

    ndays = pc.GDD(temp, day_one=planting, span=max_days,
                   degree_days=degree_days, tbase=tbase,
                   return_as="ndays")["gdd"].to_numpy(dtype=float)

    # GDD() returns the full span when the threshold is not reached,
    # which would silently produce a window of max_days
    not_reached = ndays >= max_days
    if not_reached.any():
        warnings.warn(f"{not_reached.sum()} plots did not reach {degree_days} "
                      f"degree days within {max_days} days, their window is "
                      "set to NA")
        ndays[not_reached] = np.nan

    return ndays


def _rows(x, ok):
    if isinstance(x, pc.ClimaArray):
        return pc.ClimaArray(x.values[ok], x.dates)
    return x[ok]


def climate_indices(temp, rain, planting, span):
    """Temperature and rainfall indices over each plot's window."""
    span = np.asarray(span, dtype=float)
    planting = np.asarray(planting)
    ok = ~np.isnan(span)

    out = pd.DataFrame(np.nan, index=range(len(span)),
                       columns=["maxDT", "DTR", "SU", "Rtotal"])

    if not ok.any():
        return out

    tt = pc.temperature(_rows(temp, ok), day_one=planting[ok],
                        span=span[ok].astype(int))
    rr = pc.rainfall(_rows(rain, ok).reset_index(drop=True),
                     day_one=planting[ok], span=span[ok].astype(int))

    for c in ["maxDT", "DTR", "SU"]:
        out.loc[ok, c] = tt[c].to_numpy(dtype=float)
    out.loc[ok, "Rtotal"] = rr["Rtotal"].to_numpy(dtype=float)

    return out


def fit_climate_tree(R, covariates, alpha=0.01, minsize=100):
    """Plackett-Luce tree with the climate indices as partitioning variables."""
    G = pl.group(R, np.arange(1, len(R) + 1))
    d = covariates.reset_index(drop=True).assign(G=list(G))
    f = "G ~ " + " + ".join(covariates.columns)
    return pl.pltree(f, data=d, alpha=alpha, minsize=minsize)


def split_variables(tree):
    """Variables of the inner nodes, in node order (split_variables in R)."""
    cols = list(tree.data.columns)
    return [cols[n.split.varid] for n in tree.nodes() if not n.terminal]


def window_sensitivity(R, windows, temp, rain, planting, **kwargs):
    """Refit the tree with each window, to show how much the window matters."""
    rows = []
    for w, span in windows.items():
        ci = climate_indices(temp, rain, planting, span)
        keep = ci.notna().all(axis=1).to_numpy()
        tree = fit_climate_tree(R[keep], ci[keep], **kwargs)
        sv = split_variables(tree)
        rows.append({"window": w, "plots": int(keep.sum()),
                     "first_split": sv[0] if sv else "none",
                     "terminal_nodes": len(tree.nodeids(terminal=True)),
                     "loglik": float(tree.logLik())})
    return pd.DataFrame(rows)


def extrapolation_check(train, target, quantile=0.99):
    """Flag target sites outside the climate observed in the trial.

    Translates extrapolation_check() in R, with the range check and a
    Mahalanobis distance on a generalized inverse of the covariance.
    """
    train = train.dropna().reset_index(drop=True)
    target = target[list(train.columns)].reset_index(drop=True)

    lo = train.min()
    hi = train.max()
    out_range = ((target < lo) | (target > hi)).any(axis=1).to_numpy()

    constant = (hi - lo < np.sqrt(np.finfo(float).eps)).to_numpy()
    if constant.any():
        warnings.warn("indices with no variation in the trial are left out of "
                      "the Mahalanobis distance: " +
                      ", ".join(train.columns[constant]))

    X = train.loc[:, ~constant].to_numpy(dtype=float)
    Y = target.loc[:, ~constant].to_numpy(dtype=float)

    vals, vecs = np.linalg.eigh(np.cov(X, rowvar=False))
    keep = vals > vals.max() * 1e-8
    inv = vecs[:, keep] @ np.diag(1 / vals[keep]) @ vecs[:, keep].T
    D = Y - X.mean(axis=0)
    md = ((D @ inv) * D).sum(axis=1)
    unusual = md > stats.chi2.ppf(quantile, df=keep.sum())

    out = target.copy()
    out["outside_range"] = out_range
    out["mahalanobis"] = md
    out["unusual"] = unusual
    out["extrapolation"] = out_range | unusual
    return out
