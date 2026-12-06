# Functions for the use case "Which traits drive overall preference?"
# Python translation of script/helper/functions.R
#
# The R script is the source of truth. This file translates it function by
# function, with pygosset for rank_tricot() and pyPlackettLuce for
# connectivity(), for people and AI agents that cannot run R.
# tests/test_python_parity.py checks it against the reference outputs that
# tests/make-reference.R writes. Change the R script first, regenerate the
# reference, then update this file until the parity test passes.
#
# Status: tested against R on synthetic data (tests/test_python_parity.py)
# Decision record: decisions/trait-associations.md
#
# Scientific intent, approach, assumptions, alternatives and limits are those
# of script/helper/functions.R. Read them there.
#
# Bootstraps take NumPy draws by default, so intervals differ from R within
# sampling error. Pass `draws` (a matrix of 0-based row indices, one row per
# resample) to reuse a given set of resamples, which is how the parity test
# reproduces the R intervals exactly.
#
# Install the ports with
#   pip install "pygosset @ git+https://github.com/AgrDataSci/pygosset"

import warnings

import numpy as np
import pandas as pd

import pyplackettluce as pl
import pygosset as pg


def build_trait_rankings(data, items, traits):
    """Build rankings for several tricot traits.

    Translates build_trait_rankings() in R. Rows with an invalid entry are
    kept as empty rankings, and the number of valid rows per trait is
    reported so the loss of information is not hidden.
    """
    R = {t: pg.rank_tricot(data=data, items=list(items), input=list(inp),
                           validate_rankings=True)
         for t, inp in traits.items()}

    n_valid = pd.Series({t: int(((np.asarray(r.as_matrix()) > 0).sum(axis=1)
                                 >= 2).sum())
                         for t, r in R.items()})

    return {"rankings": R, "n_valid": n_valid, "n_rows": len(data)}


def check_connectivity(R):
    """Check that the comparison network of a rankings object is connected."""
    conn = pl.connectivity(R, verbose=False)

    connected = conn["no"] == 1

    if not connected:
        warnings.warn(f"the comparison network has {conn['no']} disconnected "
                      "clusters of items. Associations across clusters are "
                      "not comparable")

    return connected


def _matrix(R):
    return np.asarray(R.as_matrix(), dtype=float), list(R.items)


def row_kendall(x, y):
    """Kendall tau-b per row between two rankings objects.

    Translates row_kendall() in R. Uses only the items ranked in both
    rankings and returns the number of item pairs compared, the weight used
    to average across rows.
    """
    X, ix = _matrix(x)
    Y, iy = _matrix(y)
    if X.shape != Y.shape or ix != iy:
        raise ValueError("x and y must have the same rows and items")

    n, J = X.shape
    S = np.zeros(n)
    nx = np.zeros(n)
    ny = np.zeros(n)
    pairs = np.zeros(n)

    for a in range(J - 1):
        for b in range(a + 1, J):
            ok = (X[:, a] > 0) & (X[:, b] > 0) & (Y[:, a] > 0) & (Y[:, b] > 0)
            if not ok.any():
                continue
            dx = np.sign(X[:, a] - X[:, b]) * ok
            dy = np.sign(Y[:, a] - Y[:, b]) * ok
            S += dx * dy
            nx += dx != 0
            ny += dy != 0
            pairs += ok

    with np.errstate(invalid="ignore", divide="ignore"):
        tau = np.where((nx > 0) & (ny > 0), S / np.sqrt(nx * ny), np.nan)

    return pd.DataFrame({"tau": tau,
                         "pairs": np.where(np.isnan(tau), 0, pairs)})


def row_kendall_all(R):
    """Row-level Kendall tau for all pairs of traits.

    Translates row_kendall_all() in R. Returns arrays rows x traits x traits.
    """
    nm = list(R)
    p = len(nm)
    n = len(R[nm[0]])

    tau = np.full((n, p, p), np.nan)
    w = np.zeros((n, p, p))

    for i in range(p):
        tau[:, i, i] = 1
        w[:, i, i] = 1
        for j in range(i + 1, p):
            k = row_kendall(R[nm[i]], R[nm[j]])
            tau[:, i, j] = tau[:, j, i] = k["tau"]
            w[:, i, j] = w[:, j, i] = k["pairs"]

    return {"tau": tau, "w": w, "traits": nm}


def _subset(rk, traits):
    idx = [rk["traits"].index(t) for t in traits]
    return {"tau": rk["tau"][:, idx][:, :, idx],
            "w": rk["w"][:, idx][:, :, idx],
            "traits": list(traits)}


def average_tau(rk, rows=None):
    """Pair-weighted average of row-level tau, as a traits x traits frame."""
    tau = rk["tau"] if rows is None else rk["tau"][rows]
    w = rk["w"] if rows is None else rk["w"][rows]

    tau = np.where(np.isnan(tau), 0, tau)

    num = (tau * w).sum(axis=0)
    den = w.sum(axis=0)

    with np.errstate(invalid="ignore", divide="ignore"):
        out = num / den
    out[den == 0] = np.nan
    np.fill_diagonal(out, 1)

    return pd.DataFrame(out, index=rk["traits"], columns=rk["traits"])


def _cov2cor(m):
    d = np.sqrt(np.diag(m))
    return m / np.outer(d, d)


def tau_to_partial(tau, tol=1e-6):
    """Partial correlations from a Kendall tau matrix.

    Translates tau_to_partial() in R. Converts tau to the Pearson scale with
    r = sin(pi * tau / 2), clips small eigenvalues so the matrix is positive
    definite, and inverts it.
    """
    t = np.asarray(tau, dtype=float)
    if np.isnan(t).any():
        raise ValueError("some trait pairs were never ranked by the same "
                         "participants, partial correlations cannot be "
                         "computed")

    r = np.sin(np.pi * t / 2)

    vals, vecs = np.linalg.eigh(r)
    if vals.min() < tol:
        v = np.maximum(vals, tol)
        r = _cov2cor(vecs @ np.diag(v) @ vecs.T)

    P = -_cov2cor(np.linalg.inv(r))
    np.fill_diagonal(P, 1)

    names = tau.index if isinstance(tau, pd.DataFrame) else None
    return pd.DataFrame(P, index=names, columns=names)


def bootstrap_draws(n, nboot, seed=1):
    """Resamples of participants (0-based row indices), one row per resample."""
    rng = np.random.default_rng(seed)
    return rng.integers(0, n, size=(nboot, n))


def trait_association(rk, reference, traits=None, nboot=500, level=0.95,
                      seed=1, draws=None):
    """Marginal and partial association of each trait with a reference trait.

    Translates trait_association() in R. Intervals are bootstrap percentiles
    over resamples of participants (quantile type 7, as in R).
    """
    traits = list(rk["traits"]) if traits is None else list(traits)
    if reference not in traits or len(traits) < 2:
        raise ValueError("reference must be among at least two traits")

    rk = _subset(rk, traits)
    others = [t for t in traits if t != reference]

    def stat(rows):
        tau = average_tau(rk, rows)
        marg = tau.loc[others, reference].to_numpy()
        if len(traits) > 2:
            part = tau_to_partial(tau).loc[others, reference].to_numpy()
        else:
            part = np.sin(np.pi * marg / 2)
        return np.concatenate([marg, part])

    est = stat(None)

    n = rk["tau"].shape[0]
    if draws is None:
        draws = bootstrap_draws(n, nboot, seed)

    boot = np.array([stat(rows) for rows in draws]).T

    a = (1 - level) / 2
    ci = np.nanquantile(boot, [a, 1 - a], axis=1)

    k = len(others)
    return pd.DataFrame({"trait": others,
                         "tau": est[:k],
                         "tau_lower": ci[0, :k],
                         "tau_upper": ci[1, :k],
                         "partial": est[k:],
                         "partial_lower": ci[0, k:],
                         "partial_upper": ci[1, k:]})


def backward_selection(rk, reference, traits=None, nboot=500, level=0.95,
                       seed=1, draws=None):
    """Backward selection of traits on partial correlation with a reference.

    Translates backward_selection() in R. Each step uses the same resamples,
    as R does by resetting the seed.
    """
    keep = list(rk["traits"]) if traits is None else list(traits)
    if draws is None:
        draws = bootstrap_draws(rk["tau"].shape[0], nboot, seed)

    removed = []
    steps = []

    while True:
        tab = trait_association(rk, reference, keep, level=level, draws=draws)
        steps.append(tab)

        # distance of each interval from zero, negative when it includes zero
        gap = np.maximum(tab["partial_lower"], -tab["partial_upper"]).to_numpy()

        if (gap > 0).all() or len(tab) == 1:
            break

        drop = tab["trait"].iloc[int(np.argmin(gap))]
        removed.append(drop)
        keep = [t for t in keep if t != drop]

    if not (gap > 0).any():
        print(f"no trait has a partial association with {reference} whose "
              "interval excludes zero")

    return {"selected": tab[gap > 0].reset_index(drop=True),
            "removed": removed,
            "steps": steps}
