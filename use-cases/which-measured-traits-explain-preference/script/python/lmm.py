# Linear mixed model with independent random intercepts, fitted by REML
#
# A small re-implementation of what lme4::lmer() does for models of the form
#   y ~ fixed + (1 | a) + (1 | b) + ...
# with crossed or nested random intercepts. It minimises the same profiled
# REML criterion over the same parameters (the ratio of each random-effect
# standard deviation to the residual one, bounded at zero), and returns the
# variance components, the conditional modes (BLUPs) and their conditional
# standard deviations, as lme4::VarCorr() and lme4::ranef(condVar = TRUE) do.
# lme4 has no Python port. tests/test_python_parity.py checks this against
# lme4 on the use-case data.
#
# Dense matrices are used, which is fine up to a few thousand observations.

import numpy as np
import pandas as pd
from scipy import linalg, optimize


def treatment_matrix(data, terms, intercept=True):
    """Fixed-effect design with treatment contrasts and R's level order."""
    cols = [np.ones(len(data))] if intercept else []
    names = ["(Intercept)"] if intercept else []
    for t in terms:
        x = data[t]
        if pd.api.types.is_numeric_dtype(x):
            cols.append(x.to_numpy(dtype=float))
            names.append(t)
        else:
            levels = sorted(pd.unique(x.astype(str)))
            for lv in levels[1:] if intercept else levels:
                cols.append((x.astype(str) == lv).to_numpy(dtype=float))
                names.append(f"{t}{lv}")
    return np.column_stack(cols), names


def indicator(f):
    """Indicator matrix of a grouping factor, levels in R's sorted order."""
    f = pd.Series(f).astype(str)
    levels = sorted(pd.unique(f))
    Z = (f.to_numpy()[:, None] == np.array(levels)[None, :]).astype(float)
    return Z, levels


def _criterion(theta, y, X, Zs):
    n, p = X.shape
    H = np.eye(n)
    for t, Z in zip(theta, Zs):
        H += t * t * (Z @ Z.T)
    c = linalg.cho_factor(H, lower=True)
    logdet_H = 2 * np.log(np.diag(c[0])).sum()
    HiX = linalg.cho_solve(c, X)
    XtHiX = X.T @ HiX
    beta = linalg.solve(XtHiX, HiX.T @ y, assume_a="pos")
    r = y - X @ beta
    Hir = linalg.cho_solve(c, r)
    s2 = r @ Hir / (n - p)
    sign, logdet_X = np.linalg.slogdet(XtHiX)
    dev = (n - p) * np.log(s2) + logdet_H + logdet_X
    return dev, beta, s2, Hir


def lmer(y, X, groups):
    """REML fit of y = X beta + sum_k Z_k u_k + e.

    groups: dict name -> factor values (one random intercept per name).
    Returns a dict with beta, sigma2 (residual), vc (variance per group),
    and ranef, a dict name -> DataFrame(grp, condval, condsd).
    """
    y = np.asarray(y, dtype=float)
    Zs, levels = [], []
    for g in groups.values():
        Z, lv = indicator(g)
        Zs.append(Z)
        levels.append(lv)

    # Nelder-Mead on |phi| from several starts, as robust as lme4's bobyqa
    # on this bounded problem, then the best point is kept
    f = lambda phi: _criterion(np.abs(phi), y, X, Zs)[0]
    best = None
    for start in (1.0, 0.5, 0.2, 2.0, 0.05):
        res = optimize.minimize(f, np.full(len(Zs), start), method="Nelder-Mead",
                                options={"xatol": 1e-10, "fatol": 1e-12,
                                         "maxiter": 20000, "maxfev": 20000})
        if best is None or res.fun < best.fun:
            best = res
    theta = np.abs(best.x)
    _, beta, s2, Hir = _criterion(theta, y, X, Zs)

    # conditional modes and conditional variances given beta, as lme4
    Z = np.hstack(Zs)
    lam = np.concatenate([np.full(Zk.shape[1], t) for t, Zk in zip(theta, Zs)])
    u = lam * lam * (Z.T @ Hir)
    M = (lam[:, None] * (Z.T @ Z)) * lam[None, :] + np.eye(len(lam))
    cv = s2 * lam * lam * np.diag(np.linalg.inv(M))

    ranef, k = {}, 0
    for name, Zk, lv in zip(groups, Zs, levels):
        q = Zk.shape[1]
        ranef[name] = pd.DataFrame({"grp": lv, "condval": u[k:k + q],
                                    "condsd": np.sqrt(cv[k:k + q])})
        k += q

    return {"beta": beta, "sigma2": s2, "theta": theta,
            "vc": {name: s2 * t * t for name, t in zip(groups, theta)},
            "ranef": ranef}
