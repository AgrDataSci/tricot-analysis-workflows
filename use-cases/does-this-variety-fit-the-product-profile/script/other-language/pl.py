"""Plackett-Luce for tricot rankings, matching PlackettLuce defaults.

Rankings are full orderings of 3 (or 2) items. A pseudo item with worth 1
gets npseudo = 0.5 wins and 0.5 losses against every item, as in
PlackettLuce(npseudo = 0.5). Estimates are log-worths; vcov from the Hessian.
"""
import numpy as np
from scipy.optimize import minimize


def _prep(rankings, items):
    idx = {g: i for i, g in enumerate(items)}
    R = [[idx[g] for g in r] for r in rankings]
    return R


def negll(theta, R, n, npseudo):
    # theta: log-worth of n items
    ll = 0.0
    grad = np.zeros(n)
    w = np.exp(theta)
    for r in R:
        for k in range(len(r) - 1):
            rest = r[k:]
            s = w[rest].sum()
            ll += theta[r[k]] - np.log(s)
            grad[r[k]] += 1
            grad[rest] -= w[rest] / s
    # pseudo comparisons against item with worth 1
    p = w / (1 + w)
    ll += npseudo * (np.log(1 - p) + np.log(p)).sum()
    grad += npseudo * ((-p) + (1 - p))
    return -ll, -grad


def fit(rankings, items, npseudo=0.5):
    R = _prep(rankings, items)
    n = len(items)
    # vectorise by grouping
    res = minimize(negll, np.zeros(n), args=(R, n, npseudo), jac=True, method="L-BFGS-B")
    theta = res.x
    H = hessian(theta, R, n, npseudo)
    V = np.linalg.inv(H)
    lldata = -negll(theta, R, n, 0.0)[0]
    return {"items": list(items), "coef": theta, "vcov": V, "loglik": lldata, "n": len(R)}


def hessian(theta, R, n, npseudo):
    w = np.exp(theta)
    H = np.zeros((n, n))
    for r in R:
        for k in range(len(r) - 1):
            rest = np.array(r[k:])
            s = w[rest].sum()
            p = w[rest] / s
            H[np.ix_(rest, rest)] -= np.outer(p, p)
            H[rest, rest] += p
    p = w / (1 + w)
    H[np.diag_indices(n)] += npseudo * 2 * p * (1 - p)
    return H


def worth(m):
    w = np.exp(m["coef"])
    return w / w.sum()


def reliability(m, ref):
    """Probability that each item is preferred over ref, with delta-method SE."""
    j = m["items"].index(ref)
    out = {}
    for i, g in enumerate(m["items"]):
        d = m["coef"][i] - m["coef"][j]
        var = m["vcov"][i, i] + m["vcov"][j, j] - 2 * m["vcov"][i, j]
        rel = 1 / (1 + np.exp(-d))
        se = rel * (1 - rel) * np.sqrt(max(var, 0))
        out[g] = (rel, se)
    return out


def kendall3(a, b):
    """Kendall tau between two orderings of the same items (lists best to worst)."""
    pa = {g: i for i, g in enumerate(a)}
    pb = {g: i for i, g in enumerate(b)}
    its = [g for g in a if g in pb]
    c = d = 0
    for x in range(len(its)):
        for y in range(x + 1, len(its)):
            s = np.sign(pa[its[x]] - pa[its[y]]) * np.sign(pb[its[x]] - pb[its[y]])
            c += s > 0
            d += s < 0
    t = c + d
    return (c - d) / t if t else np.nan
