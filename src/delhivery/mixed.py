"""Linear mixed model with crossed origin and destination hubs plus corridors.

    y = X beta + a[origin] + b[dest] + c[corridor] + e

fitted by REML. The corridor block of the mixed-model equations is diagonal, so it
is absorbed exactly and only a (origins + destinations + fixed) dense system is
left to factorise. That makes ~5,800 random effects fit in seconds.
"""

from __future__ import annotations

from dataclasses import dataclass

import numpy as np
import pandas as pd
from scipy import linalg, optimize, sparse

GROUPS = ("origin", "dest", "corridor")


@dataclass
class MixedFit:
    names: list[str]
    beta: np.ndarray
    beta_se: np.ndarray
    sigma2: float                 # residual variance
    var: dict[str, float]         # variance of each random effect
    effects: dict[str, pd.Series]
    effect_se: dict[str, pd.Series]
    total: pd.DataFrame           # origin + dest + corridor effect per corridor, with se
    fixed_var: float
    residuals: np.ndarray
    fitted: np.ndarray
    converged: bool

    def fixed_table(self) -> pd.DataFrame:
        lo, hi = self.beta - 1.96 * self.beta_se, self.beta + 1.96 * self.beta_se
        return pd.DataFrame({"term": self.names, "coef": self.beta, "se": self.beta_se,
                             "pct": np.expm1(self.beta) * 100, "pct_lo": np.expm1(lo) * 100,
                             "pct_hi": np.expm1(hi) * 100})

    def variance_shares(self) -> dict[str, float]:
        parts = {"fixed": self.fixed_var, **self.var, "residual": self.sigma2}
        tot = sum(parts.values())
        return {k: v / tot for k, v in parts.items()}

    def predict(self, X: np.ndarray, keys: pd.DataFrame) -> np.ndarray:
        """Unseen hubs and corridors get an effect of zero (the network average)."""
        out = X @ self.beta
        for g in GROUPS:
            out = out + keys[g].map(self.effects[g]).fillna(0.0).to_numpy()
        return out


def fit(y, X: np.ndarray, names: list[str], keys: pd.DataFrame) -> MixedFit:
    y, X = np.asarray(y, float), np.asarray(X, float)
    n, p = X.shape
    codes, levels = {}, {}
    for g in GROUPS:
        codes[g], levels[g] = pd.factorize(keys[g], sort=True)
    qa, qb, qc = (len(levels[g]) for g in GROUPS)
    ind = lambda c, q: sparse.csr_matrix((np.ones(n), (np.arange(n), c)), shape=(n, q))  # noqa: E731
    W = sparse.hstack([ind(codes["origin"], qa), ind(codes["dest"], qb), sparse.csr_matrix(X)]).tocsr()
    Zc = ind(codes["corridor"], qc)
    WtW, Wty = (W.T @ W).toarray(), W.T @ y
    B, nc, cy = (Zc.T @ W).tocsr(), np.bincount(codes["corridor"], minlength=qc).astype(float), Zc.T @ y
    yty, m = float(y @ y), qa + qb

    def system(theta):
        ta, tb, tc = theta
        scale = np.r_[np.full(qa, ta), np.full(qb, tb), np.ones(p)]
        shrink = tc**2 / (tc**2 * nc + 1)
        BtS = B.T.multiply(shrink).tocsr()
        S = (WtW - (BtS @ B).toarray()) * scale[:, None] * scale[None, :]
        S[np.arange(m), np.arange(m)] += 1.0
        return S, (Wty - BtS @ cy) * scale, yty - float(cy @ (shrink * cy)), scale

    def deviance(theta):
        S, r, yy, _ = system(theta)
        L = linalg.cholesky(S, lower=True, overwrite_a=True, check_finite=False)
        z = linalg.solve_triangular(L, r, lower=True, check_finite=False)
        rss = yy - z @ z
        logdet = 2 * np.log(np.diag(L)).sum() + np.log(theta[2]**2 * nc + 1).sum()
        return logdet + (n - p) * (1 + np.log(2 * np.pi * rss / (n - p)))

    res = optimize.minimize(deviance, np.array([0.5, 0.5, 0.7]), method="L-BFGS-B",
                            bounds=[(0, None)] * 3, options={"ftol": 1e-9, "gtol": 0.05, "eps": 1e-5})
    theta = res.x
    S, r, yy, scale = system(theta)
    Sinv = linalg.inv(S, check_finite=False)
    w = Sinv @ r
    sigma2 = float((yy - r @ w) / (n - p))
    w_un = w * scale
    tc = theta[2]
    d = 1 / (tc**2 * nc + 1)
    c = tc**2 * d * (cy - B @ w_un)
    a, b, beta = w_un[:qa], w_un[qa:m], w_un[m:]
    se_w = np.sqrt(sigma2 * np.diag(Sinv)) * scale

    # c = const - tc^2 d B w, so c and (a + b + c) are linear in w plus independent noise.
    P = B.multiply((tc**2 * d)[:, None]).toarray() * scale
    se_c = np.sqrt(sigma2 * (tc**2 * d + np.einsum("ij,ij->i", P @ Sinv, P)))
    first = pd.DataFrame({"k": codes["corridor"], "a": codes["origin"], "b": codes["dest"]}) \
        .drop_duplicates("k").sort_values("k")
    T = -P
    T[np.arange(qc), first["a"]] += theta[0]
    T[np.arange(qc), qa + first["b"].to_numpy()] += theta[1]
    se_t = np.sqrt(sigma2 * (tc**2 * d + np.einsum("ij,ij->i", T @ Sinv, T)))
    total = pd.DataFrame({"effect": a[first["a"]] + b[first["b"]] + c, "se": se_t}, index=levels["corridor"])

    fixed = X @ beta
    fitted = fixed + a[codes["origin"]] + b[codes["dest"]] + c[codes["corridor"]]
    eff = {"origin": a, "dest": b, "corridor": c}
    ses = {"origin": se_w[:qa], "dest": se_w[qa:m], "corridor": se_c}
    return MixedFit(
        names=list(names), beta=beta, beta_se=se_w[m:], sigma2=sigma2,
        var={g: float(sigma2 * t**2) for g, t in zip(GROUPS, theta)},
        effects={g: pd.Series(eff[g], levels[g]) for g in GROUPS},
        effect_se={g: pd.Series(ses[g], levels[g]) for g in GROUPS},
        total=total, fixed_var=float(fixed.var()), residuals=y - fitted, fitted=fitted,
        converged=bool(res.success),
    )
