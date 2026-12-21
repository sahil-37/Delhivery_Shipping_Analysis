"""The mixed-model solver against statsmodels, brute-force algebra and known truth."""

import numpy as np
import pandas as pd
import pytest

from delhivery import mixed


def simulate(n=1500, qa=25, qb=25, sd=(0.5, 0.3, 0.25, 0.4), seed=0):
    rng = np.random.default_rng(seed)
    o, d = rng.integers(qa, size=n), rng.integers(qb, size=n)
    keys = pd.DataFrame({"origin": [f"o{i:03}" for i in o], "dest": [f"d{i:03}" for i in d]})
    keys["corridor"] = keys.origin + ">" + keys.dest
    k, lv = pd.factorize(keys.corridor)
    X = np.c_[np.ones(n), rng.normal(size=n)]
    a, b, c = rng.normal(0, sd[0], qa), rng.normal(0, sd[1], qb), rng.normal(0, sd[2], len(lv))
    y = X @ [1.0, 0.5] + a[o] + b[d] + c[k] + rng.normal(0, sd[3], n)
    return y, X, keys, a


def test_matches_brute_force_gls():
    """At the fitted variances, effects and standard errors equal the textbook formulas."""
    y, X, keys, _ = simulate(n=300, qa=8, qb=8)
    f = mixed.fit(y, X, ["1", "x"], keys)
    Z = {g: pd.get_dummies(keys[g]).astype(float) for g in mixed.GROUPS}
    V = f.sigma2 * np.eye(len(y)) + sum(f.var[g] * Z[g].values @ Z[g].values.T for g in mixed.GROUPS)
    Vi = np.linalg.inv(V)
    cov = np.linalg.inv(X.T @ Vi @ X)
    beta = cov @ X.T @ Vi @ y
    np.testing.assert_allclose(f.beta, beta, rtol=1e-6)
    np.testing.assert_allclose(f.beta_se, np.sqrt(np.diag(cov)), rtol=1e-6)
    P = Vi - Vi @ X @ cov @ X.T @ Vi
    G = {g: f.var[g] * Z[g].values.T for g in mixed.GROUPS}
    for g in mixed.GROUPS:
        np.testing.assert_allclose(f.effects[g][Z[g].columns], G[g] @ P @ y, atol=1e-7)
        pev = f.var[g] - np.einsum("ij,jk,ik->i", G[g], P, G[g])
        np.testing.assert_allclose(f.effect_se[g][Z[g].columns], np.sqrt(pev), rtol=1e-6)
    names = Z["corridor"].columns
    od = names.to_series().str.split(">", expand=True)
    T = (G["corridor"] + G["origin"][Z["origin"].columns.get_indexer(od[0])]
         + G["dest"][Z["dest"].columns.get_indexer(od[1])])
    pev = sum(f.var.values()) - np.einsum("ij,jk,ik->i", T, P, T)
    np.testing.assert_allclose(f.total.loc[names, "effect"], T @ P @ y, atol=1e-7)
    np.testing.assert_allclose(f.total.loc[names, "se"], np.sqrt(pev), rtol=1e-6)


def test_matches_statsmodels_reml():
    sm = pytest.importorskip("statsmodels.formula.api")
    y, X, keys, _ = simulate(n=400, qa=8, qb=8, seed=3)
    f = mixed.fit(y, X, ["1", "x"], keys)
    df = keys.assign(y=y, x=X[:, 1], one=1)
    ref = sm.mixedlm("y ~ x", df, groups="one", re_formula="0",
                     vc_formula={g: f"0 + C({g})" for g in mixed.GROUPS}).fit(reml=True)
    np.testing.assert_allclose(f.beta, ref.fe_params, atol=2e-3)
    np.testing.assert_allclose(f.sigma2, ref.scale, rtol=0.02)
    np.testing.assert_allclose([f.var[g] for g in sorted(mixed.GROUPS)], ref.vcomp, rtol=0.05, atol=2e-3)


def test_recovers_known_variances_and_hub_order():
    y, X, keys, a = simulate(n=8000, qa=80, qb=80, seed=1)
    f = mixed.fit(y, X, ["1", "x"], keys)
    assert f.converged
    assert f.var["origin"] ** 0.5 == pytest.approx(0.5, abs=0.09)
    assert f.var["dest"] ** 0.5 == pytest.approx(0.3, abs=0.06)
    assert f.var["corridor"] ** 0.5 == pytest.approx(0.25, abs=0.03)
    assert f.sigma2 ** 0.5 == pytest.approx(0.4, abs=0.02)
    assert np.corrcoef(f.effects["origin"].to_numpy(), a)[0, 1] > 0.97


def test_small_hubs_are_shrunk_and_unseen_hubs_get_zero():
    y, X, keys, _ = simulate(seed=2)
    keys.loc[0, "origin"], keys.loc[0, "corridor"] = "rare", "rare>x"
    y[0] = X[0] @ [1.0, 0.5] + 1.5  # one leg, 1.5 above expected
    f = mixed.fit(y, X, ["1", "x"], keys)
    assert 0 < f.effects["origin"]["rare"] < 0.8 * 1.5
    new = pd.DataFrame({"origin": ["?"], "dest": ["?"], "corridor": ["?>?"]})
    assert f.predict(X[:1], new)[0] == pytest.approx(float(X[0] @ f.beta))
