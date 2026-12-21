"""Daily package forecasts by region, one to seven days ahead.

``origin`` is the last day already observed; ``h`` is days ahead. Nothing after
the origin is ever used. Every method is scored on the same region-days.
"""

from __future__ import annotations

import numpy as np
import pandas as pd
from sklearn.ensemble import HistGradientBoostingRegressor

from .data import CITIES, Panel, eligible

HORIZON = 7
FIRST_TRAIN_ORIGIN = 45  # mid-June: Shanghai's lockdown ended on 1 June and distorts earlier history
ALPHAS = (0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9)

LAST_WEEK, AVG7, SMOOTH, BOOST, BLEND = (
    "Same day last week", "Average of last 7 days", "Smoothed level x weekday", "Gradient boosting", "Blend")
METHODS = [LAST_WEEK, AVG7, SMOOTH, BOOST, BLEND]


def weekday_factors(panel: Panel, origin: int, weeks: int = 8) -> np.ndarray:
    """City weekday pattern from recent weeks, as [region, weekday] multipliers averaging 1."""
    lo = max(0, origin - 7 * weeks + 1)
    dow = panel.days[lo: origin + 1].day_of_week
    out = np.ones((len(panel.city), 7))
    for c in np.unique(panel.city):
        rows = panel.city == c
        s = pd.Series(panel.packages[rows, lo: origin + 1].sum(axis=0))
        ratio = s / s.rolling(7, center=True, min_periods=7).mean()
        f = ratio.groupby(dow).median().reindex(range(7)).fillna(1.0)
        out[rows] = (f / f.mean()).to_numpy()
    return out


def smooth_level(panel: Panel, origin: int, factors: np.ndarray, alpha: float, window: int = 42) -> np.ndarray:
    lo = max(0, origin - window + 1)
    dow = panel.days[lo: origin + 1].day_of_week
    y = panel.packages[:, lo: origin + 1] / factors[:, dow]
    w = (1 - alpha) ** np.arange(y.shape[1])[::-1]
    return y @ w / w.sum()


def features(panel: Panel, origin: int, h: int, factors: np.ndarray) -> tuple[np.ndarray, np.ndarray]:
    """Model inputs known at the origin, and the 7-day average they are scaled by."""
    y = panel.packages
    past = lambda k: y[:, origin - k + 1: origin + 1].mean(axis=1)  # noqa: E731
    base = past(7)
    r = lambda v: np.log((v + 1) / (base + 1))  # noqa: E731
    dow = panel.days[origin].day_of_week + h
    codes = pd.Series(panel.city).map({c: i for i, c in enumerate(CITIES)}).to_numpy()
    city_tot = pd.DataFrame(y[:, origin - 27: origin + 1]).groupby(panel.city).transform("sum").to_numpy()
    c7 = city_tot[:, -7:].mean(axis=1)
    X = np.column_stack([
        np.log(base + 1), r(y[:, origin]), r(y[:, origin + h - 7]), r(past(3)), r(past(14)), r(past(28)),
        np.log(factors[:, dow % 7]), np.log(factors[:, panel.days[origin].day_of_week]),
        np.log(city_tot[:, -1] / c7), np.log(city_tot[:, -3:].mean(axis=1) / c7),
        np.log(c7 / city_tot.mean(axis=1)),
        np.full(len(base), dow % 7), np.full(len(base), h), codes])
    return X, base


def fit_boost(panel: Panel, last: int, seed: int = 0) -> HistGradientBoostingRegressor:
    """Train on every past forecast whose outcome was already known on day ``last``."""
    X, y, w = [], [], []
    for o in range(FIRST_TRAIN_ORIGIN, last):
        ok, fac = eligible(panel, o), weekday_factors(panel, o)
        for h in range(1, min(HORIZON, last - o) + 1):
            f, base = features(panel, o, h, fac)
            X.append(f[ok])
            y.append(np.log((panel.packages[ok, o + h] + 1) / (base[ok] + 1)))
            w.append(base[ok])
    m = HistGradientBoostingRegressor(loss="absolute_error", learning_rate=0.05, max_iter=200,
                                      max_leaf_nodes=15, min_samples_leaf=60, l2_regularization=1.0,
                                      random_state=seed)
    return m.fit(np.vstack(X), np.concatenate(y), sample_weight=np.concatenate(w))


def predict(panel: Panel, origin: int, h: int, model, alpha: float) -> dict[str, np.ndarray]:
    fac = weekday_factors(panel, origin)
    X, base = features(panel, origin, h, fac)
    smooth = smooth_level(panel, origin, fac, alpha) * fac[:, (panel.days[origin].day_of_week + h) % 7]
    boost = np.exp(model.predict(X)) * (base + 1) - 1
    return {LAST_WEEK: panel.packages[:, origin + h - 7], AVG7: base, SMOOTH: smooth,
            BOOST: boost, BLEND: (smooth + boost) / 2}


def choose_alpha(panel: Panel, origins) -> float:
    """Smoothing weight with the lowest error on the given (validation) weeks."""
    def err(a):
        tot = 0.0
        for o in origins:
            ok, fac = eligible(panel, o), weekday_factors(panel, o)
            lev = smooth_level(panel, o, fac, a)
            for h in range(1, HORIZON + 1):
                p = lev * fac[:, (panel.days[o].day_of_week + h) % 7]
                tot += np.abs(p - panel.packages[:, o + h])[ok].sum()
        return tot
    return min(ALPHAS, key=err)


def backtest_week(panel: Panel, origin: int, alpha: float) -> pd.DataFrame:
    """Weekly plan (made on ``origin``) and next-day update (made the evening before) for 7 days."""
    model, ok = fit_boost(panel, origin), eligible(panel, origin)
    rows = []
    for h in range(1, HORIZON + 1):
        d = origin + h
        weekly, daily = predict(panel, origin, h, model, alpha), predict(panel, d - 1, 1, model, alpha)
        base = panel.regions.loc[ok, ["city", "region_id"]].assign(
            origin=panel.days[origin], day=panel.days[d], h=h, actual=panel.packages[ok, d])
        for m in METHODS:
            base[f"weekly|{m}"], base[f"daily|{m}"] = weekly[m][ok], daily[m][ok]
        rows.append(base)
    return pd.concat(rows, ignore_index=True)


def wape(actual, pred) -> float:
    """Total absolute error as a share of total volume."""
    return float(np.abs(np.asarray(pred) - np.asarray(actual)).sum() / np.asarray(actual).sum())


def score(bt: pd.DataFrame) -> pd.DataFrame:
    """Error by method, timing (weekly plan or next-day update) and level of detail."""
    levels = {"region, daily": ["city", "region_id", "day"], "city, daily": ["city", "day"],
              "city, weekly": ["city", "origin"]}
    rows = []
    for timing in ("weekly", "daily"):
        for m in METHODS:
            col = f"{timing}|{m}"
            row = {"timing": timing, "method": m}
            for name, keys in levels.items():
                g = bt.groupby(keys)[["actual", col]].sum()
                row[name] = wape(g["actual"], g[col]) * 100
            row["bias"] = (bt[col].sum() / bt["actual"].sum() - 1) * 100
            rows.append(row)
    return pd.DataFrame(rows)
