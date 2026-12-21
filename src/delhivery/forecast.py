"""Does a corrected estimate beat the routing engine on a week it has not seen?"""

from __future__ import annotations

import numpy as np
import pandas as pd
from sklearn.compose import make_column_transformer
from sklearn.ensemble import HistGradientBoostingRegressor
from sklearn.model_selection import KFold
from sklearn.pipeline import make_pipeline
from sklearn.preprocessing import TargetEncoder

from . import mixed
from .drivers import design, target
from .gap import cluster_weights

RAW, SCALED, RULES, HUBS, BOOST = (
    "Routing estimate as is", "Estimate x one multiplier", "Leg features only",
    "Leg features + hub and corridor effects", "Gradient boosting, same inputs")


def _boost(train, test, y):
    keys = list(mixed.GROUPS)
    frame = lambda d: pd.concat([  # noqa: E731
        pd.DataFrame(design(d)[0], index=d.index).add_prefix("x"), d[keys]], axis=1)
    enc = make_column_transformer((TargetEncoder(cv=KFold(5, shuffle=True, random_state=0)), keys), remainder="passthrough")
    model = make_pipeline(enc, HistGradientBoostingRegressor(
        loss="absolute_error", learning_rate=0.05, max_iter=400, early_stopping=True, random_state=0))
    return model.fit(frame(train), y).predict(frame(test))


def predictions(train: pd.DataFrame, test: pd.DataFrame, outcome: str, f: mixed.MixedFit) -> pd.DataFrame:
    """Predicted minutes for each test leg. ``f`` must be fitted on ``train`` only."""
    y = target(train, outcome)
    X, _ = design(train)
    Xt, _ = design(test)
    log_ratio = {
        SCALED: np.full(len(test), np.median(y)),
        RULES: Xt @ np.linalg.lstsq(X, y, rcond=None)[0],
        HUBS: f.predict(Xt, test),
        BOOST: _boost(train, test, y),
    }
    out = {k: test["estimate"].to_numpy() * np.exp(v) for k, v in log_ratio.items()}
    base = {RAW: test["estimate"].to_numpy()} if outcome == "drive" else {}
    return pd.DataFrame({**base, **out}, index=test.index)


def score(test: pd.DataFrame, pred: pd.DataFrame, outcome: str, reps=1000) -> pd.DataFrame:
    actual = test[outcome].to_numpy(float)
    err = pred.sub(actual, axis=0)
    ape = err.abs().div(actual, axis=0)
    ref = err[SCALED].abs().to_numpy()
    ws = np.array(list(cluster_weights(test["schedule"], reps)), dtype=float)
    rows = []
    for m in pred:
        e = err[m].abs().to_numpy()
        ratio = 1 - (ws @ e) / (ws @ ref)
        lo, hi = np.percentile(ratio, [2.5, 97.5])
        rows.append({"outcome": outcome, "model": m, "mae_min": e.mean(),
                     "median_ape_pct": ape[m].median() * 100, "within_20pct": (ape[m] <= 0.2).mean() * 100,
                     "bias_min": err[m].mean(), "mae_cut_vs_multiplier_pct": (1 - e.mean() / ref.mean()) * 100,
                     "cut_lo": lo * 100, "cut_hi": hi * 100})
    return pd.DataFrame(rows)
