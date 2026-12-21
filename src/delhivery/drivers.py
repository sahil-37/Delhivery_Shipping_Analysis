"""What drives driving time and waiting? One mixed model per part of a leg."""

from __future__ import annotations

import numpy as np
import pandas as pd
from joblib import Parallel, delayed

from . import mixed

WAIT_OFFSET = 5.0  # minutes added before taking logs, because some waits are zero
CENTER = np.log(40.0)  # distance terms are centred on a typical 40-minute leg

OUTCOMES = {
    "drive": "Driving time",
    "wait_before": "Wait before departure",
    "wait_after": "Wait after arrival",
}


def target(legs: pd.DataFrame, outcome: str, offset: float = WAIT_OFFSET) -> np.ndarray:
    if outcome == "drive":
        return np.log(legs["drive"] / legs["estimate"]).to_numpy()
    if outcome == "elapsed":
        return np.log(legs["elapsed"] / legs["estimate"]).to_numpy()
    return np.log(legs[outcome] + offset).to_numpy()


def design(legs: pd.DataFrame) -> tuple[np.ndarray, list[str]]:
    """Fixed effects. Everything here is known when the leg starts."""
    size = np.log(legs["estimate"]) - CENTER
    cols = {
        "Intercept": np.ones(len(legs)),
        "Leg length (log)": size,
        "Leg length (log), squared": size**2,
        "Full truckload (vs carting)": legs["route_type"] == "FTL",
        "Full truckload x leg length": (legs["route_type"] == "FTL") * size,
        "First leg of trip": legs["first_leg"],
        "Last leg of trip": legs["last_leg"],
        "Crosses a state line": legs["cross_state"],
        "Weekend": legs["weekend"],
    }
    for b in ["04-08", "08-12", "12-16", "16-20", "20-24"]:
        cols[f"Starts {b} (vs 00-04)"] = legs["hour_band"] == b
    for z in ["North", "West", "East", "Central", "Northeast", "Unknown"]:
        cols[f"Origin zone {z} (vs South)"] = legs["origin_zone"] == z
    for side in ("origin", "dest"):
        for t in ["DC", "I", "H", "HB", "PC", "Other"]:
            cols[f"{side.capitalize()} type {t} (vs D)"] = legs[f"{side}_type"] == t
    return np.column_stack([np.asarray(v, float) for v in cols.values()]), list(cols)


def fit_outcome(legs: pd.DataFrame, outcome: str, offset: float = WAIT_OFFSET) -> mixed.MixedFit:
    X, names = design(legs)
    return mixed.fit(target(legs, outcome, offset), X, names, legs[list(mixed.GROUPS)])


def ols_clustered(y, X, clusters) -> tuple[np.ndarray, np.ndarray]:
    """OLS with schedule-clustered standard errors: a check that leans on fewer assumptions."""
    XtXi = np.linalg.pinv(X.T @ X)
    beta = XtXi @ X.T @ y
    codes, lv = pd.factorize(clusters)
    score = np.zeros((len(lv), X.shape[1]))
    np.add.at(score, codes, X * (y - X @ beta)[:, None])
    g, (n, p) = len(lv), X.shape
    V = XtXi @ (score.T @ score) @ XtXi * g / (g - 1) * (n - 1) / (n - p)
    return beta, np.sqrt(np.diag(V))


def residual_checks(f: mixed.MixedFit) -> dict:
    r = pd.Series(f.residuals)
    z = (r - r.mean()) / r.std()
    spread = r.groupby(pd.qcut(f.fitted, 10, labels=False, duplicates="drop")).std()
    return {"skew": float(z.skew()), "excess_kurtosis": float(z.kurt()),
            "beyond_3sd_pct": float((z.abs() > 3).mean() * 100),
            "spread_lowest_decile": float(spread.iloc[0]), "spread_highest_decile": float(spread.iloc[-1])}


def sensitivity(legs: pd.DataFrame, fits: dict[str, mixed.MixedFit]) -> pd.DataFrame:
    """Do the hub and corridor rankings survive different modelling choices?"""
    lo, hi = legs["ratio"].quantile([0.01, 0.99])
    trimmed = legs[legs["ratio"].between(lo, hi)]
    runs = [("drive", "Drop fastest and slowest 1% of legs", trimmed, WAIT_OFFSET, "total")]
    for o, g in [("wait_before", "origin"), ("wait_after", "dest")]:
        runs += [(o, f"Add {k} min before the log instead of 5", legs, float(k), g) for k in (1, 15)]
    alts = Parallel(n_jobs=4)(delayed(fit_outcome)(d, o, off) for o, _, d, off, _ in runs)
    rows = []
    for (outcome, label, _, _, group), alt in zip(runs, alts):
        pick = lambda f: f.total["effect"] if group == "total" else f.effects[group]  # noqa: E731
        a, b = pick(fits[outcome]).align(pick(alt), join="inner")
        rows.append({"outcome": outcome, "change": label, "level": "corridor" if group == "total" else group,
                     "rank_correlation": a.corr(b, method="spearman"),
                     "location_share_pct": 100 * sum(alt.variance_shares()[k] for k in mixed.GROUPS)})
    return pd.DataFrame(rows)
