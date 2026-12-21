"""How large is the gap between actual times and the routing estimate?

Every comparison is paired (same leg or trip). Intervals come from a bootstrap
that resamples whole route schedules, because legs of one trip, and trips on one
daily schedule, are not independent.
"""

from __future__ import annotations

import numpy as np
import pandas as pd
from scipy import stats


def cluster_weights(clusters, reps: int, seed: int = 0):
    """Yield row weights: how often each row's cluster was drawn."""
    codes, levels = pd.factorize(clusters)
    rng = np.random.default_rng(seed)
    k = len(levels)
    for _ in range(reps):
        yield np.bincount(rng.integers(k, size=k), minlength=k)[codes]


def weighted_median(sorted_x, sorted_w) -> float:
    cw = np.cumsum(sorted_w)
    return float(sorted_x[np.searchsorted(cw, cw[-1] / 2)])


def median_ci(x, clusters, reps=1000, seed=0) -> tuple[float, float, float]:
    x = np.asarray(x, float)
    order = np.argsort(x)
    xs = x[order]
    draws = [weighted_median(xs, w[order]) for w in cluster_weights(clusters, reps, seed)]
    return float(np.median(x)), *np.percentile(draws, [2.5, 97.5]).tolist()


def ratio_ci(num, den, clusters, reps=1000, seed=0) -> tuple[float, float, float]:
    num, den = np.asarray(num, float), np.asarray(den, float)
    draws = [(w @ num) / (w @ den) for w in cluster_weights(clusters, reps, seed)]
    return float(num.sum() / den.sum()), *np.percentile(draws, [2.5, 97.5]).tolist()


def rank_biserial(diff) -> float:
    """Matched-pairs rank-biserial correlation: +1 means every pair runs over."""
    d = np.asarray(diff, float)
    d = d[d != 0]
    r = stats.rankdata(np.abs(d))
    return float((r[d > 0].sum() - r[d < 0].sum()) / r.sum())


def summarise(df: pd.DataFrame, label: str, reps=1000) -> dict:
    """Paired comparison of drive time with the estimate for one set of trips or legs."""
    med, lo, hi = median_ci(df["ratio"], df["schedule"], reps)
    tot, tlo, thi = ratio_ci(df["drive"], df["estimate"], df["schedule"], reps)
    diff = df["drive"] - df["estimate"]
    mdiff, dlo, dhi = median_ci(diff, df["schedule"], reps)
    return {
        "group": label, "n": len(df), "median_ratio": med, "ratio_lo": lo, "ratio_hi": hi,
        "total_ratio": tot, "total_lo": tlo, "total_hi": thi,
        "median_extra_min": mdiff, "extra_lo": dlo, "extra_hi": dhi,
        "share_over_pct": float((diff > 0).mean() * 100), "rank_biserial": rank_biserial(diff),
        "wilcoxon_p": float(stats.wilcoxon(df["drive"], df["estimate"]).pvalue),
    }


def gap_table(trips: pd.DataFrame, reps=1000) -> pd.DataFrame:
    rows = [summarise(trips, "All trips", reps)]
    rows += [summarise(g, k, reps) for k, g in trips.groupby("route_type")]
    return pd.DataFrame(rows)


def time_budget(trips: pd.DataFrame) -> pd.DataFrame:
    """Where all trip hours went. Parts add up to total elapsed time."""
    parts = {
        "Routing estimate": trips["estimate"].sum(),
        "Driving over the estimate": (trips["drive"] - trips["estimate"]).sum(),
        "Waiting before the first leg": trips["queue"].sum(),
        "Waiting before departure": trips["wait_before"].sum(),
        "Waiting after arrival": trips["wait_after"].sum(),
        "Between legs": trips["gaps"].sum(),
    }
    out = pd.DataFrame({"part": parts.keys(), "hours": np.array(list(parts.values())) / 60})
    out["share_pct"] = out["hours"] / (trips["elapsed"].sum() / 60) * 100
    return out
