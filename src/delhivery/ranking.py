"""Which hubs and corridors are reliably worse than comparable ones?

Effects are estimated on the training weeks only and are shrunk toward average, so
a hub with few legs needs stronger evidence. A place is flagged when there is at
least a 90% probability that it is 20% or more worse than comparable places. The
flags, and the hours at stake, are then checked on the held-out week, where each
place is compared with the rest of the network in that same week.
"""

from __future__ import annotations

import numpy as np
import pandas as pd
from scipy import stats

from . import mixed
from .drivers import WAIT_OFFSET, design, target

MIN_LEGS, WORSE_BY, MIN_PROB = 10, 0.20, 0.90

LEVELS = {  # outcome -> the place responsible for it
    "wait_before": "origin",
    "wait_after": "dest",
    "drive": "corridor",
}


def place_effects(f: mixed.MixedFit, outcome: str) -> pd.DataFrame:
    level = LEVELS[outcome]
    if level == "corridor":  # origin + destination + corridor: the whole route
        return f.total.copy()
    return pd.DataFrame({"effect": f.effects[level], "se": f.effect_se[level]})


def network_shift(test: pd.DataFrame, f: mixed.MixedFit, outcome: str) -> float:
    """Average log change across the whole network since the training weeks."""
    return float(np.mean(target(test, outcome) - f.predict(design(test)[0], test)))


def rank_places(train: pd.DataFrame, test: pd.DataFrame, f: mixed.MixedFit, outcome: str) -> pd.DataFrame:
    level = LEVELS[outcome]
    t = place_effects(f, outcome)
    t["legs_train"] = train[level].value_counts()
    t["worse_pct"] = np.expm1(t["effect"]) * 100
    t["worse_lo"] = np.expm1(t["effect"] - 1.645 * t["se"]) * 100
    t["worse_hi"] = np.expm1(t["effect"] + 1.645 * t["se"]) * 100
    t["prob_worse_20pct"] = stats.norm.sf((np.log1p(WORSE_BY) - t["effect"]) / t["se"])
    t["flagged"] = (t["prob_worse_20pct"] >= MIN_PROB) & (t["legs_train"] >= MIN_LEGS)

    # Held-out week: what is left after the parts of the prediction not due to this place.
    X, _ = design(test)
    rest = X @ f.beta
    if level != "corridor":
        for g in mixed.GROUPS:
            if g != level:
                rest = rest + test[g].map(f.effects[g]).fillna(0).to_numpy()
    resid = pd.Series(target(test, outcome) - rest, index=test.index)
    resid -= network_shift(test, f, outcome)
    g = resid.groupby(test[level])
    t["legs_test"] = g.size().reindex(t.index).fillna(0).astype(int)
    t["test_worse_pct"] = np.expm1(g.mean()) * 100

    # Minutes saved if the place moved to the typical level for its kind of leg.
    minutes = test[outcome]
    offset = 0.0 if outcome == "drive" else WAIT_OFFSET
    cut = 1 - np.exp(-test[level].map(t["effect"]).fillna(0).clip(lower=0))
    saved = np.minimum(minutes, (minutes + offset) * cut)
    t["test_hours"] = (minutes.groupby(test[level]).sum() / 60).reindex(t.index).fillna(0)
    t["recoverable_hours"] = (saved.groupby(test[level]).sum() / 60).reindex(t.index).fillna(0)

    names = pd.concat([train, test])
    if level == "corridor":
        lab = names.drop_duplicates("corridor").set_index("corridor")
        t.insert(0, "name", (lab["origin_name"].fillna(lab["origin"]) + " to "
                             + lab["dest_name"].fillna(lab["dest"])).reindex(t.index))
    else:
        lab = names.drop_duplicates(level).set_index(level)
        t.insert(0, "name", lab[f"{level}_name"].fillna(pd.Series(lab.index, lab.index)).reindex(t.index))
    t.index.name = level
    return t.sort_values("recoverable_hours", ascending=False)


def summarise(t: pd.DataFrame, outcome: str) -> dict:
    fl, seen = t[t["flagged"]], t[(t["legs_train"] >= MIN_LEGS) & (t["legs_test"] >= 5)]
    fs = fl[fl["legs_test"] >= 5]
    unfl = seen[~seen["flagged"]]
    return {
        "outcome": outcome, "level": LEVELS[outcome],
        "places": len(t), "eligible": int((t["legs_train"] >= MIN_LEGS).sum()), "flagged": len(fl),
        "rank_corr_heldout": float(seen["effect"].corr(seen["test_worse_pct"], method="spearman")),
        "flagged_checked": len(fs),
        "flagged_still_worse_pct": float((fs["test_worse_pct"] > 0).mean() * 100),
        "flagged_still_20pct_worse_pct": float((fs["test_worse_pct"] >= WORSE_BY * 100).mean() * 100),
        "others_20pct_worse_pct": float((unfl["test_worse_pct"] >= WORSE_BY * 100).mean() * 100),
        "test_hours_all": float(t["test_hours"].sum()), "test_hours_flagged": float(fl["test_hours"].sum()),
        "recoverable_hours": float(fl["recoverable_hours"].sum()),
        "recoverable_top10_hours": float(fl["recoverable_hours"].head(10).sum()),
    }
