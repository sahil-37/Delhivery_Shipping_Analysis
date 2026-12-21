"""How fast the courier roster turns over, and how many joiners a plan needs."""

from __future__ import annotations

import numpy as np
import pandas as pd

from .data import CITIES, DATA


def retention(last_weeks: int = 12) -> pd.DataFrame:
    """Share of regular couriers (3+ days a week) still working N weeks later, over recent weeks."""
    r = pd.read_csv(DATA / "courier_retention.csv")
    r = r[r["city"].isin(CITIES) & (r["week"] + r["weeks_later"] > 26 - last_weeks)]
    g = r.groupby(["city", "weeks_later"])[["regulars", "still_working"]].sum()
    out = (g["still_working"] / g["regulars"]).unstack()
    out.columns = [f"after_{c}w" for c in out.columns]
    return out.reindex(CITIES)


def roster(last_weeks: int = 4) -> pd.DataFrame:
    """Current roster by city: regulars, and the days a week each one works."""
    w = pd.read_csv(DATA / "courier_week.csv")
    w = w[w["city"].isin(CITIES) & (w["week"] > 26 - last_weeks)]
    g = w.groupby("city").sum(numeric_only=True)
    latest = w[w["week"] == 26].set_index("city")
    return pd.DataFrame({
        "regulars_now": latest["regulars"],
        "days_per_week": g["regular_days"] / g["regulars"],
        "share_of_days_by_regulars": g["regular_days"] / g["courier_days"],
    }).reindex(CITIES)


def joiners_needed(roster_needed, regulars_now, keep_4w):
    """Couriers to add over four weeks to end at the needed roster after normal attrition."""
    return np.maximum(np.ceil(roster_needed - regulars_now * keep_4w - 1e-9), 0)
