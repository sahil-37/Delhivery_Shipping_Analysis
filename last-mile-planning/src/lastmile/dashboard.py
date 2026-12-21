"""Write the daily operations dashboard: one HTML file with its data inside, no server needed."""

from __future__ import annotations

import json
from pathlib import Path

import numpy as np
import pandas as pd

from .data import CITIES, Panel, load_region_day


def build(path: Path, panel: Panel, city_day: pd.DataFrame, plan: pd.DataFrame, pressure: pd.DataFrame,
          planned: dict, summary: dict, latest: pd.DataFrame):
    days = np.sort(city_day["day"].unique())
    rd = load_region_day()
    ops = rd[rd["day"].isin(days)].groupby(["city", "day"])[["packages", "couriers", "within_4h"]].sum()
    series = {}
    for c in CITIES:
        g = city_day[city_day["city"] == c].set_index("day").reindex(days)
        o = ops.loc[c].reindex(days)
        r = lambda s: [None if pd.isna(v) else round(float(v)) for v in s]  # noqa: E731
        series[c] = {"actual": r(g["actual"]), "weekly": r(g["weekly_plan"]), "daily": r(g["daily_update"]),
                     "lo": r(g["lo"]), "hi": r(g["hi"]), "all": r(o["packages"]), "couriers": r(o["couriers"]),
                     "in4h": r(o["within_4h"])}
    t = pressure.merge(latest, on=["city", "region_id"], how="left")
    regions = [{"city": x.city, "region": int(x.region_id), "zone": x.zone, "status": x.status,
                "load": round(x.load, 1), "hours": round(x.hours, 1), "couriers": round(x.couriers_per_day, 1),
                "actual": None if pd.isna(x.actual) else round(x.actual),
                "forecast": None if pd.isna(x.forecast) else round(x.forecast)} for x in t.itertuples()]
    nd = plan.attrs["days"]
    data = {
        "days": [str(pd.Timestamp(d).date()) for d in days], "cities": CITIES, "series": series, "regions": regions,
        "next": {"days": [str(d.date()) for d in nd],
                 "packages": {c: plan.loc[plan["city"] == c, [f"d{i}" for i in range(7)]].sum().round().tolist() for c in CITIES},
                 "couriers": {c: [int(v) for v in planned["couriers"][i]] for i, c in enumerate(planned["cities"])}},
        "roster": summary["next_week"]["roster"],
    }
    html = (path.parent / "template.html").read_text()
    path.write_text(html.replace("__DATA__", json.dumps(data, separators=(",", ":")).replace("<", "\\u003c")))
