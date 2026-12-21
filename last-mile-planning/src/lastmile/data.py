"""Load the summary tables and shape them for planning."""

from __future__ import annotations

from dataclasses import dataclass
from pathlib import Path

import numpy as np
import pandas as pd

ROOT = Path(__file__).resolve().parents[2]
DATA = ROOT / "data"
CITIES = ["Shanghai", "Hangzhou", "Chongqing", "Yantai"]  # Jilin fades out in October 2022
BREAKS = {"Chongqing": pd.Timestamp("2022-10-13")}  # recorded packages per courier jump 60% overnight
FIRST_DAY, LAST_DAY = pd.Timestamp("2022-05-01"), pd.Timestamp("2022-10-31")


@dataclass
class Panel:
    """Region x day matrices, all with the same rows and columns."""
    regions: pd.DataFrame       # city, region_id, lng, lat; one row per matrix row
    days: pd.DatetimeIndex
    packages: np.ndarray
    couriers: np.ndarray
    hours: np.ndarray           # average hours per courier, NaN when nobody worked

    @property
    def city(self) -> np.ndarray:
        return self.regions["city"].to_numpy()

    def day(self, date) -> int:
        return int(self.days.get_loc(pd.Timestamp(date)))


def load_region_day() -> pd.DataFrame:
    return pd.read_csv(DATA / "region_day.csv", parse_dates=["day"])


def load_panel(cities=CITIES) -> Panel:
    rd = load_region_day()
    reg = pd.read_csv(DATA / "regions.csv")
    reg = reg[reg["city"].isin(cities)].sort_values(["city", "region_id"]).reset_index(drop=True)
    days = pd.date_range(FIRST_DAY, LAST_DAY)
    idx = pd.MultiIndex.from_frame(reg[["city", "region_id"]])

    def grid(col, fill):
        g = rd.pivot(index=["city", "region_id"], columns="day", values=col)
        return g.reindex(index=idx, columns=days).fillna(fill).to_numpy(float)

    return Panel(reg[["city", "region_id", "lng", "lat"]], days, grid("packages", 0),
                 grid("couriers", 0), grid("courier_hours", np.nan))


def eligible(panel: Panel, origin: int) -> np.ndarray:
    """Regions with enough recent history to plan: open 24 of the last 28 days, 20+ packages a day."""
    w = panel.packages[:, origin - 27: origin + 1]
    return ((w > 0).sum(axis=1) >= 24) & (w.mean(axis=1) >= 20)
