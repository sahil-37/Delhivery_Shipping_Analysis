"""From forecast packages to couriers, and what a buffer or a floating pool buys.

A region's *normal load* is its packages per courier-day over the previous 28
days. A package counts as covered when the planned couriers could deliver it at
that normal load. Uncovered does not mean undelivered: in practice couriers
stretch, and this measures how often a plan relies on that.
"""

from __future__ import annotations

import numpy as np
import pandas as pd

from .data import BREAKS, Panel

ZONE_SIZE = 8            # at most this many neighbouring regions share one pool of floaters
FLOATER_OUTPUT = 0.85    # a floater delivers 85% of a normal load in an unfamiliar region (assumption)


def normal_load(panel: Panel, origin: int) -> np.ndarray:
    """Packages per courier-day over 28 days, ignoring days before a known break in the data."""
    keep = np.zeros(panel.packages.shape, bool)
    keep[:, origin - 27: origin + 1] = True
    for city, day in BREAKS.items():
        if panel.day(day) <= origin:
            keep[panel.city == city, : panel.day(day)] = False
    return (panel.packages * keep).sum(axis=1) / np.maximum((panel.couriers * keep).sum(axis=1), 1)


def make_zones(panel: Panel, size: int = ZONE_SIZE) -> np.ndarray:
    """Split each city along its longer side, again and again, into zones of up to ``size`` regions."""
    out = np.empty(len(panel.city), dtype=object)
    xy = panel.regions[["lng", "lat"]].to_numpy() * [np.cos(np.radians(30)), 1]

    def split(rows):
        if len(rows) <= size:
            return [rows]
        axis = np.ptp(xy[rows], axis=0).argmax()
        rows, half = rows[np.argsort(xy[rows, axis], kind="stable")], len(rows) // 2
        return split(rows[:half]) + split(rows[half:])

    for c in np.unique(panel.city):
        for i, rows in enumerate(split(np.flatnonzero(panel.city == c)), 1):
            out[rows] = f"{c} {i}"
    return out


def prepare(panel: Panel, bt: pd.DataFrame, column: str) -> pd.DataFrame:
    """Backtest rows with each region's normal load, zone, forecast and actual couriers."""
    regs = panel.regions[["city", "region_id"]].assign(zone=make_zones(panel), row=range(len(panel.city)))
    df = bt[["city", "region_id", "origin", "day", "h", "actual"]].assign(
        forecast=bt[column].clip(lower=0).to_numpy(), last_week=bt["weekly|Same day last week"].to_numpy())
    df = df.merge(regs, on=["city", "region_id"])
    loads = {o: normal_load(panel, panel.day(o)) for o in df["origin"].unique()}
    df["load"] = [loads[o][r] for o, r in zip(df["origin"], df["row"])]
    df["deployed"] = panel.couriers[df["row"], panel.days.get_indexer(df["day"])]
    df["need"] = df["actual"] / df["load"]
    return df


def region_buffer_plan(df: pd.DataFrame, buffer: float, column: str = "forecast") -> pd.DataFrame:
    """Every region carries its own spare couriers. Returns daily courier and package totals."""
    planned = np.ceil(np.maximum(df[column] * (1 + buffer) / df["load"], 1) - 1e-9)
    out = pd.DataFrame({"courier_days": planned, "covered": np.minimum(df["actual"], planned * df["load"]),
                        "packages": df["actual"], "floaters": 0.0})
    return out.groupby(df["day"]).sum()


def pool_plan(df: pd.DataFrame, share: float, output: float = FLOATER_OUTPUT) -> pd.DataFrame:
    """Regions staff to the forecast; each zone adds floaters sent wherever the day runs over."""
    base = np.maximum(np.round(df["forecast"] / df["load"]), 1)
    short = np.maximum(df["actual"] / df["load"] - base, 0)  # in couriers
    g = pd.DataFrame({"zone": df["zone"], "day": df["day"], "base": base, "short": short,
                      "short_pk": short * df["load"], "packages": df["actual"]}).groupby(["zone", "day"]).sum()
    g["floaters"] = np.ceil(g["base"] * share - 1e-9)
    met = np.minimum(1.0, g["floaters"] * output / g["short"].replace(0, np.nan)).fillna(1.0)
    g["covered"] = g["packages"] - g["short_pk"] * (1 - met)
    g["courier_days"] = g["base"] + g["floaters"]
    return g.groupby("day")[["courier_days", "covered", "packages", "floaters"]].sum()


def coverage(plan: pd.DataFrame) -> float:
    return float(plan["covered"].sum() / plan["packages"].sum() * 100)


PLANS = ("Repeat last week + region buffers", "Forecast + region buffers", "Forecast + floating pool")
BUFFERS, SHARES = np.arange(-0.3, 1.01, 0.02), np.arange(0, 0.61, 0.01)


def sweep(df: pd.DataFrame) -> dict[str, tuple[np.ndarray, np.ndarray, np.ndarray]]:
    """For each plan: buffer sizes, and [buffer, day] courier-days and covered packages."""
    runs = {PLANS[0]: (BUFFERS, [region_buffer_plan(df, b, "last_week") for b in BUFFERS]),
            PLANS[1]: (BUFFERS, [region_buffer_plan(df, b) for b in BUFFERS]),
            PLANS[2]: (SHARES, [pool_plan(df, s) for s in SHARES])}
    return {k: (b, np.array([p["courier_days"] for p in ps]), np.array([p["covered"] for p in ps]))
            for k, (b, ps) in runs.items()}


def frontier(df: pd.DataFrame) -> pd.DataFrame:
    """Courier-days needed against share of packages covered, for each way of planning."""
    out = pd.concat([pd.DataFrame({"plan": k, "buffer": b, "courier_days": c.sum(axis=1),
                                   "covered_pct": v.sum(axis=1) / df["actual"].sum() * 100})
                     for k, (b, c, v) in sweep(df).items()], ignore_index=True)
    out["extra_pct"] = (out["courier_days"] / df["need"].sum() - 1) * 100
    return out


def days_at(courier_days: np.ndarray, covered_pct: np.ndarray, target: float) -> float:
    """Courier-days needed to reach a coverage level (interpolated along the buffer sizes)."""
    cov = np.maximum.accumulate(covered_pct)
    return float(np.interp(target, cov, courier_days)) if cov[-1] >= target else float("nan")


def savings(df: pd.DataFrame, target: float = 97, reps: int = 1000, seed: int = 0) -> dict:
    """Fewer courier-days than repeating last week, at equal coverage. Intervals resample whole days."""
    runs = sweep(df)
    packages = df.groupby("day")["actual"].sum().to_numpy()

    def once(w):
        need = [days_at(c @ w, v @ w / (packages @ w) * 100, target) for _, c, v in runs.values()]
        return [(1 - n / need[0]) * 100 for n in need[1:]]

    n = len(packages)
    rng = np.random.default_rng(seed)
    draws = [once(np.bincount(rng.integers(n, size=n), minlength=n)) for _ in range(reps)]
    lo, hi = np.percentile(draws, [2.5, 97.5], axis=0)
    return {p: {"saving_pct": v, "lo": a, "hi": b}
            for p, v, a, b in zip(PLANS[1:], once(np.ones(n)), lo.tolist(), hi.tolist())}


def calibrate(df: pd.DataFrame, plan, covered: float, grid) -> float:
    """Smallest buffer that reached the coverage target on past weeks."""
    for b in grid:
        if coverage(plan(df, b)) >= covered:
            return float(b)
    return float(grid[-1])


def region_pressure(panel: Panel, days: int = 28) -> pd.DataFrame:
    """Which regions are stretched or have slack, compared with others in the same city?"""
    s = slice(len(panel.days) - days, len(panel.days))
    ok = (panel.packages[:, s] > 0).sum(axis=1) >= 24
    couriers = panel.couriers[:, s]
    t = panel.regions.assign(
        zone=make_zones(panel), packages_per_day=panel.packages[:, s].mean(axis=1), couriers_per_day=couriers.mean(axis=1),
        load=panel.packages[:, s].sum(axis=1) / np.maximum(couriers.sum(axis=1), 1),
        hours=np.nansum(panel.hours[:, s] * couriers, axis=1) / np.maximum(couriers.sum(axis=1), 1))
    t = t[ok & (t["packages_per_day"] >= 20)].copy()
    g = t.groupby("city")
    hi = (t["load"] >= g["load"].transform(lambda x: x.quantile(0.67))) & \
         (t["hours"] >= g["hours"].transform(lambda x: x.quantile(0.67)))
    lo = (t["load"] <= g["load"].transform(lambda x: x.quantile(0.33))) & \
         (t["hours"] <= g["hours"].transform(lambda x: x.quantile(0.33)))
    t["status"] = np.select([hi, lo], ["Stretched", "Slack"], "Typical")
    return t.reset_index(drop=True)
