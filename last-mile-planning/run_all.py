"""Run the whole analysis from the committed summary tables. Offline, under a minute.

    python run_all.py
"""

from __future__ import annotations

import json
import sys
from pathlib import Path

import numpy as np
import pandas as pd
from joblib import Parallel, delayed

ROOT = Path(__file__).resolve().parent
sys.path.insert(0, str(ROOT / "src"))

from lastmile import dashboard, data, figures, planner, staffing, supply  # noqa: E402
from lastmile import forecast as fc  # noqa: E402

RESULTS, FIGURES = ROOT / "results", ROOT / "figures"
WEEKS, VALIDATION = 12, 6
COVERAGE = 97
CLEAN = [c for c in data.CITIES if c not in data.BREAKS]  # cities with no break in the data


def bands(bt: pd.DataFrame, column: str) -> pd.DataFrame:
    """80% range for each city-day, from the spread of forecast errors in earlier weeks only."""
    g = bt.groupby(["city", "origin", "day", "h"])[["actual", column]].sum().reset_index()
    g["log_ratio"] = np.log(g["actual"] / g[column])
    for o in g["origin"].unique():
        past = g[g["origin"] < o]
        if past["origin"].nunique() >= 4:
            now = g["origin"] == o
            g.loc[now, "lo"] = g[column] * np.exp(past["log_ratio"].quantile(0.1))
            g.loc[now, "hi"] = g[column] * np.exp(past["log_ratio"].quantile(0.9))
    return g


def main():
    RESULTS.mkdir(exist_ok=True)
    FIGURES.mkdir(exist_ok=True)
    save = lambda df, name, **k: df.to_csv(RESULTS / name, index=False, float_format="%.5g", **k)  # noqa: E731
    panel = data.load_panel()
    last = len(panel.days) - 1
    origins = [last - 7 * k for k in range(WEEKS, 0, -1)]
    cut = panel.days[origins[VALIDATION - 1]]

    # 1. Forecast: choose settings on six weeks, report on the next six
    alpha = fc.choose_alpha(panel, origins[:VALIDATION])
    bt = pd.concat(Parallel(n_jobs=4)(delayed(fc.backtest_week)(panel, o, alpha) for o in origins), ignore_index=True)
    val, test = bt[bt["origin"] <= cut], bt[bt["origin"] > cut]
    vs = fc.score(val)
    pick = vs.groupby("method")["region, daily"].mean().idxmin()
    scores = pd.concat([vs.assign(weeks="validation", cities="all"), fc.score(test).assign(weeks="test", cities="all"),
                        fc.score(test[test["city"].isin(CLEAN)]).assign(weeks="test", cities="without Chongqing")])
    save(scores, "forecast_scores.csv")
    W, U = f"weekly|{pick}", f"daily|{pick}"

    city_day = bands(bt, W).merge(bt.groupby(["city", "day"])[U].sum().reset_index(), on=["city", "day"])
    city_day = city_day.rename(columns={W: "weekly_plan", U: "daily_update"})
    ct = city_day[city_day["origin"] > cut].copy()
    totals = pd.DataFrame(panel.packages, columns=panel.days).groupby(panel.city).sum()
    prior = totals.T.rolling(7).mean().shift(1)
    ct["surge"] = [totals.loc[c, d] >= 1.2 * prior.loc[d, c] for c, d in zip(ct["city"], ct["day"])]
    err = (ct["weekly_plan"] - ct["actual"]).abs()
    surge = {"surge_city_days": int(ct["surge"].sum()), "city_days": len(ct),
             "wape_ordinary_days": float(err[~ct["surge"]].sum() / ct.loc[~ct["surge"], "actual"].sum() * 100),
             "wape_surge_days": float(err[ct["surge"]].sum() / ct.loc[ct["surge"], "actual"].sum() * 100),
             "range_hit_rate_pct": float(ct["actual"].between(ct["lo"], ct["hi"]).mean() * 100)}
    save(city_day.drop(columns="log_ratio"), "city_forecast_vs_actual.csv")

    # 2. Staffing: couriers needed for the same coverage under three ways of planning
    prep = {t: staffing.prepare(panel, bt, c) for t, c in (("weekly", W), ("daily", U))}
    combos = [(t, s) for t in prep for s in ("without Chongqing", "all")]
    subset = lambda d, s: d[d["city"].isin(CLEAN)] if s != "all" else d  # noqa: E731
    sav = Parallel(n_jobs=4)(delayed(staffing.savings)(subset(prep[t][prep[t]["origin"] > cut], s), COVERAGE)
                             for t, s in combos)
    save(pd.DataFrame([{"timing": t, "cities": s, "plan": p, **v} for (t, s), r in zip(combos, sav)
                       for p, v in r.items()]), "staffing_savings.csv")
    clean = {t: subset(d, "without Chongqing") for t, d in prep.items()}
    front = pd.concat([staffing.frontier(d[d["origin"] > cut]).assign(timing=t) for t, d in clean.items()])
    save(front, "staffing_frontier.csv")
    share = staffing.calibrate(clean["weekly"][clean["weekly"]["origin"] <= cut], staffing.pool_plan, COVERAGE,
                               np.arange(0, 0.61, 0.01))
    rule = staffing.pool_plan(clean["weekly"][clean["weekly"]["origin"] > cut], share)

    # 3. Pressure and supply
    pressure = staffing.region_pressure(panel)
    save(pressure, "region_pressure.csv")
    earlier = staffing.region_pressure(data.Panel(panel.regions, panel.days[:-28], panel.packages[:, :-28],
                                                  panel.couriers[:, :-28], panel.hours[:, :-28]))
    both = pressure.merge(earlier, on=["city", "region_id"], suffixes=("", "_before"))
    persist = pd.crosstab(both["status_before"], both["status"])
    keep, roster = supply.retention(), supply.roster()
    save(keep.reset_index(), "courier_retention.csv")

    # 4. Next week's plan
    model, fac_ok = fc.fit_boost(panel, last), data.eligible(panel, last)
    nxt = np.column_stack([fc.predict(panel, last, h, model, alpha)[pick] for h in range(1, 8)])
    days = pd.date_range(panel.days[-1] + pd.Timedelta(days=1), periods=7)
    plan = panel.regions[["city", "region_id"]].assign(zone=staffing.make_zones(panel),
                                                       load=staffing.normal_load(panel, last))
    plan = plan.merge(pressure[["city", "region_id", "status"]], how="left", on=["city", "region_id"])
    plan["status"] = plan["status"].fillna("Typical")
    for i in range(7):
        plan[f"d{i}"] = nxt[:, i]
    plan = plan[fac_ok].reset_index(drop=True)
    plan["order"] = plan["city"].map({c: i for i, c in enumerate(data.CITIES)})
    plan = plan.sort_values(["order", "zone", "region_id"]).drop(columns="order").reset_index(drop=True)
    plan.attrs["days"] = days
    save(plan.rename(columns={f"d{i}": str(d.date()) for i, d in enumerate(days)}), "next_week_forecast.csv")
    cities = roster.assign(keep_4w=keep["after_4w"])
    hist = ct.groupby(["city", "origin"])[["weekly_plan", "actual"]].sum().reset_index()
    hist["week_ending"] = hist["origin"] + pd.Timedelta(days=7)
    hist = hist.rename(columns={"weekly_plan": "forecast"})[["city", "week_ending", "forecast", "actual"]]
    out = planner.build(RESULTS / "staffing_planner.xlsx", plan, cities, hist, share, staffing.FLOATER_OUTPUT)

    move = pd.read_csv(data.DATA / "courier_movement.csv")
    rd = data.load_region_day()
    summary = {
        "data": {"packages": int(rd["packages"].sum()), "cities": 5, "regions": int(len(pd.read_csv(data.DATA / "regions.csv"))),
                 "courier_days": int(move["courier_days"].sum()),
                 "multi_region_days_pct": float(move["multi_region_days"].sum() / move["courier_days"].sum() * 100),
                 "volume_covered_by_backtest_pct": float(bt["actual"].sum() / panel.packages[:, origins[0] + 1:].sum() * 100)},
        "method": pick, "smoothing_alpha": alpha, "test_starts": str((cut + pd.Timedelta(days=8)).date()),
        "surge": surge, "floater_share": share, "rule_on_test_weeks": {
            "covered_pct": staffing.coverage(rule), "courier_days": float(rule["courier_days"].sum()),
            "floaters_per_day": float(rule["floaters"].mean())},
        "pressure_counts": pressure["status"].value_counts().to_dict(),
        "pressure_persistence": {k: v for k, v in persist.to_dict("index").items()},
        "next_week": {"packages": {c: float(plan.loc[plan["city"] == c, [f"d{i}" for i in range(7)]].sum().sum())
                                   for c in data.CITIES},
                      "roster": {c: dict(zip(["busiest_day", "needed", "now", "stay", "leave", "joiners"], map(float, v)))
                                 for c, v in zip(out["cities"], out["roster"])}},
    }
    (RESULTS / "summary.json").write_text(json.dumps(summary, indent=2) + "\n")

    figures.volume(totals, FIGURES / "volume.png")
    figures.forecast_error(scores, FIGURES / "forecast_error.png")
    figures.forecast_track(city_day, FIGURES / "forecast_track.png")
    figures.frontier(front, FIGURES / "staffing_frontier.png")
    figures.pressure(pressure, FIGURES / "region_pressure.png")
    figures.retention(keep, FIGURES / "courier_retention.png")
    latest = bt[bt["day"] == panel.days[-1]][["city", "region_id", "actual", U]].rename(columns={U: "forecast"})
    dashboard.build(ROOT / "dashboard" / "index.html", panel, city_day, plan, pressure, out, summary, latest)
    print("wrote results/, figures/ and dashboard/index.html")


if __name__ == "__main__":
    main()
