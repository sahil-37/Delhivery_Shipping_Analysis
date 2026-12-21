"""Run the whole analysis from the committed data file. Offline, about a minute.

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

from delhivery import data, drivers, figures, forecast, gap, ranking  # noqa: E402

RESULTS, FIGURES = ROOT / "results", ROOT / "figures"


def _held_out(train, test, outcome):
    """Fit on the training weeks; rank places and/or score predictions on the held-out week."""
    f = drivers.fit_outcome(train, outcome)
    out = {"shift": ranking.network_shift(test, f, outcome)}
    if outcome in ranking.LEVELS:
        out["rank"] = ranking.rank_places(train, test, f, outcome)
    if outcome in ("drive", "elapsed"):
        out["score"] = forecast.score(test, forecast.predictions(train, test, outcome, f), outcome)
    return out


def main():
    RESULTS.mkdir(exist_ok=True)
    FIGURES.mkdir(exist_ok=True)
    save = lambda df, name, **k: df.to_csv(RESULTS / name, float_format="%.4g", **k)  # noqa: E731

    raw = data.load_raw()
    legs = data.build_legs(raw)
    trips = data.build_trips(legs)
    train, test = legs[legs["split"] == "training"], legs[legs["split"] == "test"]
    summary = {"data": data.quality_report(raw, legs, trips)}
    summary["data"]["train_legs"], summary["data"]["test_legs"] = len(train), len(test)

    jobs = [delayed(drivers.fit_outcome)(legs, o) for o in drivers.OUTCOMES]
    jobs += [delayed(_held_out)(train, test, o) for o in [*ranking.LEVELS, "elapsed"]]
    jobs.append(delayed(gap.gap_table)(trips))
    done = Parallel(n_jobs=4)(jobs)
    fits = dict(zip(drivers.OUTCOMES, done[:3]))
    held = dict(zip([*ranking.LEVELS, "elapsed"], done[3:7]))
    gaps, budget = done[7], gap.time_budget(trips)
    save(gaps, "gap_by_route_type.csv", index=False)
    save(budget, "time_budget.csv", index=False)

    # Drivers
    X, _ = drivers.design(legs)
    tables, shares = [], []
    for o, f in fits.items():
        ols, ols_se = drivers.ols_clustered(drivers.target(legs, o), X, legs["schedule"])
        t = f.fixed_table()
        t.insert(0, "outcome", o)
        t["ols_coef"], t["ols_clustered_se"] = ols, ols_se
        tables.append(t)
        shares.append({"outcome": o, **f.variance_shares()})
    shares = pd.DataFrame(shares)
    save(pd.concat(tables), "driver_effects.csv", index=False)
    save(shares, "variance_shares.csv", index=False)
    summary["models_converged"] = all(f.converged for f in fits.values())
    summary["residuals"] = {o: drivers.residual_checks(f) for o, f in fits.items()}
    save(drivers.sensitivity(legs, fits), "sensitivity.csv", index=False)

    # Rankings, estimated on training weeks and checked on the held-out week
    ranks = {o: held[o]["rank"] for o in ranking.LEVELS}
    for o, t in ranks.items():
        save(t[t["legs_train"] >= ranking.MIN_LEGS], f"ranking_{o}.csv")
    summary["ranking"] = [ranking.summarise(t, o) for o, t in ranks.items()]
    summary["network_shift_pct"] = {o: float(np.expm1(h["shift"]) * 100) for o, h in held.items()}
    summary["wait_before_percentiles_min"] = {
        k: {f"p{q}": float(np.percentile(d["wait_before"], q)) for q in (10, 25, 50, 75, 90)}
        for k, d in [("training", train), ("held_out", test)]}
    scores = pd.concat([held["drive"]["score"], held["elapsed"]["score"]])
    save(scores, "forecast_scores.csv", index=False)

    test_trips = trips[trips["split"] == "test"]
    summary["test_week_trip_hours"] = float(test_trips["elapsed"].sum() / 60)
    (RESULTS / "summary.json").write_text(json.dumps(summary, indent=2) + "\n")

    figures.time_budget(budget, FIGURES / "time_budget.png")
    figures.ratio_distribution(trips, FIGURES / "ratio_distribution.png")
    figures.variance_shares(shares, FIGURES / "variance_shares.png")
    figures.flagged_places(ranks, FIGURES / "flagged_places.png")
    figures.forecast(scores, FIGURES / "forecast_error.png")
    figures.residuals(fits, FIGURES / "residual_checks.png")
    print("wrote", RESULTS, "and", FIGURES)


if __name__ == "__main__":
    main()
