import numpy as np
import pandas as pd
import pytest

from lastmile import staffing as st
from lastmile import supply


def toy():
    d = pd.Timestamp("2022-10-01")
    return pd.DataFrame({"zone": "Z", "day": d, "forecast": [100., 100.], "last_week": [80., 100.],
                         "actual": [140., 60.], "load": 20.0}).assign(need=lambda t: t["actual"] / t["load"])


def test_region_buffer_plan_by_hand():
    p = st.region_buffer_plan(toy(), 0.0)
    assert p["courier_days"].item() == 10               # 5 each
    assert p["covered"].item() == 100 + 60              # 40 packages over capacity in the first region
    assert st.region_buffer_plan(toy(), 0.4)["covered"].item() == 200


def test_pool_plan_by_hand():
    assert st.pool_plan(toy(), 0.0)["covered"].item() == 160
    p = st.pool_plan(toy(), 0.1)                        # 1 floater at 85% of a normal load of 20
    assert p["floaters"].item() == 1 and p["courier_days"].item() == 11
    assert p["covered"].item() == pytest.approx(160 + 17)
    assert st.pool_plan(toy(), 1.0)["covered"].item() == pytest.approx(200)


def test_more_buffer_never_covers_less(panel):
    rng = np.random.default_rng(1)
    df = pd.DataFrame({"zone": rng.integers(0, 5, 400).astype(str), "day": rng.integers(0, 10, 400),
                       "forecast": rng.gamma(5, 40, 400), "load": rng.uniform(15, 30, 400)})
    df["actual"] = df["forecast"] * rng.lognormal(0, 0.3, 400)
    for plan, grid in ((st.region_buffer_plan, st.BUFFERS), (st.pool_plan, st.SHARES)):
        cov = [st.coverage(plan(df, b)) for b in grid]
        assert np.all(np.diff(cov) >= -1e-9) and 0 < cov[0] and cov[-1] <= 100 + 1e-9


def test_perfect_forecast_shows_no_saving_from_itself():
    df = pd.concat([toy().assign(day=pd.Timestamp("2022-10-01") + pd.Timedelta(days=i)) for i in range(7)])
    df = df.assign(last_week=df["forecast"])
    assert st.savings(df, 90, reps=20)["Forecast + region buffers"]["saving_pct"] == pytest.approx(0)


def test_zones(panel):
    z = pd.DataFrame({"city": panel.city, "zone": st.make_zones(panel)})
    assert z["zone"].notna().all()
    assert z["zone"].value_counts().between(4, st.ZONE_SIZE).all()
    assert (z.groupby("zone")["city"].nunique() == 1).all()


def test_normal_load_skips_days_before_the_chongqing_break(panel):
    o = panel.day("2022-10-20")
    row = np.flatnonzero((panel.city == "Chongqing") & (panel.packages[:, o - 27:o + 1].min(axis=1) > 0))[0]
    a = panel.day("2022-10-13")
    want = panel.packages[row, a:o + 1].sum() / panel.couriers[row, a:o + 1].sum()
    assert st.normal_load(panel, o)[row] == pytest.approx(want)
    # before the break is reached, all 28 days count, so the break never leaks backwards
    o = panel.day("2022-10-12")
    want = panel.packages[row, o - 27:o + 1].sum() / panel.couriers[row, o - 27:o + 1].sum()
    assert st.normal_load(panel, o)[row] == pytest.approx(want)


def test_joiners():
    np.testing.assert_array_equal(supply.joiners_needed(np.array([100, 50]), np.array([100, 100]), np.array([0.9, 0.8])),
                                  [10, 0])
