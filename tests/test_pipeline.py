"""Data reconstruction, statistics and ranking logic."""

import numpy as np
import pandas as pd
import pytest

from delhivery import data, drivers, gap, ranking


@pytest.fixture(scope="session")
def raw():
    return data.load_raw()


@pytest.fixture(scope="session")
def legs(raw):
    return data.build_legs(raw)


@pytest.fixture(scope="session")
def trips(legs):
    return data.build_trips(legs)


def test_checkpoints_agree_on_arrival(raw):
    """actual_time counts back from arrival, so every checkpoint implies the same arrival."""
    arr = raw["cutoff_timestamp"] + pd.to_timedelta(raw["actual_time"], unit="m")
    g = arr.groupby([raw[c] for c in data.LEG_KEY])
    assert (g.max() - g.min()).max() <= pd.Timedelta(minutes=1)


def test_leg_parts_add_up(legs):
    parts = legs["wait_before"] + legs["drive"] + legs["wait_after"]
    assert (parts - legs["elapsed"]).abs().max() < 1
    assert (legs[["wait_before", "wait_after"]] >= 0).all().all()


def test_trip_parts_add_up_and_nothing_is_lost(raw, legs, trips):
    assert len(trips) == raw["trip_uuid"].nunique()  # round trips included
    assert (trips["gaps"] > -0.02).all()  # legs of a trip never overlap
    budget = gap.time_budget(trips)
    assert budget["share_pct"].sum() == pytest.approx(100, abs=0.05)


def test_repeated_leg_in_one_trip_is_kept_apart(legs):
    t = legs[(legs["trip"] == "trip-153784572117438961") & (legs["corridor"] == "IND370001AAA>IND370110AAA")]
    assert sorted(t["drive"]) == [151, 181]


def test_split_is_by_time(legs):
    by = legs.groupby("split")["created"]
    assert by.max()["training"] < by.min()["test"]


def test_every_state_has_a_zone(legs):
    for side in ("origin", "dest"):
        named = legs[legs[f"{side}_state"].notna()]
        assert (named[f"{side}_zone"] != "Unknown").all()


def test_split_name():
    out = data.split_name(pd.Series(["Gurgaon_Bilaspur_HB (Haryana)", "Satna_Central_I_2 (Madhya Pradesh)",
                                     "Karur (Tamil Nadu)", None]))
    assert out["city"].tolist()[:3] == ["Gurgaon", "Satna", "Karur"]
    assert out["type"].tolist() == ["HB", "I", "Other", "Other"]
    assert out["zone"].tolist() == ["North", "Central", "South", "Unknown"]


def test_weighted_median_matches_repeating_rows():
    x, w = np.array([1.0, 2.0, 5.0, 9.0]), np.array([1, 0, 3, 1])
    assert gap.weighted_median(x, w) == np.median(np.repeat(x, w))


def test_cluster_bootstrap_is_wider_when_clusters_differ():
    rng = np.random.default_rng(0)
    cl = np.repeat(np.arange(40), 50)
    x = rng.normal(0, 1, 40)[cl] + rng.normal(0, 0.2, 2000)
    _, lo, hi = gap.median_ci(x, cl, 300)
    _, lo1, hi1 = gap.median_ci(x, np.arange(2000), 300)
    assert hi - lo > 3 * (hi1 - lo1)


def test_rank_biserial_limits():
    assert gap.rank_biserial([1, 2, 3]) == 1
    assert gap.rank_biserial([-1, -2, -3]) == -1
    assert gap.rank_biserial([1, -1, 2, -2]) == 0


def _network(seed=0, n=6000):
    """Synthetic legs where only hub H00 is slow to release vehicles (3x)."""
    rng = np.random.default_rng(seed)
    o, d = rng.integers(30, size=n), rng.integers(30, 60, size=n)
    df = pd.DataFrame({"origin": [f"H{i:02}" for i in o], "dest": [f"H{i:02}" for i in d]})
    df["corridor"] = df["origin"] + ">" + df["dest"]
    df["origin_name"], df["dest_name"] = df["origin"], df["dest"]
    df["estimate"] = np.exp(rng.normal(3.7, 0.6, n))
    for c, v in {"route_type": "FTL", "origin_zone": "South", "origin_type": "D", "dest_type": "D",
                 "hour_band": "00-04"}.items():
        df[c] = v
    for c in ("first_leg", "last_leg", "cross_state", "weekend"):
        df[c] = rng.random(n) < 0.5
    df["wait_before"] = 30 * np.where(o == 0, 3.0, 1.0) * np.exp(rng.normal(0, 0.4, n))
    return df.iloc[: n * 3 // 4], df.iloc[n * 3 // 4:]


def test_ranking_finds_the_one_slow_hub_and_sizes_it():
    train, test = _network()
    X, names = drivers.design(train)
    keep = X.std(axis=0) > 0
    keep[0] = True

    # The synthetic network has one zone and type, so drop the constant columns.
    full = drivers.design
    drivers_design = lambda d: (full(d)[0][:, keep], [m for m, k in zip(names, keep) if k])  # noqa: E731
    with pytest.MonkeyPatch.context() as mp:
        mp.setattr(drivers, "design", drivers_design)
        mp.setattr(ranking, "design", drivers_design)
        # FTL x length duplicates length when every leg is FTL
        keep[names.index("Full truckload x leg length")] = False
        f = drivers.fit_outcome(train, "wait_before")
        t = ranking.rank_places(train, test, f, "wait_before")
    assert t.index[t["flagged"]].tolist() == ["H00"]
    true_saving = (test.loc[test["origin"] == "H00", "wait_before"] * 2 / 3).sum() / 60
    assert t.loc["H00", "recoverable_hours"] == pytest.approx(true_saving, rel=0.15)
    assert t.loc["H00", "test_worse_pct"] > 100


def test_clustered_ols_matches_statsmodels():
    sm = pytest.importorskip("statsmodels.api")
    rng = np.random.default_rng(1)
    cl = rng.integers(50, size=1000)
    X = np.c_[np.ones(1000), rng.normal(size=1000)]
    y = X @ [1, 2] + rng.normal(size=50)[cl] + rng.normal(size=1000)
    b, se = drivers.ols_clustered(y, X, cl)
    ref = sm.OLS(y, X).fit(cov_type="cluster", cov_kwds={"groups": cl})
    np.testing.assert_allclose(b, ref.params)
    np.testing.assert_allclose(se, ref.bse, rtol=1e-6)
