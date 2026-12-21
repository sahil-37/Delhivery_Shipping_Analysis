from dataclasses import replace

import numpy as np
import pandas as pd
import pytest

from lastmile import data
from lastmile import forecast as fc


def test_forecasts_do_not_use_the_future(panel):
    """Scramble everything after the origin: training and predictions must not move."""
    o = 110
    later = panel.packages.copy()
    later[:, o + 1:] = np.random.default_rng(0).integers(0, 5000, later[:, o + 1:].shape)
    other = replace(panel, packages=later)
    a, b = fc.fit_boost(panel, o), fc.fit_boost(other, o)
    for h in (1, 4, 7):
        p, q = fc.predict(panel, o, h, a, 0.6), fc.predict(other, o, h, b, 0.6)
        for m in fc.METHODS:
            np.testing.assert_array_equal(p[m], q[m])
    np.testing.assert_array_equal(data.eligible(panel, o), data.eligible(other, o))


def test_same_day_last_week_is_the_same_weekday(panel):
    o, h = 120, 3
    m = fc.fit_boost(panel, 60)
    got = fc.predict(panel, o, h, m, 0.5)[fc.LAST_WEEK]
    same = panel.day(panel.days[o + h] - pd.Timedelta(days=7))
    np.testing.assert_array_equal(got, panel.packages[:, same])


def test_smoothing_recovers_a_known_weekday_pattern(panel):
    pattern = np.array([1.2, 1.1, 1.0, 1.0, 0.9, 0.8, 1.0])
    flat = 100 * pattern[panel.days.day_of_week][None, :].repeat(len(panel.regions), 0)
    p = replace(panel, packages=flat)
    fac = fc.weekday_factors(p, 120)
    np.testing.assert_allclose(fac, np.tile(pattern / pattern.mean(), (len(flat), 1)), rtol=1e-9)
    np.testing.assert_allclose(fc.smooth_level(p, 120, fac, 0.6), 100, rtol=1e-9)


def test_wape():
    assert fc.wape([100, 300], [150, 250]) == pytest.approx(0.25)


def test_saved_scores_back_the_headline(root):
    s = pd.read_csv(root / "results" / "forecast_scores.csv")
    t = s[(s["weeks"] == "test") & (s["cities"] == "all")].set_index(["timing", "method"])["region, daily"]
    assert t["daily", fc.BLEND] < t["weekly", fc.BLEND] < t["weekly", fc.LAST_WEEK]
    v = s[s["weeks"] == "validation"].groupby("method")["region, daily"].mean()
    assert v.idxmin() == fc.BLEND  # chosen on validation weeks, not on the test weeks
