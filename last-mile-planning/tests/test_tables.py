import duckdb
import pandas as pd

from lastmile import data


def test_region_day_is_consistent():
    rd = data.load_region_day()
    assert not rd.duplicated(["city", "region_id", "day"]).any()
    assert rd["packages"].sum() == 4_514_661
    assert (rd["couriers"] >= 1).all() and (rd["packages"] >= rd["couriers"]).all()
    assert (rd["within_4h"] <= rd["packages"]).all() and (rd["same_day"] <= rd["packages"]).all()
    assert rd["day"].between(data.FIRST_DAY, data.LAST_DAY).all()


def test_tables_agree_with_each_other():
    rd = data.load_region_day()
    reg = pd.read_csv(data.DATA / "regions.csv").set_index(["city", "region_id"])
    assert rd.groupby(["city", "region_id"])["packages"].sum().eq(reg["packages"].sort_index()).all()
    # a courier working two regions on one day is one courier-day but two region-days
    move = pd.read_csv(data.DATA / "courier_movement.csv").set_index("city")
    extra = rd.groupby("city")["couriers"].sum() - move["courier_days"]
    assert (extra >= move["multi_region_days"]).all() and (extra <= 2 * move["multi_region_days"]).all()


def test_panel_matches_table(panel):
    rd = data.load_region_day()
    assert panel.packages.sum() == rd[rd["city"].isin(data.CITIES)]["packages"].sum()
    assert panel.packages.shape == (len(panel.regions), 184)


def test_retention_never_exceeds_the_starting_group():
    r = pd.read_csv(data.DATA / "courier_retention.csv")
    assert (r["still_working"] <= r["regulars"]).all()


def test_courier_day_sql_on_a_hand_made_example(root):
    con = duckdb.connect()
    con.execute("""CREATE TABLE deliveries AS SELECT * FROM (VALUES
        ('X', 1, 7, 100, DATE '2022-05-01', TIMESTAMP '2022-05-01 08:00', TIMESTAMP '2022-05-01 10:00'),
        ('X', 1, 7, 101, DATE '2022-05-01', TIMESTAMP '2022-05-01 09:00', TIMESTAMP '2022-05-01 14:30'),
        ('X', 1, 7, 101, DATE '2022-05-01', TIMESTAMP '2022-05-01 09:30', TIMESTAMP '2022-05-02 11:00'),
        ('X', 2, 7, 200, DATE '2022-05-01', TIMESTAMP '2022-05-01 15:00', TIMESTAMP '2022-05-01 16:00'))
        t(city, region_id, courier_id, aoi_id, day, accepted_at, delivered_at)""")
    for f in ("02_courier_day.sql", "06_courier_movement.sql"):
        con.execute((root / "sql" / f).read_text())
    # the next-day delivery counts as a package but does not stretch the working day
    assert con.execute("SELECT packages, areas, hours FROM courier_day WHERE region_id = 1").fetchone() == (3, 2, 6.5)
    assert con.execute("SELECT courier_days, multi_region_days FROM courier_movement").fetchone() == (1, 1)
