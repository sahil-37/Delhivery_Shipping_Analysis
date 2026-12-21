"""Raw GPS-checkpoint rows -> one row per leg -> one row per trip.

A *leg* is one hub-to-hub movement. Each raw row is a checkpoint on a leg, with
cumulative values measured backwards from arrival at the destination hub, so
``cutoff_timestamp + actual_time`` is the arrival time. That lets a leg's elapsed
time be split into three parts that add up:

    wait_before  leg opened at the origin hub -> first moving checkpoint
    drive        first moving checkpoint      -> arrival
    wait_after   arrival                      -> leg closed at the destination hub
"""

from __future__ import annotations

from pathlib import Path

import numpy as np
import pandas as pd

ROOT = Path(__file__).resolve().parents[2]
RAW = ROOT / "data" / "delhivery_data.csv.gz"

LEG_KEY = ["trip_uuid", "source_center", "destination_center", "od_start_time"]
TIMES = ["trip_creation_time", "od_start_time", "od_end_time", "cutoff_timestamp"]

ZONES = {
    "North": ["Delhi", "Haryana", "Punjab", "Uttar Pradesh", "Rajasthan", "Uttarakhand",
              "Himachal Pradesh", "Jammu & Kashmir", "Chandigarh"],
    "South": ["Karnataka", "Tamil Nadu", "Telangana", "Andhra Pradesh", "Kerala", "Pondicherry"],
    "West": ["Maharashtra", "Gujarat", "Goa", "Dadra and Nagar Haveli", "Daman & Diu"],
    "East": ["West Bengal", "Bihar", "Jharkhand", "Orissa"],
    "Central": ["Madhya Pradesh", "Chhattisgarh"],
    "Northeast": ["Assam", "Arunachal Pradesh", "Meghalaya", "Mizoram", "Nagaland", "Tripura",
                  "Manipur", "Sikkim"],
}
STATE_ZONE = {s: z for z, states in ZONES.items() for s in states}

# Name suffixes as they appear in the data. The dataset does not define them.
HUB_TYPES = {"hb": "HB", "hub": "HB", "h": "H", "i": "I", "ip": "I", "d": "D", "dpp": "D",
             "dc": "DC", "dpc": "DC", "pc": "PC", "rpc": "PC"}
HOUR_BANDS = ["00-04", "04-08", "08-12", "12-16", "16-20", "20-24"]


def load_raw(path: Path = RAW) -> pd.DataFrame:
    df = pd.read_csv(path)
    for c in TIMES:
        df[c] = pd.to_datetime(df[c], format="mixed")
    return df


def split_name(name: pd.Series) -> pd.DataFrame:
    """'Gurgaon_Bilaspur_HB (Haryana)' -> city, state, zone, hub type."""
    state = name.str.extract(r"\(([^)]*)\)\s*$")[0]
    code = name.str.extract(r"_([A-Za-z]+)(?:_\d+)?\s*\(")[0].str.lower()
    return pd.DataFrame({
        "city": name.str.extract(r"^([^_(]+)")[0].str.strip(),
        "state": state,
        "zone": state.map(STATE_ZONE).fillna("Unknown"),
        "type": code.map(HUB_TYPES).fillna("Other"),
    })


def build_legs(raw: pd.DataFrame) -> pd.DataFrame:
    """One row per leg. The checkpoint furthest from the destination covers the whole leg."""
    raw = raw.assign(_arrival=raw["cutoff_timestamp"] + pd.to_timedelta(raw["actual_time"], unit="m"))
    ordered = raw.sort_values(LEG_KEY + ["actual_time", "cutoff_factor"], kind="stable")
    legs = ordered.groupby(LEG_KEY, sort=False).tail(1).set_index(LEG_KEY)
    legs["arrival"] = raw.groupby(LEG_KEY)["_arrival"].median()
    legs = legs.reset_index()

    out = pd.DataFrame({
        "trip": legs["trip_uuid"], "schedule": legs["route_schedule_uuid"], "split": legs["data"],
        "route_type": legs["route_type"], "created": legs["trip_creation_time"],
        "origin": legs["source_center"], "dest": legs["destination_center"],
        "origin_name": legs["source_name"], "dest_name": legs["destination_name"],
        "start": legs["od_start_time"], "end": legs["od_end_time"], "arrival": legs["arrival"],
        "km": legs["osrm_distance"], "estimate": legs["osrm_time"], "drive": legs["actual_time"],
    })
    out["corridor"] = out["origin"] + ">" + out["dest"]
    minutes = lambda a, b: (b - a).dt.total_seconds() / 60  # noqa: E731
    out["elapsed"] = minutes(out["start"], out["end"])
    out["wait_after"] = minutes(out["arrival"], out["end"]).clip(lower=0)
    out["wait_before"] = (out["elapsed"] - out["drive"] - out["wait_after"]).clip(lower=0)
    out["ratio"] = out["drive"] / out["estimate"]

    for side in ("origin", "dest"):
        parts = split_name(out[f"{side}_name"])
        for c in ("state", "zone", "type"):
            out[f"{side}_{c}"] = parts[c]

    out = out.sort_values(["trip", "start"], kind="stable").reset_index(drop=True)
    g = out.groupby("trip")
    out["leg_no"] = g.cumcount() + 1
    out["n_legs"] = g["trip"].transform("size")
    out["first_leg"] = out["leg_no"] == 1
    out["last_leg"] = out["leg_no"] == out["n_legs"]
    out["hour_band"] = pd.Categorical.from_codes(out["start"].dt.hour // 4, HOUR_BANDS)
    out["weekend"] = out["start"].dt.day_of_week >= 5
    out["cross_state"] = (out["origin_state"] != out["dest_state"]) & out["origin_state"].notna() \
        & out["dest_state"].notna()
    return out


def build_trips(legs: pd.DataFrame) -> pd.DataFrame:
    """One row per trip. ``queue`` (before the first leg) + legs + ``gaps`` = ``elapsed``."""
    g = legs.groupby("trip")
    t = g.agg(schedule=("schedule", "first"), split=("split", "first"), route_type=("route_type", "first"),
              created=("created", "first"), start=("start", "min"), end=("end", "max"),
              n_legs=("trip", "size"), km=("km", "sum"), estimate=("estimate", "sum"),
              drive=("drive", "sum"), wait_before=("wait_before", "sum"),
              wait_after=("wait_after", "sum"), leg_elapsed=("elapsed", "sum")).reset_index()
    t["queue"] = (t["start"] - t["created"]).dt.total_seconds() / 60
    t["elapsed"] = (t["end"] - t["created"]).dt.total_seconds() / 60
    t["gaps"] = t["elapsed"] - t["queue"] - t["leg_elapsed"]
    t["ratio"] = t["drive"] / t["estimate"]
    return t


def quality_report(raw: pd.DataFrame, legs: pd.DataFrame, trips: pd.DataFrame) -> dict:
    """Checks on the reconstruction, and what the 2023 script did to the same data."""
    arr = raw["cutoff_timestamp"] + pd.to_timedelta(raw["actual_time"], unit="m")
    spread = arr.groupby([raw[c] for c in LEG_KEY]).agg(lambda s: (s.max() - s.min()).total_seconds() / 60)
    named = legs.dropna(subset=["origin_name", "dest_name"])
    sets = named.groupby("trip").agg(o=("origin", set), d=("dest", set))
    n_o = np.array([len(o - d) for o, d in zip(sets.o, sets.d)])
    n_d = np.array([len(d - o) for o, d in zip(sets.o, sets.d)])
    speed = legs["km"] / legs["drive"] * 60
    return {
        "raw_rows": len(raw), "legs": len(legs), "trips": len(trips),
        "hubs": int(pd.concat([legs["origin"], legs["dest"]]).nunique()),
        "corridors": int(legs["corridor"].nunique()),
        "first_day": str(legs["created"].min().date()), "last_day": str(legs["created"].max().date()),
        "arrival_spread_max_min": float(spread.max()),
        "part_sum_error_max_min": float((legs["elapsed"] - legs["wait_before"] - legs["drive"]
                                         - legs["wait_after"]).abs().max()),
        "legs_missing_hub_name": int(len(legs) - len(named)),
        "legs_speed_over_100kmh": int((speed > 100).sum()),
        "legs_faster_than_estimate_pct": float((legs["ratio"] < 1).mean() * 100),
        "old_trips_dropped_round": int(((n_o == 0) | (n_d == 0)).sum()),
        "old_trips_ambiguous": int(((n_o > 0) & (n_d > 0) & ((n_o > 1) | (n_d > 1))).sum()),
        "old_unit_bug_trips_pct": float((trips["queue"] >= 60).mean() * 100),
    }
