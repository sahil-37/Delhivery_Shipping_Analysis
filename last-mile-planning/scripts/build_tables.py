"""Download LaDe-D and build the summary tables in data/ with DuckDB.

    python scripts/build_tables.py            # ~290 MB download into data/raw (git-ignored)
    python scripts/build_tables.py --clean    # also delete the raw files afterwards

Only needed to rebuild from source: the summary tables are committed.
"""

from __future__ import annotations

import argparse
import shutil
import urllib.request
from pathlib import Path

import duckdb

ROOT = Path(__file__).resolve().parents[1]
RAW, OUT = ROOT / "data" / "raw", ROOT / "data"
REVISION = "e1f85a3339848b9eb606ce543fcaaba3f4be1893"
URL = f"https://huggingface.co/datasets/Cainiao-AI/LaDe-D/resolve/{REVISION}/data/"
FILES = {
    "delivery_cq.parquet": "delivery_cq-00000-of-00001-465887add76aeabc.parquet",
    "delivery_hz.parquet": "delivery_hz-00000-of-00001-8090c86f64781f71.parquet",
    "delivery_jl.parquet": "delivery_jl-00000-of-00001-a4fbefe3c368583c.parquet",
    "delivery_sh.parquet": "delivery_sh-00000-of-00001-ad9a4b1d79823540.parquet",
    "delivery_yt.parquet": "delivery_yt-00000-of-00001-cc85c1fcb1d10955.parquet",
}
TABLES = ["region_day", "regions", "courier_retention", "courier_movement", "courier_week"]


def download():
    RAW.mkdir(parents=True, exist_ok=True)
    for name, remote in FILES.items():
        if not (RAW / name).exists():
            print("downloading", name)
            part = RAW / f"{name}.part"
            urllib.request.urlretrieve(URL + remote, part)
            part.rename(RAW / name)


def build():
    con = duckdb.connect()
    for path in sorted((ROOT / "sql").glob("*.sql")):
        con.execute(path.read_text().replace("{raw}", str(RAW)))
        print("ran", path.name)
    for t in TABLES:
        con.execute(f"COPY {t} TO '{OUT / t}.csv' (HEADER)")
        print(f"wrote data/{t}.csv", con.execute(f"SELECT count(*) FROM {t}").fetchone()[0], "rows")


if __name__ == "__main__":
    ap = argparse.ArgumentParser()
    ap.add_argument("--clean", action="store_true", help="delete the raw files when done")
    args = ap.parse_args()
    download()
    build()
    if args.clean:
        shutil.rmtree(RAW)
