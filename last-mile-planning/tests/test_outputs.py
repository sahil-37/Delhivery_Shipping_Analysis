"""The workbook and dashboard, checked independently of the code that wrote them."""

import json
import re
import shutil
import warnings

import openpyxl
import pandas as pd
import pytest

BOOK = "staffing_planner.xlsx"


def recompute(path):
    """Evaluate every formula with a separate Excel engine: {(sheet, cell): value}."""
    import formulas
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        solution = formulas.ExcelModel().loads(str(path)).finish().calculate()
    out = {}
    for key, cell in solution.items():
        m = re.fullmatch(r"'\[.*\](.*)'!([A-Z]+\d+)", str(key))
        if m:
            out[m[1], m[2]] = cell.value[0, 0]
    return out


def formula_cells(book):
    return [(ws.title.upper(), c.coordinate) for ws in book for row in ws.iter_rows() for c in row
            if isinstance(c.value, str) and c.value.startswith("=")]


def test_workbook_formulas_match_python(root):
    path = root / "results" / BOOK
    cells, got = formula_cells(openpyxl.load_workbook(path)), recompute(path)
    stored = openpyxl.load_workbook(path, data_only=True)
    stored = {(ws.title.upper(), c.coordinate): c.value for ws in stored for row in ws.iter_rows() for c in row}
    assert len(cells) > 2000
    for key in cells:
        want = stored[key]
        if hasattr(want, "year"):
            want = (want - pd.Timestamp("1899-12-30")).days
        assert got[key] == want if isinstance(want, str) else float(got[key]) == pytest.approx(float(want), abs=1e-6), key


def test_workbook_reacts_to_its_inputs(root, tmp_path):
    """Shanghai +15% raises Shanghai's couriers by about 15% and leaves the other cities alone."""
    path = tmp_path / BOOK
    shutil.copy(root / "results" / BOOK, path)
    book = openpyxl.load_workbook(path)
    assert book["Inputs"]["A10"].value == "Shanghai"
    book["Inputs"]["B10"] = 0.15
    book.save(path)
    before, after = recompute(root / "results" / BOOK), recompute(path)
    ws = book["City plan"]
    start = next(r for r in range(1, 60) if ws.cell(r, 1).value == "Total couriers")
    ratio = {ws.cell(start + i, 1).value: float(after["CITY PLAN", f"I{start + i}"]) /
             float(before["CITY PLAN", f"I{start + i}"]) for i in range(1, 5)}
    assert ratio.pop("Shanghai") == pytest.approx(1.15, abs=0.02)
    assert all(r == 1 for r in ratio.values())


def test_dashboard_is_self_contained_and_matches_results(root):
    html = (root / "dashboard" / "index.html").read_text()
    assert "__DATA__" not in html and not re.search(r"(src|href)=[\"']https?:", html)
    data = json.loads(re.search(r'<script id="data"[^>]*>(.*?)</script>', html, re.S)[1])
    summary = json.loads((root / "results" / "summary.json").read_text())
    for city, r in summary["next_week"]["roster"].items():
        assert data["roster"][city]["joiners"] == r["joiners"]
        assert sum(data["next"]["packages"][city]) == pytest.approx(summary["next_week"]["packages"][city], rel=1e-3)


def test_stated_range_covers_about_80_percent(root):
    c = pd.read_csv(root / "results" / "city_forecast_vs_actual.csv").dropna(subset=["lo"])
    assert 0.7 < c["actual"].between(c["lo"], c["hi"]).mean() < 0.9
