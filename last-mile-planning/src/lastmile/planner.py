"""Build the Excel staffing planner.

Every planning number is a live formula. The value Python expects is stored next
to each formula, so the file reads correctly before Excel recalculates it, and the
tests recompute the workbook independently to confirm that the two agree.
"""

from __future__ import annotations

from datetime import datetime
from pathlib import Path

import numpy as np
import pandas as pd
import xlsxwriter
from xlsxwriter.utility import xl_col_to_name

DAYS = 7
up = lambda x: np.ceil(np.round(x, 6))  # noqa: E731  same as ROUNDUP(ROUND(x,6),0)
nearest = lambda x: np.floor(np.round(x, 6) + 0.5)  # noqa: E731  Excel rounds halves up


def build(path: Path, plan: pd.DataFrame, cities: pd.DataFrame, history: pd.DataFrame,
          floater_share: float, floater_output: float):
    """``plan``: one row per region with city, region_id, zone, load, status, d0..d6.
    ``cities``: index city, with regulars_now, days_per_week, keep_4w.
    ``history``: city, week_ending, forecast, actual."""
    wb = xlsxwriter.Workbook(str(path))
    wb.set_calc_mode("auto")
    wb.set_properties({"title": "Courier staffing planner", "created": datetime(2022, 11, 1)})  # same file every run
    F = lambda **k: wb.add_format({"font_name": "Arial", "font_size": 10, **k})  # noqa: E731
    text, wrap, bold = F(), F(text_wrap=True, valign="top"), F(bold=True)
    title = F(bold=True, font_size=15)
    head = F(bold=True, bg_color="#E8F0FB", bottom=1, text_wrap=True, valign="vcenter")
    dhead = F(bold=True, bg_color="#E8F0FB", bottom=1, num_format="ddd d mmm", align="right")
    inp = lambda nf: F(font_color="#0000FF", bg_color="#FFFF99", num_format=nf, border=1,  # noqa: E731
                       border_color="#D9D9D9")
    data = lambda nf: F(font_color="#0000FF", num_format=nf)  # noqa: E731
    calc = lambda nf, **k: F(num_format=nf, **k)  # noqa: E731
    link = lambda nf: F(font_color="#008000", num_format=nf)  # noqa: E731
    INT, PCT, ONE = "#,##0;(#,##0);-", "0.0%;(0.0%);-", "0.0"
    dates = [d.to_pydatetime() for d in plan.attrs["days"]]
    serial = [(d - datetime(1899, 12, 30)).days for d in dates]  # how Excel stores dates
    names = list(cities.index)

    # ---- Start here
    ws = wb.add_worksheet("Start here")
    ws.hide_gridlines(2)
    ws.set_column("A:A", 24)
    ws.set_column("B:B", 92)
    ws.write("A1", "Courier staffing planner", title)
    ws.write("A2", f"Week of {dates[0]:%d %B} to {dates[-1]:%d %B %Y}", text)
    rows = [("What it answers", "How many couriers does each region need each day next week, how many floaters "
             "should each zone hold, and how many couriers must join in the next four weeks?"),
            ("How to use it", "Change the yellow cells on the Inputs sheet. Everything else updates."),
            ("Example", "Set Shanghai's volume change to 15% for a promotion week, then read Shanghai's row on "
             "the City plan sheet."),
            ("Blue text", "A number typed in or produced by the forecast model."),
            ("Yellow cells", "Inputs you can change."),
            ("Black text", "A formula. Do not type over it."),
            ("Green text", "A value pulled from another sheet."),
            ("Normal load", "Packages per courier-day in the region over the last 28 days. For Chongqing, only days "
             "from 13 October count: its packages per courier jumped that day, most likely a change in recording."),
            ("Floaters", "Couriers not tied to one region, sent each day to regions in their zone that run over."),
            ("Source", "LaDe-D, an open last-mile delivery dataset from Cainiao (Apache 2.0), May to October 2022. "
             "It holds a sample of real operations, so counts are not a full city fleet.")]
    for i, (a, b) in enumerate(rows, 3):
        ws.write(i, 0, a, F(bold=True, valign="top"))
        ws.write(i, 1, b, wrap)

    # ---- Inputs
    ws = wb.add_worksheet("Inputs")
    ws.set_column("A:A", 38)
    ws.set_column("B:F", 16)
    ws.set_column("G:G", 60)
    ws.write("A1", "Inputs", title)
    ws.write_row("A3", ["All cities", "Value"], head)
    glob = [("Extra buffer in every region", 0.0, PCT, "0% because the floating pool covers normal swings."),
            ("Floaters, as a share of region couriers", floater_share, PCT,
             "Set on six past weeks to cover 97% of packages at normal load."),
            ("Floater output vs a regular courier", floater_output, PCT,
             "Assumption: floaters know the area less well. Used in the backtest and in the capacity check.")]
    for i, (a, v, nf, note) in enumerate(glob, 3):
        ws.write(i, 0, a, text)
        ws.write(i, 1, v, inp("0.0%"))
        ws.write(i, 2, note, F(italic=True, font_color="#666666"))
    ws.write_row("A9", ["City", "Volume change vs forecast", "Regular couriers now", "Days worked per week",
                        "Still working after 4 weeks"], head)
    ws.write("G9", "Where the numbers come from", head)
    for i, (c, r) in enumerate(cities.iterrows(), 9):
        ws.write(i, 0, c, text)
        ws.write(i, 1, 0.0, inp("0.0%"))
        ws.write(i, 2, int(r["regulars_now"]), inp("#,##0"))
        ws.write(i, 3, round(float(r["days_per_week"]), 2), inp("0.00"))
        ws.write(i, 4, round(float(r["keep_4w"]), 3), inp("0.0%"))
    ws.write("G10", "Regulars worked 3+ days in the last week of data. Days per week: last 4 weeks.", wrap)
    ws.write("G11", "Still working after 4 weeks: average over the last 12 weeks.", wrap)
    first, last = 10, 9 + len(names)
    look = lambda col, key: f"INDEX(Inputs!${col}${first}:${col}${last},MATCH({key},Inputs!$A${first}:$A${last},0))"  # noqa: E731,E501

    # ---- Forecast
    n, top = len(plan), 4
    end = top + n
    ws = wb.add_worksheet("Forecast")
    ws.freeze_panes(top, 5)
    ws.set_column("A:E", 13)
    ws.set_column("F:L", 11)
    ws.write("A1", "Forecast packages by region", title)
    ws.write("A2", "From the forecasting model, before any volume change on the Inputs sheet.", text)
    ws.write_row(top - 1, 0, ["City", "Region", "Zone", "Normal load", "Recent status"], head)
    pk = plan[[f"d{i}" for i in range(DAYS)]].round(0).to_numpy()
    load = plan["load"].round(2).to_numpy()
    for j, d in enumerate(dates):
        ws.write_datetime(top - 1, 5 + j, d, dhead)
    for i, r in enumerate(plan.itertuples(index=False)):
        ws.write_row(top + i, 0, [r.city, int(r.region_id), r.zone], text)
        ws.write(top + i, 3, load[i], data(ONE))
        ws.write(top + i, 4, r.status, text)
        for j in range(DAYS):
            ws.write(top + i, 5 + j, pk[i, j], data(INT))
    ws.autofilter(top - 1, 0, end - 1, 4 + DAYS)

    # ---- Couriers
    ws = wb.add_worksheet("Couriers")
    ws.freeze_panes(top, 4)
    ws.set_column("A:D", 13)
    ws.set_column("E:L", 11)
    ws.write("A1", "Couriers needed by region", title)
    ws.write("A2", "Forecast x (1 + volume change) x (1 + buffer) / normal load, rounded, at least 1.", text)
    ws.write_row(top - 1, 0, ["City", "Region", "Zone", "Volume change"], head)
    base = np.maximum(nearest(pk / load[:, None]), 1)
    for j in range(DAYS):
        ws.write_formula(top - 1, 4 + j, f"=Forecast!{xl_col_to_name(5 + j)}{top}", dhead, serial[j])
    ws.write(top - 1, 4 + DAYS, "Courier-days", head)
    for i, r in enumerate(plan.itertuples(index=False)):
        x = top + i + 1
        for j, (col, v) in enumerate([("A", r.city), ("B", int(r.region_id)), ("C", r.zone)]):
            ws.write_formula(top + i, j, f"=Forecast!{col}{x}", link("General"), v)
        ws.write_formula(top + i, 3, "=" + look("B", f"$A{x}"), link("0.0%"), 0)
        for j in range(DAYS):
            ws.write_formula(top + i, 4 + j, f"=MAX(1,ROUND(ROUND(Forecast!{xl_col_to_name(5 + j)}{x}*(1+$D{x})"
                             f"*(1+Inputs!$B$4)/Forecast!$D{x},6),0))", calc(INT), base[i, j])
        ws.write_formula(top + i, 4 + DAYS, f"=SUM(E{x}:{xl_col_to_name(3 + DAYS)}{x})", calc(INT), base[i].sum())
    ws.autofilter(top - 1, 0, end - 1, 4 + DAYS)

    # ---- Floaters
    zones = plan.groupby("zone", sort=False)["city"].first()
    ws = wb.add_worksheet("Floaters")
    ws.freeze_panes(top, 2)
    ws.set_column("A:B", 15)
    ws.set_column("C:J", 11)
    ws.write("A1", "Floaters by zone", title)
    ws.write("A2", "Zone couriers x floater share, rounded up.", text)
    ws.write_row(top - 1, 0, ["City", "Zone"], head)
    fl = np.array([up(base[(plan["zone"] == z).to_numpy()].sum(axis=0) * floater_share) for z in zones.index])
    for j in range(DAYS):
        ws.write_formula(top - 1, 2 + j, f"=Forecast!{xl_col_to_name(5 + j)}{top}", dhead, serial[j])
    for i, (z, c) in enumerate(zones.items()):
        ws.write_row(top + i, 0, [c, z], text)
        for j in range(DAYS):
            col = xl_col_to_name(4 + j)
            ws.write_formula(top + i, 2 + j, f"=ROUNDUP(ROUND(SUMIFS(Couriers!{col}${top + 1}:{col}${end},"
                             f"Couriers!$C${top + 1}:$C${end},$B{top + i + 1})*Inputs!$B$5,6),0)", calc(INT), fl[i, j])
    zend = top + len(zones)

    # ---- City plan
    ws = wb.add_worksheet("City plan")
    ws.set_column("A:A", 34)
    ws.set_column("B:I", 12)
    ws.write("A1", "City plan", title)
    city_of, zone_city = plan["city"].to_numpy(), zones.to_numpy()
    tot = {c: (base[city_of == c].sum(axis=0), fl[zone_city == c].sum(axis=0), pk[city_of == c].sum(axis=0)) for c in names}

    def block(row, name, formula, values, nf=INT):
        ws.write(row, 0, name, head)
        for j in range(DAYS):
            ws.write_formula(row, 1 + j, f"=Forecast!{xl_col_to_name(5 + j)}{top}", dhead, serial[j])
        ws.write(row, 1 + DAYS, "Week", head)
        for i, c in enumerate(names):
            ws.write(row + 1 + i, 0, c, text)
            for j in range(DAYS):
                ws.write_formula(row + 1 + i, 1 + j, formula(j, row + 2 + i), calc(nf), values[i, j])
            ws.write_formula(row + 1 + i, 1 + DAYS, f"=SUM(B{row + 2 + i}:H{row + 2 + i})", calc(nf), values[i].sum())
        t = row + 1 + len(names)
        ws.write(t, 0, "Total", bold)
        for j in range(DAYS + 1):
            col = xl_col_to_name(1 + j)
            v = values.sum() if j == DAYS else values[:, j].sum()
            ws.write_formula(t, 1 + j, f"=SUM({col}{row + 2}:{col}{t})", calc(nf, bold=True, top=1), v)

    step = len(names) + 3
    P = np.array([tot[c][2] for c in names])
    C = np.array([tot[c][0] for c in names])
    L = np.array([tot[c][1] for c in names])
    r_pk, r_c, r_f, r_t = 2, 2 + step, 2 + 2 * step, 2 + 3 * step
    block(r_pk, "Packages", lambda j, x: f"=SUMIFS(Forecast!{xl_col_to_name(5 + j)}${top + 1}:{xl_col_to_name(5 + j)}${end},"
          f"Forecast!$A${top + 1}:$A${end},$A{x})*(1+{look('B', f'$A{x}')})", P)
    block(r_c, "Region couriers", lambda j, x: f"=SUMIFS(Couriers!{xl_col_to_name(4 + j)}${top + 1}:{xl_col_to_name(4 + j)}${end},"
          f"Couriers!$A${top + 1}:$A${end},$A{x})", C)
    block(r_f, "Floaters", lambda j, x: f"=SUMIFS(Floaters!{xl_col_to_name(2 + j)}${top + 1}:{xl_col_to_name(2 + j)}${zend},"
          f"Floaters!$A${top + 1}:$A${zend},$A{x})", L)
    block(r_t, "Total couriers", lambda j, x: f"={xl_col_to_name(1 + j)}{x - 2 * step}+{xl_col_to_name(1 + j)}{x - step}", C + L)

    r = 2 + 4 * step
    ws.write_row(r, 0, ["Roster in four weeks", "Busiest day", "Couriers needed", "Regulars now", "Expected to stay",
                        "Expected to leave", "Joiners needed"], head)
    T = C + L
    vals = []
    for i, c in enumerate(names):
        x, k = r + 2 + i, r_t + 2 + i
        now, dpw, keep = int(cities.loc[c, "regulars_now"]), round(float(cities.loc[c, "days_per_week"]), 2), \
            round(float(cities.loc[c, "keep_4w"]), 3)
        busy = T[i].max()
        need = max(busy, up(T[i].sum() / dpw))
        stay = nearest(now * keep)
        v = [busy, need, now, stay, now - stay, max(0, need - stay)]
        vals.append(v)
        ws.write(r + 1 + i, 0, c, text)
        fs = [f"=MAX(B{k}:H{k})", f"=MAX(B{x},ROUNDUP(ROUND(I{k}/{look('D', f'$A{x}')},6),0))", f"={look('C', f'$A{x}')}",
              f"=ROUND(ROUND(D{x}*{look('E', f'$A{x}')},6),0)", f"=D{x}-E{x}", f"=MAX(0,C{x}-E{x})"]
        for j, (fm, val) in enumerate(zip(fs, v)):
            ws.write_formula(r + 1 + i, 1 + j, fm, calc(INT), val)
    t = r + 1 + len(names)
    ws.write(t, 0, "Total", bold)
    for j in range(6):
        col = xl_col_to_name(1 + j)
        ws.write_formula(t, 1 + j, f"=SUM({col}{r + 2}:{col}{t})", calc(INT, bold=True, top=1), sum(v[j] for v in vals))
    ws.write(t + 1, 0, "Assumes next week's volume holds for four weeks. Change it with the volume inputs. "
             "The total busiest day adds each city's own busiest day.", F(italic=True, font_color="#666666"))

    # ---- Forecast check
    ws = wb.add_worksheet("Forecast check")
    ws.set_column("A:G", 15)
    ws.write("A1", "Forecast vs actual, last six weeks", title)
    ws.write("A2", "Weekly plan made the evening before each week starts.", text)
    ws.write_row(top - 1, 0, ["City", "Week ending", "Forecast", "Actual", "Difference", "Error"], head)
    for i, h in enumerate(history.itertuples(index=False)):
        x = top + i + 1
        fc, ac = round(h.forecast), round(h.actual)
        ws.write(top + i, 0, h.city, text)
        ws.write_datetime(top + i, 1, h.week_ending.to_pydatetime(), F(num_format="d mmm yyyy"))
        ws.write(top + i, 2, fc, data(INT))
        ws.write(top + i, 3, ac, data(INT))
        ws.write_formula(top + i, 4, f"=C{x}-D{x}", calc(INT), fc - ac)
        ws.write_formula(top + i, 5, f"=IF(D{x}=0,0,E{x}/D{x})", calc("0.0%;-0.0%;0.0%"), (fc - ac) / ac)
    hend = top + len(history)
    ws.write_row(hend + 1, 0, ["City", "Average error", "Bias"], head)
    for i, c in enumerate(names):
        x = hend + 3 + i
        h = history[history["city"] == c].round({"forecast": 0, "actual": 0})
        rng = lambda col: f"${col}${top + 1}:${col}${hend}"  # noqa: E731
        ws.write(x - 1, 0, c, text)
        ws.write_formula(x - 1, 1, f"=SUMPRODUCT(({rng('A')}=$A{x})*ABS({rng('E')}))/SUMIFS({rng('D')},{rng('A')},$A{x})",
                         calc("0.0%"), (h.forecast - h.actual).abs().sum() / h.actual.sum())
        ws.write_formula(x - 1, 2, f"=SUMIFS({rng('E')},{rng('A')},$A{x})/SUMIFS({rng('D')},{rng('A')},$A{x})",
                         calc("0.0%;-0.0%;0.0%"), (h.forecast - h.actual).sum() / h.actual.sum())
    for w in wb.worksheets():
        w.set_landscape()
        w.fit_to_pages(1, 0)
    wb.get_worksheet_by_name("City plan").activate()
    wb.close()
    return {"cities": names, "couriers": T, "roster": vals}
