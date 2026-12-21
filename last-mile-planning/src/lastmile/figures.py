"""Report figures (PNG, light background)."""

from __future__ import annotations

from pathlib import Path

import matplotlib

matplotlib.use("Agg")
import matplotlib.dates as mdates  # noqa: E402
import matplotlib.pyplot as plt  # noqa: E402
import numpy as np  # noqa: E402
import pandas as pd  # noqa: E402

from .data import CITIES  # noqa: E402
from .forecast import METHODS  # noqa: E402
from .staffing import PLANS  # noqa: E402

BLUE, ORANGE, AQUA, NEUTRAL = "#257de0", "#f47230", "#00b894", "#c9c9c9"
TEXT, TEXT_2, GRID, SURFACE = "#191919", "#666666", "#e6e6e6", "#ffffff"

plt.rcParams.update({
    "font.family": ["Helvetica Neue", "Helvetica", "Arial", "DejaVu Sans"],
    "font.size": 10.5, "text.color": TEXT, "axes.labelcolor": TEXT_2,
    "axes.edgecolor": GRID, "axes.spines.top": False, "axes.spines.right": False,
    "axes.grid": True, "axes.axisbelow": True, "grid.color": GRID, "grid.linewidth": 0.8,
    "xtick.color": TEXT_2, "ytick.color": TEXT_2, "xtick.major.size": 0, "ytick.major.size": 0,
    "legend.frameon": False, "figure.facecolor": SURFACE, "axes.facecolor": SURFACE,
    "savefig.dpi": 200, "savefig.bbox": "tight",
})


def _save(fig, path: Path):
    fig.savefig(path)
    plt.close(fig)


def _head(ax, text, size=11):
    ax.set_title(text, loc="left", fontsize=size, fontweight="bold", pad=10)


def _dates(ax):
    ax.xaxis.set_major_locator(mdates.MonthLocator())
    ax.xaxis.set_major_formatter(mdates.DateFormatter("%b"))


def volume(totals: pd.DataFrame, path: Path):
    fig, axes = plt.subplots(2, 2, figsize=(10, 5), sharex=True)
    notes = {"Shanghai": ("2022-06-01", "Lockdown ends"), "Chongqing": ("2022-10-13", "Likely recording\nchange")}
    for ax, c in zip(axes.flat, CITIES):
        ax.plot(totals.columns, totals.loc[c] / 1000, color=BLUE, linewidth=1.8)
        if c in notes:
            d, t = notes[c]
            ax.axvline(pd.Timestamp(d), color=TEXT_2, linewidth=1)
            ax.text(pd.Timestamp(d) - pd.Timedelta(days=3), ax.get_ylim()[1] * 0.97, t, fontsize=9, color=TEXT_2,
                    ha="right", va="top")
        ax.set_ylim(0)
        ax.yaxis.set_major_formatter(lambda v, _: f"{v:g}k")
        _head(ax, c)
        _dates(ax)
    fig.tight_layout(h_pad=1.5)
    _save(fig, path)


def forecast_error(scores: pd.DataFrame, path: Path):
    s = scores[(scores["weeks"] == "test") & (scores["cities"] == "all")].set_index(["timing", "method"])["region, daily"]
    fig, axes = plt.subplots(1, 2, figsize=(10.4, 2.9), sharey=True, sharex=True)
    names = METHODS[::-1]
    for ax, t, head in [(axes[0], "weekly", "Weekly plan, 1 to 7 days ahead"), (axes[1], "daily", "Next-day update")]:
        v = s[t].reindex(names)
        ax.barh(names, v, color=[BLUE if n == "Blend" else NEUTRAL for n in names], height=0.62)
        for i, x in enumerate(v):
            ax.text(x + 0.3, i, f"{x:.1f}%", va="center", fontsize=9.5)
        ax.set_xlim(0, s.max() * 1.15)
        ax.xaxis.set_major_formatter(lambda x, _: f"{x:.0f}%")
        ax.grid(axis="y", visible=False)
        ax.tick_params(axis="y", labelcolor=TEXT)
        ax.set_xlabel("Average error per region and day")
        _head(ax, head)
    fig.tight_layout(w_pad=2)
    _save(fig, path)


def forecast_track(cd: pd.DataFrame, path: Path):
    fig, axes = plt.subplots(2, 2, figsize=(10, 5.4), sharex=True)
    for ax, c in zip(axes.flat, CITIES):
        g = cd[cd["city"] == c].sort_values("day")
        ax.fill_between(g["day"], g["lo"] / 1000, g["hi"] / 1000, color=ORANGE, alpha=0.16, linewidth=0, label="80% range")
        ax.plot(g["day"], g["weekly_plan"] / 1000, color=ORANGE, linewidth=1.8, label="Weekly plan")
        ax.plot(g["day"], g["actual"] / 1000, color=BLUE, linewidth=1.8, label="Actual")
        ax.set_ylim(0)
        ax.yaxis.set_major_formatter(lambda v, _: f"{v:g}k")
        ax.xaxis.set_major_locator(mdates.MonthLocator())
        ax.xaxis.set_major_formatter(mdates.DateFormatter("1 %b"))
        _head(ax, c)
    h, lab = axes.flat[0].get_legend_handles_labels()
    fig.legend(h[::-1], lab[::-1], loc="upper left", ncols=3, bbox_to_anchor=(0.03, 1.04), fontsize=9.5)
    fig.tight_layout(h_pad=1.5)
    _save(fig, path)


def frontier(front: pd.DataFrame, path: Path):
    f = front[front["timing"] == "weekly"]
    fig, ax = plt.subplots(figsize=(8.6, 3.9))
    for p, c in zip(PLANS, (NEUTRAL, ORANGE, BLUE)):
        g = f[(f["plan"] == p) & f["covered_pct"].between(93.5, 98.6)].sort_values("extra_pct")
        ax.plot(g["covered_pct"], g["extra_pct"], color=c, linewidth=2.2, label=p)
    ax.axvline(97, color=TEXT_2, linewidth=1)
    ax.text(97.05, 1, "97% target", fontsize=9, color=TEXT_2)
    ax.set_ylim(0, 45)
    ax.set_xlim(94, 98.5)
    ax.tick_params(axis="x", pad=8)
    ax.xaxis.set_major_formatter(lambda v, _: f"{v:g}%")
    ax.yaxis.set_major_formatter(lambda v, _: f"+{v:.0f}%" if v else "0%")
    ax.set_xlabel("Packages covered at a normal courier load")
    ax.set_ylabel("Extra couriers vs perfect foresight")
    ax.legend(loc="upper left")
    _head(ax, "Better forecasts and shared floaters reach the same coverage with fewer couriers", 12)
    _save(fig, path)


def pressure(t: pd.DataFrame, path: Path):
    fig, axes = plt.subplots(1, 3, figsize=(10.4, 3.6))
    for ax, c in zip(axes, CITIES[:3]):
        g = t[t["city"] == c]
        for s, col, mk in [("Typical", NEUTRAL, "o"), ("Slack", BLUE, "s"), ("Stretched", ORANGE, "D")]:
            k = g[g["status"] == s]
            ax.scatter(k["load"], k["hours"], s=46, color=col, marker=mk, edgecolor=SURFACE, linewidth=0.8, label=s, zorder=3)
        ax.set_xlabel("Packages per courier per day")
        _head(ax, c)
    axes[0].set_ylabel("Hours per courier per day")
    h, lab = axes[0].get_legend_handles_labels()
    fig.legend(h[::-1], lab[::-1], loc="upper left", ncols=3, bbox_to_anchor=(0.04, 1.08), fontsize=9.5)
    fig.tight_layout(w_pad=1.5)
    _save(fig, path)


def retention(keep: pd.DataFrame, path: Path):
    fig, ax = plt.subplots(figsize=(8.6, 2.6))
    v = keep["after_4w"].iloc[::-1] * 100
    ax.barh(v.index, v, color=BLUE, height=0.58)
    ax.barh(v.index, 100 - v, left=v, color=NEUTRAL, height=0.58, edgecolor=SURFACE, linewidth=2)
    for i, x in enumerate(v):
        ax.text(x - 1, i, f"{x:.0f}% still working", va="center", ha="right", color=SURFACE, fontsize=9.5)
        ax.text(100.8, i, f"{100 - x:.0f}% not seen", va="center", fontsize=9.5)
    ax.set_xlim(0, 113)
    ax.set_xticks([])
    ax.grid(visible=False)
    ax.spines["bottom"].set_visible(False)
    ax.tick_params(axis="y", labelcolor=TEXT)
    _head(ax, "Regular couriers four weeks later", 12)
    _save(fig, path)
