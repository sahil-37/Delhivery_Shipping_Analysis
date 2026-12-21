"""Report figures (PNG, light background)."""

from __future__ import annotations

from pathlib import Path

import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt  # noqa: E402
import numpy as np  # noqa: E402
import pandas as pd  # noqa: E402

from .drivers import OUTCOMES  # noqa: E402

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


def _title(ax, text):
    ax.set_title(text, loc="left", fontsize=12.5, fontweight="bold", pad=12)


def time_budget(tb: pd.DataFrame, path: Path):
    color = {"Routing estimate": NEUTRAL, "Driving over the estimate": BLUE}
    d = tb.iloc[::-1]
    fig, ax = plt.subplots(figsize=(8.6, 3.5))
    ax.barh(d["part"], d["hours"] / 1000, color=[color.get(p, ORANGE) for p in d["part"]], height=0.62)
    for i, (h, s) in enumerate(zip(d["hours"], d["share_pct"])):
        ax.text(h / 1000 + 0.6, i, f"{h / 1000:.1f}k h  ({s:.0f}%)", va="center", fontsize=9.5)
    ax.set_xlim(0, d["hours"].max() / 1000 * 1.22)
    ax.set_xlabel("Thousand trip-hours, 12 Sep to 3 Oct 2018")
    ax.grid(axis="y", visible=False)
    ax.tick_params(axis="y", labelcolor=TEXT)
    _title(ax, "Waiting costs about as much time as slow driving")
    _save(fig, path)


def ratio_distribution(trips: pd.DataFrame, path: Path):
    fig, ax = plt.subplots(figsize=(8.6, 3.6))
    bins = np.arange(0.5, 6.05, 0.1)
    for k, c, name in [("FTL", BLUE, "Full truckload"), ("Carting", ORANGE, "Carting")]:
        r = trips.loc[trips["route_type"] == k, "ratio"]
        h, _ = np.histogram(r, bins)
        ax.stairs(h / len(r) * 100, bins, color=c, linewidth=2, label=f"{name} (median {r.median():.2f}x)")
    ax.axvline(1, color=TEXT_2, linewidth=1)
    ax.text(1.04, ax.get_ylim()[1] * 0.96, "on estimate", color=TEXT_2, fontsize=9, va="top")
    ax.set_xlim(0.5, 6)
    ax.set_xticks(range(1, 7), [f"{i}x" for i in range(1, 7)])
    ax.yaxis.set_major_formatter(lambda v, _: f"{v:.0f}%")
    ax.set_xlabel(f"Actual driving time / estimate  ({(trips['ratio'] > 6).mean() * 100:.1f}% of trips are beyond 6x)")
    ax.set_ylabel("Share of trips")
    ax.legend(loc="upper right")
    _title(ax, "A typical trip takes twice the routing estimate")
    _save(fig, path)


def variance_shares(shares: pd.DataFrame, path: Path):
    parts = [("fixed", "Leg features\n(length, route type, hour, region, hub type)", BLUE),
             ("place", "Specific hubs and corridor", ORANGE), ("residual", "Unexplained", NEUTRAL)]
    s = shares.set_index("outcome").assign(place=lambda d: d["origin"] + d["dest"] + d["corridor"])
    fig, ax = plt.subplots(figsize=(8.6, 3.1))
    y = np.arange(len(OUTCOMES))[::-1]
    left = np.zeros(len(y))
    for key, label, c in parts:
        v = s.loc[list(OUTCOMES), key].to_numpy() * 100
        ax.barh(y, v, left=left, color=c, height=0.58, edgecolor=SURFACE, linewidth=2, label=label)
        for yi, l0, vi in zip(y, left, v):
            ax.text(l0 + vi / 2, yi, f"{vi:.0f}%", ha="center", va="center", fontsize=10, color=TEXT,
                    bbox={"facecolor": SURFACE, "edgecolor": "none", "pad": 1.6, "boxstyle": "round,pad=0.2"})
        left += v
    ax.set_yticks(y, list(OUTCOMES.values()))
    ax.tick_params(axis="y", labelcolor=TEXT)
    ax.set_xlim(0, 100)
    ax.xaxis.set_major_formatter(lambda v, _: f"{v:.0f}%")
    ax.set_xlabel("Share of variation between legs (log scale)")
    ax.grid(visible=False)
    ax.legend(loc="upper left", bbox_to_anchor=(0, -0.24), ncols=3, fontsize=9)
    _title(ax, "Place explains driving time best; leg features explain departures best")
    _save(fig, path)


def _short(name: str) -> str:
    return " to ".join(p.split(" (")[0].replace("_", " ") for p in name.split(" to "))


def flagged_places(tables: dict[str, pd.DataFrame], path: Path, n: int = 6):
    fig, axes = plt.subplots(3, 1, figsize=(8.6, 7.2))
    heads = {"wait_before": "Origin hubs: waiting before departure",
             "wait_after": "Destination hubs: waiting after arrival",
             "drive": "Corridors: driving time"}
    for ax, (o, head) in zip(axes, heads.items()):
        t = tables[o]
        t = t[t["flagged"] & (t["legs_test"] >= 5)].head(n).iloc[::-1]
        y = np.arange(len(t))
        ax.hlines(y, t["worse_lo"], t["worse_hi"], color=BLUE, linewidth=2)
        ax.plot(t["worse_pct"], y, "o", color=BLUE, markersize=8, markeredgecolor=SURFACE,
                label="Estimate from training weeks, with 90% interval")
        ax.plot(t["test_worse_pct"], y, "D", color=ORANGE, markersize=7, markeredgecolor=SURFACE,
                label="Seen in the held-out week")
        ax.axvline(0, color=TEXT_2, linewidth=1)
        ax.set_yticks(y, [f"{_short(m)}" for m in t["name"]], fontsize=9)
        ax.tick_params(axis="y", labelcolor=TEXT)
        ax.xaxis.set_major_formatter(lambda v, _: f"{v:+.0f}%" if v else "0%")
        ax.grid(axis="y", visible=False)
        ax.set_ylim(-0.6, len(t) - 0.4)
        ax.set_title(head, loc="left", fontsize=11, fontweight="bold")
    axes[-1].set_xlabel("Time compared with similar legs elsewhere (0% = typical)")
    axes[0].legend(loc="lower left", bbox_to_anchor=(-0.02, 1.15), ncols=2, fontsize=9)
    fig.tight_layout(h_pad=1.6)
    _save(fig, path)


def forecast(scores: pd.DataFrame, path: Path):
    fig, axes = plt.subplots(1, 2, figsize=(10.4, 3.1), sharey=True)
    names = list(scores.loc[scores["outcome"] == "drive", "model"])[::-1]
    for ax, o, head in [(axes[0], "drive", "Driving time"), (axes[1], "elapsed", "Whole leg, including waiting")]:
        s = scores[scores["outcome"] == o].set_index("model")["mae_min"].reindex(names)
        ax.barh(names, s.fillna(0), color=BLUE, height=0.6)
        for i, v in enumerate(s):
            ax.text((0 if np.isnan(v) else v) + s.max() * 0.015, i,
                    "not applicable (drive time only)" if np.isnan(v) else f"{v:.0f} min",
                    va="center", fontsize=9.5, color=TEXT_2 if np.isnan(v) else TEXT)
        ax.set_xlim(0, s.max() * 1.16)
        ax.grid(axis="y", visible=False)
        ax.tick_params(axis="y", labelcolor=TEXT)
        ax.set_title(head, loc="left", fontsize=11, fontweight="bold")
        ax.set_xlabel("Average error on the held-out week")
    fig.tight_layout(w_pad=2)
    _save(fig, path)


def residuals(fits: dict, path: Path):
    from scipy import stats
    fig, axes = plt.subplots(1, 3, figsize=(10.4, 3.4))
    for ax, (o, name) in zip(axes, OUTCOMES.items()):
        (q, r), _ = stats.probplot(fits[o].residuals / fits[o].residuals.std())
        step = np.unique(np.r_[np.arange(0, 100), np.arange(100, len(q) - 100, 50), np.arange(len(q) - 100, len(q))])
        ax.plot(q[step], r[step], ".", color=BLUE, markersize=4)
        ax.plot([-4, 4], [-4, 4], color=TEXT_2, linewidth=1)
        ax.set_title(name, loc="left", fontsize=11, fontweight="bold")
        ax.set_xlabel("Expected if normal")
    axes[0].set_ylabel("Observed (standardised residual)")
    fig.tight_layout()
    _save(fig, path)
