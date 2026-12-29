"""Publication plates for the five-environment time series.
Run directly to rebuild the plates from ../Data, or use reproduce.py for the
complete pipeline. All dimensions below are in millimetres at final print size.
"""
from pathlib import Path
from io import BytesIO
from PIL import Image

import matplotlib as mpl
mpl.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.lines import Line2D
from matplotlib.ticker import FuncFormatter
from matplotlib import font_manager
import pandas as pd
import numpy as np

ENVS = ["AS", "sewage", "reservoir", "marine", "spring"]
NAMES = dict(zip(ENVS, ["Activated sludge", "Sewage", "Reservoir", "Marine", "Spring"]))
INK, AX, GRID = "#283541", "#596775", "#E9EDF2"
BLUE, ORANGE, TEAL, BARS = "#00688B", "#CD5B45", "#9B7AA0", "#86B1CD"
WIDTH = 180
FONT = "Arial" if any(f.name == "Arial" for f in font_manager.fontManager.ttflist) else "DejaVu Sans"
mpl.rcParams.update({
    "font.family": FONT, "font.size": 8, "text.color": INK, "axes.labelcolor": INK,
    "axes.edgecolor": AX, "axes.linewidth": .58, "xtick.color": AX, "ytick.color": AX,
    "xtick.labelsize": 7, "ytick.labelsize": 7, "xtick.major.size": 2, "ytick.major.size": 2,
    "xtick.major.width": .55, "ytick.major.width": .55,
    "xtick.major.pad": 2.1, "ytick.major.pad": 2.1, "axes.unicode_minus": True,
    "axes.spines.top": False, "axes.spines.right": False,
    "axes.axisbelow": True, "axes.labelsize": 8, "legend.frameon": False,
    "figure.facecolor": "white", "savefig.facecolor": "white", "savefig.bbox": None,
    "pdf.fonttype": 42, "ps.fonttype": 42, "svg.fonttype": "none",
    "svg.hashsalt": "ds-ads-time-course", "pdf.use14corefonts": False,
    "lines.solid_capstyle": "round", "lines.dash_capstyle": "butt",
})


class Plate:
    """Top-left origin. Use fixed physical sizes to avoid automatic layout shifts."""
    def __init__(self, height):
        self.h = height
        self.fig = plt.figure(figsize=(WIDTH / 25.4, height / 25.4), dpi=120)

    def ax(self, x, y, w, h):
        return self.fig.add_axes([x / WIDTH, 1 - (y + h) / self.h, w / WIDTH, h / self.h])

    def label(self, x, y, s, size=8, bold=False, ha="center", **kw):
        return self.fig.text(x / WIDTH, 1 - y / self.h, s, size=size, ha=ha, va="center",
                             weight="bold" if bold else "normal", **kw)

    def panel(self, letter, y):
        self.label(1.2, y, letter, 12, True, "left")

    def key(self, y, handles):
        self.fig.legend(handles=handles, loc="center",
                        bbox_to_anchor=(.535, 1-y/self.h), ncol=len(handles),
                        handlelength=2.1, columnspacing=2, handletextpad=.6,
                        borderaxespad=0, borderpad=0, prop={"size": 8})

    def export(self, directory, stem, formats):
        for ext in formats:
            opts = {}
            if ext == "tif":
                # Convert the white canvas to 24-bit RGB, without a transparency channel.
                with BytesIO() as buf:
                    self.fig.savefig(buf, format="png", dpi=600)
                    buf.seek(0)
                    with Image.open(buf) as im:
                        im.convert("RGB").save(directory / (stem + ".tif"), dpi=(600, 600),
                                               compression="tiff_lzw")
                continue
            if ext == "png":
                opts = dict(dpi=350)
            if ext in ["pdf", "svg"]:
                opts = dict(metadata={"Creator": "DS and ADS time-series analysis"})
            self.fig.savefig(directory / (stem + "." + ext), **opts)
        plt.close(self.fig)


def fmt(v):
    return f"{v:.3f}".replace("-", "−")


def linekey(label, color, marker=None, style="-", lw=1.1):
    return Line2D([], [], color=color, lw=lw, ls=style, marker=marker,
                  ms=4, mew=.4, mec="white", label=label)


def time_key():
    return [linekey("DS", BLUE, "o"), linekey("ADS", ORANGE, "s"),
            linekey("Gap > 60 days", AX, style=(0, (3, 2)), lw=.85)]


def panel_a(p, raw):
    """Original Fig. 7. No jitter, interpolation or removal of zero TPM."""
    p.panel("A", 4.0)
    for i, env in enumerate(ENVS):
        g = raw[raw.Environment == env]
        left, w = 14.7 + 33.3*i, 29.1
        p.label(left + w/2, 3.6, NAMES[env], 8.3, True)
        p.label(left + w/2, 7.55, f"n = {len(g)}", 7.3)
        ax = p.ax(left, 10.3, w, 24.7)
        ax.set(xlim=(-.87, 14.45), ylim=(-.92, 14.55), xticks=[0, 4, 8, 12], yticks=[0, 4, 8, 12])
        ax.grid(color=GRID, lw=.38)
        if i:
            ax.tick_params(labelleft=False)
        zeros = (g.DS_val == 0) & (g.ADS_val == 0)
        ax.scatter(g.log_DS[~zeros], g.log_ADS[~zeros], s=9, alpha=.60,
                   color=BLUE, edgecolors="white", linewidths=.24, zorder=3)
        if zeros.any():
            ax.scatter([0], [0], s=11, color=BLUE, edgecolor="white", linewidth=.3, zorder=4)
        if zeros.sum() > 1:
            ax.annotate("×" + str(zeros.sum()), (0, 0), xytext=(3, 2.5),
                        textcoords="offset points", fontsize=7, ha="left", va="bottom")
    p.label(4, 22.5, "ln(1 + ADS TPM)", rotation=90)
    p.label(95.8, 42, "ln(1 + DS TPM)")


def panel_b(p, exact, dist):
    """Original Fig. 6. Histograms show all k! values, including the identity."""
    p.panel("B", 48.7)
    p.key(48.7, [linekey("Designated pairs", ORANGE, lw=1.35),
                 linekey("Mean over all assignments", AX, style=(0, (3, 2)), lw=1.05)])
    envs = [e for e in ENVS if pd.notna(exact.loc[e, "p_exact"])]
    if len(envs) != 4:
        raise ValueError("Panel B requires the four testable environments.")
    for i, env in enumerate(envs):
        row = exact.loc[env]
        t = dist.loc[dist.environment == env, "T"].to_numpy()
        assert len(t) == int(row.n_assignments)
        left, width = 14.7 + 41.8*i, 36.9
        p.label(left + width/2, 54.6, NAMES[env], 8.3, True)
        p.label(left + width/2, 59.1, f"T = {fmt(row.T_obs)}     q = {fmt(row.q_bh)}", 7.35)
        ax = p.ax(left, 62.2, width, 22.35)
        # Equal axis span and bin width for the three well-sampled permutation spaces.
        # Spring has 24 assignments. A wider bin and its own y-scale aid visibility.
        start, step, end = (-.4, .02, .3) if i < 2 else (-.2, .02, .5)
        if env == "spring":
            start, step, end = -.1, .04, .6
        edges = np.round(np.linspace(start, end, round((end-start)/step)+1), 8)
        counts, _ = np.histogram(t, bins=edges)
        assert counts.sum() == len(t)
        freq = counts*100/len(t)
        ax.bar(edges[:-1], freq, width=step, align="edge", facecolor=BARS, lw=.26,
               edgecolor="white", zorder=2)
        ax.set_xlim(start, end)
        ticks = [-.4, -.2, 0, .2] if i < 2 else [-.2, 0, .2, .4]
        if env == "spring":
            ticks = [0, .2, .4, .6]
        ax.set_xticks(ticks, [f"{v:g}".replace("-", "−") for v in ticks])
        if env != "spring":
            ax.set_ylim(0, 12.8)
            ax.set_yticks([0, 4, 8, 12])
            if i > 0:
                ax.tick_params(labelleft=False)
        else:
            ax.set_ylim(0, 32)
            ax.set_yticks([0, 10, 20, 30])
        assert freq.max() < ax.get_ylim()[1]
        ax.grid(axis="y", color=GRID, lw=.4)
        ax.axvline(row.T_obs, color=ORANGE, lw=1.3, zorder=4)
        ax.axvline(row.null_mean, color=AX, lw=.95, ls=(0, (2.8, 2.1)), zorder=5)
    p.label(4, 73.3, "Assignments (%)", rotation=90)
    p.label(95.8, 91.5, "Mean signed Spearman ρ across pairs (T)")


def series_axis(ax, d, z, env, large=False):
    """Keep actual date spacing. Connecting lines indicate gaps only."""
    t = d.date
    for side, marker, color in [("DS", "o", BLUE), ("ADS", "s", ORANGE)]:
        y = d[side + ("_z" if z else "_mean")]
        for j in range(1, len(t)):
            gap = d.gap_days.iloc[j] > 60
            ax.plot(t.iloc[j-1:j+1], y.iloc[j-1:j+1], color=color,
                    lw=(.85 if gap else 1.05) if large else (.65 if gap else .8),
                    ls=(0, (3, 2)) if gap else "-", alpha=.85 if gap else 1, zorder=2)
        ax.plot(t, y, ls="none", marker=marker, mfc=color, mec="white",
                ms=(3.9 if large else 2.9) if side == "DS" else (3.55 if large else 2.55),
                mew=.35 if large else .28, zorder=3)
    span = t.iloc[-1] - t.iloc[0]
    ax.set_xlim(t.iloc[0] - .026*span, t.iloc[-1] + .026*span)
    if z:
        limits = {"AS": (-1.12, 1.12), "sewage": (-1.12, 1.55),
                  "reservoir": (-1.12, 1.12), "marine": (-.75, 4.65),
                  "spring": (-1.12, 1.12)}
        ax.set_ylim(*limits[env])
        ax.set_yticks([0, 2, 4] if env == "marine" else [-1, 0, 1])
        ax.axhline(0, lw=.48, color="#8899A2", zorder=1)
    else:
        ticks = {"AS": [0, 20000, 40000, 60000], "sewage": [0, 20000, 40000, 60000],
                 "reservoir": [0, 30000, 60000, 90000], "marine": [0, 250000, 500000, 750000],
                 "spring": [0, 70000, 140000, 210000]}[env]
        ax.set_yticks(ticks)
        ax.set_ylim(-.045*ticks[-1], max(max(d.DS_mean), max(d.ADS_mean), ticks[-1])*1.1)
        ax.yaxis.set_major_formatter(FuncFormatter(lambda x, pos: f"{x:,.0f}"))
    ax.grid(axis="y", lw=.4, color=GRID)
    
    months = "Jan Feb Mar Apr May Jun Jul Aug Sep Oct Nov Dec".split()
    if large:
        loc = {"AS": ["2014-01", "2015-01", "2016-01", "2017-01"],
               "sewage": ["2019-06", "2019-10", "2020-02", "2020-06"],
               "reservoir": ["2013-06", "2013-10", "2014-02", "2014-06"],
               "marine": ["2003-06", "2003-10", "2004-02", "2004-06"],
               "spring": ["2017-01", "2018-01", "2019-01"]}[env]
    else:
        loc = {"AS": ["2015-01", "2017-01"], "sewage": ["2019-09", "2020-03"],
               "reservoir": ["2013-12"], "marine": ["2004-01"], "spring": ["2018-01"]}[env]
    times = [t.iloc[0]] + [pd.Timestamp(s) for s in loc] + [t.iloc[-1]]
    ax.set_xticks(times, [f"{months[x.month-1]} {x.year}" for x in times],
                  fontsize=7.6 if large else 7)
    ax.get_xticklabels()[0].set_ha("left")
    ax.get_xticklabels()[-1].set_ha("right")


def panel_c(p, series, corr):
    """Original Fig. 2. Wider panels for clustered activated-sludge and sewage dates."""
    p.panel("C", 98.1)
    p.key(98.1, time_key())
    grid = [(14.7, 108.6, 75.5), (101.5, 108.6, 75.5), (14.7, 139.8, 47.5),
            (72.1, 139.8, 47.5), (129.5, 139.8, 47.5)]
    for env, (left, top, width) in zip(ENVS, grid):
        d = series.loc[series.environment == env]
        r = corr.loc[(env, "z"), "rho"]
        p.label(left, top-3.35, NAMES[env], 8.3, True, "left")
        p.label(left+width, top-3.35, f"ρ = {fmt(r)}", 7.65, False, "right")
        series_axis(p.ax(left, top, width, 19.6), d, True, env)
    p.label(4, 133.7, "Mean Z score", rotation=90)


def panel_d(p, fits):
    """Original Fig. 10. All rows are estimates of one common day-zero slope."""
    p.panel("D", 169.2)
    header = 169.2
    rows = ["log1p_primary"] + ["omit_" + e for e in ENVS] + ["omit_max_residual"]
    labels = ["All records", "Omit activated sludge", "Omit sewage", "Omit reservoir",
              "Omit marine", "Omit spring", "Omit largest residual"]
    vals = fits.set_index("model").loc[rows]
    p.label(14.7, header, "Model fit", 8.4, True, "left")
    p.label(56, header, "n", 8.4, True, "right")
    p.label(176.8, header, "Slope (95% CI)", 8.4, True, "right")
    top, step = 172.4, 5.15
    ax = p.ax(62.2, top, 73.7, 7*step)
    ax.set(xlim=(0, .60), ylim=(6.5, -.5))
    ax.set_xticks(np.arange(0, .61, .1), ["0"]+[f"0.{i}" for i in range(1, 7)])
    ax.set_yticks([])
    ax.grid(axis="x", color=GRID, lw=.4)
    ax.axvline(vals.slope_day0.iloc[0], color=AX, lw=.8, ls=(0, (2.8, 2.2)))
    for i, (_, row) in enumerate(vals.iterrows()):
        y = top+(i+.5)*step
        color = BLUE if i == 0 else (ORANGE if i == len(vals)-1 else TEAL)
        p.label(14.7, y, labels[i], 8, i == 0, "left")
        p.label(56, y, str(row.n), 8, i == 0, "right")
        p.label(176.8, y, f"{fmt(row.slope_day0)} ({fmt(row.lo)}–{fmt(row.hi)})", 8,
                i == 0, "right")
        ax.plot([row.lo, row.hi], [i, i], lw=1.25, color=color, solid_capstyle="butt")
        ax.plot(row.slope_day0, i, "D" if i == 0 else "o", ms=4.9, mew=.5,
                color=color, mec="white")
    p.label(99, 215.4, "DS slope at day 0")


def supplement_raw(series, corr):
    """Original Fig. 1. Raw date means, in TPM, with independent y-axis scales."""
    p = Plate(205)
    p.key(5.3, time_key())
    for i, env in enumerate(ENVS):
        top, left, w = 17.7+i*38.1, 24.8, 151.8
        d = series.loc[series.environment == env]
        r = corr.loc[(env, "mean"), "rho"]
        p.panel("ABCDE"[i], top-4.2)
        p.label(left, top-4.2, NAMES[env], 9.4, True, "left")
        p.label(left+w, top-4.2, f"n = {len(d)}      ρ = {fmt(r)}", 8.5, False, "right")
        ax = p.ax(left, top, w, 25.9)
        ax.tick_params(axis="y", labelsize=7.8)
        series_axis(ax, d, False, env, large=True)
    p.label(8.5, 107, "Mean abundance (TPM)", 9, rotation=90)
    p.label(100.7, 202, "Sampling date", 9)
    return p


def supplement_scatter(series, corr):
    """Original Fig. 3. Mean Z-score pairs. Count dates at identical coordinates."""
    p = Plate(120)
    grid = [(15.5, 12), (74, 12), (132.5, 12), (44.75, 68.5), (103.25, 68.5)]
    for i, (env, (x, y)) in enumerate(zip(ENVS, grid)):
        d = series.loc[series.environment == env]
        rho = corr.loc[(env, "z"), "rho"]
        p.label(x-7.8, y-7.7, "ABCDE"[i], 11, True, "left")
        p.label(x+21.4, y-7.8, NAMES[env], 9.3, True)
        p.label(x+21.4, y-3.25, f"n = {len(d)}      ρ = {fmt(rho)}", 8)
        ax = p.ax(x, y, 42.8, 39)
        if env == "marine":
            ax.set(xlim=(-.87, 3.94), ylim=(-1.17, 4.78), xticks=[0, 1, 2, 3], yticks=[0, 1, 2, 3, 4])
        else:
            ax.set(xlim=(-1.12, 1.12), ylim=(-1.12, 1.53 if env == "sewage" else 1.12),
                   xticks=[-1, -.5, 0, .5, 1],
                   yticks=[-1, -.5, 0, .5, 1] + ([1.5] if env == "sewage" else []))
        ax.grid(color=GRID, lw=.4)
        ax.axhline(0, color="#8596A3", lw=.65)
        ax.axvline(0, color="#8596A3", lw=.65)
        counts = d.groupby(["DS_z", "ADS_z"]).size()
        for (u, v), count in counts.items():
            ax.scatter([u], [v], s=22, linewidth=.45, edgecolor="white", color=BLUE, alpha=.88, zorder=3)
            if count > 1:
                offset = (5, -4) if env == "reservoir" else (0, -9)
                ax.annotate(f"×{count}", (u, v), xytext=offset, textcoords="offset points", fontsize=8,
                            ha="center" if env == "marine" else "left")
        ax.tick_params(labelsize=7.5)
    p.label(4.2, 60, "Mean ADS Z score", 9, rotation=90)
    p.label(95.4, 116.1, "Mean DS Z score", 9)
    return p


def render(source, dest, formats):
    raw = pd.read_csv(source / "02_model_input.csv")
    fits = pd.read_csv(source / "04_comparison.csv")
    series = pd.read_csv(source / "05_series.csv", parse_dates=["date"])
    corr = pd.read_csv(source / "06_correlations.csv").set_index(["environment", "metric"])
    exact = pd.read_csv(source / "08_exact.csv").set_index("environment")
    dist = pd.read_csv(source / "09_assignments.csv.gz", usecols=["environment", "T"])
    dest.mkdir(exist_ok=True, parents=True)
    main = Plate(219)
    panel_a(main, raw)
    panel_b(main, exact, dist)
    panel_c(main, series, corr)
    panel_d(main, fits)
    main.export(dest, "Main_Figure", formats)
    supplement_raw(series, corr).export(dest, "Supplementary_Figure_S1", formats)
    supplement_scatter(series, corr).export(dest, "Supplementary_Figure_S2", formats)


if __name__ == "__main__":
    root = Path(__file__).resolve().parents[1]
    render(root / "Data", root / "Figures", ["pdf", "svg", "tif", "png"])
