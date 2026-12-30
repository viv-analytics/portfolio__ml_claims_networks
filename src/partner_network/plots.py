"""Figures of the notebooks."""

import matplotlib.pyplot as plt
import numpy as np
import pandas as pd

from partner_network.data import CLAIM_TYPES, ROOT

FIGURES, RESULTS = ROOT / "reports" / "figures", ROOT / "reports" / "results"
INK, BLUE, ORANGE, GREY = "#27304F", "#4C5FD5", "#D96C2C", "#9AA1B5"
plt.rcParams.update({
    "figure.dpi": 110, "savefig.dpi": 150, "font.size": 11, "text.color": INK, "axes.labelcolor": INK,
    "axes.edgecolor": GREY, "axes.spines.top": False, "axes.spines.right": False, "axes.titleweight": "bold",
    "axes.titlelocation": "left", "axes.titlesize": 12, "legend.frameon": False,
})


def label(claim_type: str) -> str:
    return claim_type.replace("_", " ").capitalize()


def chf(v: float) -> str:
    return f"{'−' if v < 0 else ''}CHF {abs(v):,.0f}".replace(",", "'")


def save(fig, name: str):
    fig.tight_layout()
    fig.savefig(FIGURES / f"{name}.png", bbox_inches="tight")
    return fig


def mix(claims: pd.DataFrame):
    """Claim mix of steered and other claims, and the mean cost of each type."""
    share = pd.crosstab(claims["claim_type"], claims["steering_flag"], normalize="columns")
    cost = claims.groupby("claim_type", observed=False)["repair_cost"].mean()
    fig, axes = plt.subplots(1, 2, figsize=(10, 3.6), sharey=True)
    y = np.arange(len(share))[::-1]
    axes[0].barh(y + 0.2, share[1], 0.38, color=BLUE, label="Steered")
    axes[0].barh(y - 0.2, share[0], 0.38, color=GREY, label="Not steered")
    axes[0].set_yticks(y, [label(c) for c in share.index])
    axes[0].xaxis.set_major_formatter(lambda v, _: f"{v:.0%}")
    axes[0].set(title="Steered claims are the cheaper kind", xlabel="Share of claims")
    axes[0].legend()
    axes[1].barh(y, cost, 0.5, color=ORANGE)
    for i, v in zip(y, cost):
        axes[1].annotate(chf(v), (v, i), xytext=(4, 0), textcoords="offset points", va="center", fontsize=10)
    axes[1].set(title="Average cost per claim", xlabel="CHF", xlim=(0, cost.max() * 1.25))
    axes[1].xaxis.set_major_formatter(lambda v, _: f"{v:,.0f}".replace(",", "'"))
    return save(fig, "claim_mix")


def overlap(e, claims: pd.DataFrame):
    fig, axes = plt.subplots(1, 4, figsize=(11, 3), sharey=True)
    bins, d = np.linspace(0, 1, 31), claims["steering_flag"].to_numpy()
    for ax, kind in zip(axes, CLAIM_TYPES):
        m = (claims["claim_type"] == kind).to_numpy()
        ax.hist(e[m & (d == 0)], bins, color=ORANGE, alpha=0.6, label="Not steered")
        ax.hist(e[m & (d == 1)], bins, color=BLUE, alpha=0.6, label="Steered")
        ax.set(title=label(kind), xlabel="Probability of steering")
    axes[0].set_ylabel("Claims")
    axes[-1].legend(fontsize=9)
    return save(fig, "overlap")


def balance(before: pd.Series, after: pd.Series):
    order = before.abs().sort_values().index[-8:]
    fig, ax = plt.subplots(figsize=(8, 3.8))
    ax.scatter(before[order], range(len(order)), color=ORANGE, s=60, label="Raw")
    ax.scatter(after[order], range(len(order)), color=BLUE, s=60, label="Weighted")
    for x, style in ((0, "-"), (-0.1, ":"), (0.1, ":")):
        ax.axvline(x, color=GREY, lw=1, ls=style)
    ax.set_yticks(range(len(order)), [c.replace("_", " ") for c in order])
    ax.set(xlabel="Standardised difference, steered minus not steered", title="Weighting makes both groups comparable")
    ax.legend(loc="lower right")
    return save(fig, "balance")


def partner_ratios(t: pd.DataFrame, truth: pd.Series):
    kinds = [(k, g.sort_values("ratio", ascending=False)) for k, g in t.groupby("type", sort=False)]
    kinds.sort(key=lambda kg: len(kg[1]))
    fig, axes = plt.subplots(len(kinds), 1, figsize=(8.5, 11), sharex=True, height_ratios=[len(g) + 1 for _, g in kinds])
    for ax, (kind, g) in zip(axes, kinds):
        y = np.arange(len(g))
        ax.hlines(y, g["low"], g["high"], color=BLUE, alpha=0.5, lw=2.5)
        ax.plot(g["ratio"], y, "o", color=BLUE, ms=6, label="Estimate with 95% interval")
        ax.plot(truth[g.index], y, "D", color=ORANGE, ms=4, label="Truth in the simulation")
        ax.axvline(1, color=GREY, lw=1, ls="--")
        ax.set_yticks(y, g["name"], fontsize=9)
        ax.set_title(kind, fontsize=11)
    axes[0].legend(fontsize=9)
    axes[-1].set_xlabel("Cost relative to the average partner of the same type")
    return save(fig, "partner_ratios")


def effects(t: pd.DataFrame, truth: pd.Series):
    """Effect per claim type with both intervals."""
    fig, ax = plt.subplots(figsize=(9, 4.4))
    y = np.arange(len(t))[::-1]
    ax.hlines(y - 0.16, t["net_low"], t["net_high"], color=GREY, lw=3, label="95%, any such network")
    ax.hlines(y, t["low"], t["high"], color=BLUE, lw=3, alpha=0.6, label="95%, these partners")
    ax.plot(t["value"], y, "o", color=BLUE, ms=8)
    ax.plot(truth[t.index], y + 0.16, "D", color=ORANGE, ms=6, label="Truth in the simulation")
    ax.axvline(0, color=GREY, lw=1, ls="--")
    ax.set_yticks(y, ["All claims" if i == "all" else label(i) for i in t.index])
    ax.xaxis.set_major_formatter(lambda v, _: f"{v:.0f}%".replace("-", "−"))
    ax.set(xlabel="Effect of steering on cost", title="Clear for these partners, open for a new network")
    ax.legend(fontsize=9, loc="upper right")
    return save(fig, "steering_effect")


def scenarios(t: pd.DataFrame):
    fig, ax = plt.subplots(figsize=(8.5, 4))
    x = np.arange(len(t))
    ax.vlines(x, t["low"] / 1e3, t["high"] / 1e3, color=BLUE, lw=3, alpha=0.5)
    ax.plot(x, t["estimate"] / 1e3, "o", color=BLUE, ms=9, label="Estimate with 95% interval")
    ax.plot(x + 0.08, t["truth"] / 1e3, "D", color=ORANGE, ms=7, label="Truth in the simulation")
    ax.axhline(0, color=GREY, lw=1, ls="--")
    ax.set_xticks(x, t.index)
    ax.set(xlabel="Claims per partner", ylabel="Saving per year, thousand CHF", title="Room at the good partners decides how much a better choice saves")
    ax.legend(loc="upper left")
    return save(fig, "partner_choice")


def study(runs: pd.DataFrame, learner: str):
    r = runs[runs["learner"] == learner]
    names = list(r["scenario"].unique())[::-1]
    fig, ax = plt.subplots(figsize=(9, 4))
    boxes = ax.boxplot([(r["value"] - r["truth_network"])[r["scenario"] == n] for n in names], orientation="horizontal", widths=0.55,
                       patch_artist=True, medianprops={"color": INK}, flierprops={"ms": 3, "markeredgecolor": GREY})
    for b in boxes["boxes"]:
        b.set(facecolor="#A9B4F0", edgecolor=INK)
    ax.axvline(0, color=ORANGE, lw=1.5, ls="--")
    ax.set_yticks(range(1, len(names) + 1), names)
    ax.set(xlabel="Estimate minus truth, percentage points", title="Good overlap and no hidden factor: only then the estimate is right")
    return save(fig, "simulation_study")
