"""Demo: which partner fits this claim?

    uv sync --extra app
    uv run streamlit run streamlit_app.py
"""

import sys
from pathlib import Path

import matplotlib.pyplot as plt
import numpy as np
import pandas as pd
import streamlit as st

sys.path.insert(0, str(Path(__file__).parent / "src"))

from partner_network import partners as pa  # noqa: E402
from partner_network.data import CLAIM_TYPES, HANDLES, load  # noqa: E402
from partner_network.plots import BLUE, GREY, chf, label  # noqa: E402
from partner_network.single import CostRange  # noqa: E402

st.set_page_config(page_title="Partner choice", layout="wide")


@st.cache_resource(show_spinner="Compare the partners")
def train():
    claims, partners = load()
    steered = claims[claims["steering_flag"] == 1]
    ranges = CostRange(0.9).fit(steered)
    days = steered.groupby("partner_id")["duration_days"].mean()
    csat = steered.groupby("partner_id")["csat_score"].mean()
    table = pa.summarise(pa.fit_partners(steered), partners)
    return ranges, table.assign(days=days, satisfaction=csat, claims=steered["partner_id"].value_counts()), sorted(partners["region"].unique())


ranges, table, regions = train()

st.title("Which partner fits this claim?")
st.caption("All claims and partners are simulated.")
left, right = st.columns([1, 2], gap="large")

with left:
    claim_type = st.selectbox("Claim", CLAIM_TYPES, index=1, format_func=label)
    vehicle = st.selectbox("Vehicle class", ["economy", "mid", "premium"], index=1, format_func=str.capitalize)
    severity = st.slider("Severity, known before the choice", 0.0, 1.0, 0.3, 0.05)
    region = st.selectbox("Region", regions, index=regions.index("Zürich"))
    near_only = st.checkbox("Only partners in this region")

options = table[table["type"] == HANDLES[claim_type]]
if near_only:
    options = options[options["region"] == region]
if options.empty:
    right.info(f"No {HANDLES[claim_type].lower()} in {region}. Clear the box to see partners in other regions.")
    st.stop()
claim = pd.DataFrame({"claim_type": claim_type, "vehicle_class": vehicle, "severity_score": severity, "partner_id": options.index})
cost = ranges.predict(claim).set_index(options.index)
options = options.join(cost.rename(columns={"low": "low_cost", "high": "high_cost"})).sort_values("typical")
best = options.iloc[0]

with right:
    a, b, c = st.columns(3)
    a.metric("Lowest expected cost", best["name"], best["region"], delta_color="off")
    b.metric("Typical cost there", chf(best["typical"]))
    c.metric("90% range", f"{best['low_cost']:,.0f} to {best['high_cost']:,.0f}".replace(",", "'"))
    top = options.head(10)[::-1]
    y = np.arange(len(top))
    fig, ax = plt.subplots(figsize=(8, 1 + 0.4 * len(top)))
    ax.hlines(y, top["low_cost"], top["high_cost"], color=BLUE, alpha=0.35, lw=6)
    ax.scatter(top["typical"], y, color=[BLUE if r == region else GREY for r in top["region"]], zorder=3, s=50)
    ax.set_yticks(y, [f"{n} · {r}" for n, r in zip(top["name"], top["region"])])
    ax.xaxis.set_major_formatter(lambda v, _: f"{v:,.0f}".replace(",", "'"))
    ax.set(xlabel="CHF, typical cost and 90% range for this claim", title="Cheapest partners, blue in the region of the claim")
    st.pyplot(fig, width="stretch")
    st.dataframe(options[["name", "region", "claims", "ratio", "cheapest_third", "days", "satisfaction"]].rename(columns={
        "name": "Partner", "region": "Region", "claims": "Claims so far", "ratio": "Cost ratio", "cheapest_third": "Chance: cheapest third",
        "days": "Mean days", "satisfaction": "Satisfaction"}).round(2), hide_index=True, width="stretch")
    st.caption("The partner with the lowest cost is not always free. The report adds limits for capacity, region, duration and satisfaction.")
