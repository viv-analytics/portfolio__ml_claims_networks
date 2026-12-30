import numpy as np
import pandas as pd
import pytest

from partner_network import assignment as asg
from partner_network import partners as pa
from partner_network.data import HANDLES
from partner_network.single import CostRange


@pytest.fixture(scope="module")
def setup(sim):
    c = sim.claims[sim.claims["steering_flag"] == 1]
    model = pa.fit_partners(c)
    cells = c.groupby(["claim_type", "region"], observed=True).agg(n=("repair_cost", "size"), base_cost=("repair_cost", "mean")).reset_index()
    speed = pa.fit_partners(c, "duration_days").effect
    csat = pa.fit_partners(c, "csat_score", log_scale=False).effect
    return c, sim.partners, model, cells, speed, csat


def test_partner_effects_are_recovered(setup):
    _, partners, model, *_ = setup
    t = pa.summarise(model, partners)
    level = np.log(partners.set_index("partner_id")["true_cost_factor"][t.index])
    truth = np.exp(level - level.groupby(t["type"]).transform("mean"))
    assert (t["ratio"] - truth).abs().max() < 0.1
    assert truth.between(t["low"], t["high"]).mean() > 0.8
    garages = t[t["type"] == "Garage"]
    assert garages.loc[truth[garages.index].idxmin(), "cheapest_third"] > 0.95
    assert garages.loc[truth[garages.index].idxmax(), "cheapest_third"] < 0.05


def test_partner_model_reproduces_lme4(case):
    """Variance components of the R version (lme4, REML) on the same claims."""
    claims, _ = case
    m = pa.fit_partners(claims[claims["steering_flag"] == 1])
    assert np.isclose(m.spread**2, 0.024738159, rtol=0.003) and np.isclose(m.noise**2, 0.014673337, rtol=1e-3)
    assert np.isclose(m.effect.mean(), 0, atol=1e-3)


def test_region_preference_is_recovered(setup):
    c, partners, *_ = setup
    weight, prob = asg.region_preference(c, partners)
    assert abs(weight - 3) < 0.5
    np.testing.assert_allclose(prob.sum(1), 1)


@pytest.mark.parametrize("capacity", [1.0, 1.25])
def test_assignment_respects_every_limit(setup, capacity):
    c, partners, model, cells, speed, csat = setup
    share = asg.assign(cells, partners, c, model.effect, speed, csat, capacity)
    np.testing.assert_allclose(share.sum(1), 1, atol=1e-6)
    ids, kind = partners["partner_id"].to_numpy(), partners["type"].to_numpy()
    new = share * cells["n"].to_numpy()[:, None]
    old = c["partner_id"].value_counts().reindex(ids, fill_value=0).to_numpy()
    assert (new.sum(0) <= capacity * old + 1e-6).all()
    for i, t in enumerate(cells["claim_type"].astype(str)):
        assert new[i, kind != HANDLES[t]].sum() == 0
    home = partners.set_index("partner_id")["region"]
    near = cells["region"].to_numpy()[:, None] == partners["region"].to_numpy()
    for t in HANDLES:
        rows, now = (cells["claim_type"] == t).to_numpy(), c[c["claim_type"] == t]
        assert (new * near)[rows].sum() >= (now["region"].to_numpy() == home[now["partner_id"]].to_numpy()).sum() - 1e-3
        assert new[rows].sum(0) @ speed[ids].to_numpy() <= speed[now["partner_id"]].sum() + 1e-3
        assert new[rows].sum(0) @ csat[ids].to_numpy() >= csat[now["partner_id"]].sum() - 1e-3


def test_more_room_never_costs_more(setup):
    c, partners, model, cells, speed, csat = setup
    price = np.exp(model.effect[partners["partner_id"]]).to_numpy()
    totals = [(cells["n"] * cells["base_cost"]).to_numpy() @ asg.assign(cells, partners, c, model.effect, speed, csat, k) @ price
              for k in (1, 1.25, 1.5, 2)]
    assert (np.diff(totals) <= 1e-6).all()


def test_value_of_todays_rule_is_zero(setup):
    """If the new rule equals the old one, there is nothing to save."""
    c, partners, model, *_ = setup
    _, prob = asg.region_preference(c, partners)
    base = np.exp(model.average_partner(c) + model.noise**2 / 2)
    v = asg.policy_value(c, partners, prob, np.arange(len(c)), prob, base, model.effect)
    assert abs(v["saving"]) < 3 * v["se"] and np.isclose(v["max_weight"], 1)


def test_cost_range_covers_new_claims_of_every_type(setup):
    c, *_ = setup
    new = np.random.default_rng(0).random(len(c)) < 0.4
    r = CostRange(0.9).fit(c[~new]).predict(c[new])
    inside = c.loc[new, "repair_cost"].between(r["low"], r["high"])
    assert abs(inside.mean() - 0.9) < 0.04
    assert inside.groupby(c.loc[new, "claim_type"].astype(str)).mean().min() > 0.78


def test_unknown_partner_counts_as_average(setup):
    c, *_ = setup
    r = CostRange(0.9).fit(c)
    one = pd.DataFrame({"claim_type": ["body"], "vehicle_class": ["mid"], "severity_score": [0.3], "partner_id": ["new"]})
    assert np.isclose(r.log_cost(one)[0], r.model.average_partner(one)[0])
