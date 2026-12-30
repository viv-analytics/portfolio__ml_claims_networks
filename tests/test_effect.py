import numpy as np
import pandas as pd
import pytest
import statsmodels.api as sm
import statsmodels.formula.api as smf

from partner_network import effect as ef
from partner_network.data import CLAIM_TYPES, design


@pytest.mark.parametrize("learner", ["GLM", "Boosted trees"])
def test_effect_is_recovered(sim, learner):
    c = sim.claims
    r = ef.relative_effect(c["repair_cost"], c["steering_flag"], c["partner_id"],
                           ef.cross_fit(design(c), c["repair_cost"], c["steering_flag"], learner, repeats=2))
    assert abs(ef.raw_gap(c["repair_cost"], c["steering_flag"]) - sim.truth_network) > 20
    assert abs(r["value"] - sim.truth_network) < 2.5
    assert r["net_low"] < r["low"] < r["value"] < r["high"] < r["net_high"]


# Results of the R version: Gamma GLM and logistic regression without sample splitting
R_VERSION = {
    "all": (-5.97370, -7.24105, -4.70636, -12.82341, 0.87600),
    "glass": (-15.85940, -16.97085, -14.74795, -24.27804, -7.44075),
    "body": (-8.59122, -9.54118, -7.64127, -13.95954, -3.22290),
    "engine": (-5.65534, -7.10632, -4.20436, -11.45088, 0.14020),
    "total_loss": (-3.52934, -6.12542, -0.93326, -19.19493, 12.13626),
}


@pytest.mark.parametrize("part", ["all", *CLAIM_TYPES])
def test_formulas_reproduce_the_r_version(case, part):
    c = case[0].assign(claim_type=case[0]["claim_type"].astype(str))
    e = smf.logit("steering_flag ~ claim_type + vehicle_class + severity_score + region + vehicle_age", c).fit(disp=0).predict(c)
    c = c if part == "all" else c[c["claim_type"] == part]
    terms = ["vehicle_class", "severity_score", "region", "steering_flag"] + ["claim_type"] * (part == "all")
    glm = smf.glm("repair_cost ~ " + " + ".join(terms), c, family=sm.families.Gamma(sm.families.links.Log())).fit(tol=1e-12)
    arm = lambda a: glm.predict(c.assign(steering_flag=a)).to_numpy()[None]  # noqa: E731
    r = ef.relative_effect(c["repair_cost"], c["steering_flag"], c["partner_id"], ef.Nuisance(arm(0), arm(1), e[c.index].to_numpy()[None]))
    np.testing.assert_allclose([r[k] for k in ("value", "low", "high", "net_low", "net_high")], R_VERSION[part], atol=1e-3)


def test_cluster_error_equals_claim_error_if_every_partner_has_one_claim():
    x = np.random.default_rng(1).normal(size=400)
    x -= x.mean()
    se, groups = ef.cluster_se(x, pd.Series([f"P{i}" for i in range(400)]))
    assert groups == 400 and np.isclose(se, x.std(ddof=1) / 20)


def test_claims_that_move_together_widen_the_interval():
    rng = np.random.default_rng(2)
    partner = np.repeat(np.arange(20), 50)
    x = rng.normal(size=20)[partner] + rng.normal(0, 0.2, 1000)
    x -= x.mean()
    assert ef.cluster_se(x, pd.Series(partner.astype(str)))[0] > 3 * x.std() / np.sqrt(1000)


def test_factor_of_robustness_strength_removes_the_estimate(case):
    """Closed form of the bias in Cinelli and Hazlett (2020)."""
    r, bench = ef.robustness(case[0])
    bias = r["se"] * np.sqrt(r["df"]) * np.sqrt(r["rv"] ** 2 / (1 - r["rv"]))
    assert np.isclose(bias, abs(r["estimate"])) and np.isclose(r["rv"], 0.2457742, atol=1e-6)
    assert bench["cost"].idxmax() == "claim_type"
