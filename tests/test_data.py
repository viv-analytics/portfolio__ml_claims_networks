import numpy as np
import pandas as pd
from scipy.stats import ks_2samp

from partner_network.data import CLAIM_TYPES, HANDLES, true_effect
from partner_network.simulate import simulate


def test_case_study_is_complete(case):
    claims, partners = case
    assert len(claims) == 10_000 and claims["claim_id"].is_unique and len(partners) == 60
    assert claims["partner_id"].notna().equals(claims["steering_flag"] == 1)
    kind = claims["partner_id"].map(partners.set_index("partner_id")["type"]).dropna()
    assert (kind == claims.loc[kind.index, "claim_type"].astype(str).map(HANDLES)).all()


def test_python_simulation_follows_the_same_process_as_the_case_study(case):
    """The data file was drawn by the R version. Claims that were not steered do not depend on the partners."""
    old, new = case[0], simulate(seed=11, n=10_000).claims
    assert abs(old["steering_flag"].mean() - new["steering_flag"].mean()) < 0.03
    share = lambda c: pd.crosstab(c["claim_type"], c["steering_flag"], normalize="index")[1]  # noqa: E731
    assert (share(old) - share(new)).abs().max() < 0.05
    for kind in CLAIM_TYPES:
        a, b = (c[(c["claim_type"] == kind) & (c["steering_flag"] == 0)] for c in (old, new))
        assert ks_2samp(a["repair_cost"], b["repair_cost"]).pvalue > 0.001
        assert ks_2samp(a["severity_score"], b["severity_score"]).pvalue > 0.001


def test_true_effect_matches_the_simulation():
    s = simulate(seed=3, n=60_000)
    assert abs(true_effect(s.claims, s.partners)["all"] - s.truth_network) < 0.5


def test_same_seed_same_network():
    a, b = simulate(5, n=500), simulate(5, n=500)
    pd.testing.assert_frame_equal(a.claims, b.claims)
    assert np.isclose(a.truth_network, b.truth_network)
