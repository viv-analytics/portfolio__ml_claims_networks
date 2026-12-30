"""Simulated claims with known effects.

Steered claims are not a random sample: glass and severe claims are steered more often. A steered claim
costs `STEERING_FACTOR` times the cost level of its partner.
"""

from dataclasses import dataclass

import numpy as np
import pandas as pd
from scipy.special import expit, logit

from partner_network.data import CLAIM_TYPES, HANDLES, STEERING_FACTOR

REGIONS = ["Zürich", "Bern", "Basel", "Luzern", "St.Gallen", "Genf", "Lausanne", "Tessin"]
REGION_SHARE = [0.25, 0.15, 0.12, 0.10, 0.10, 0.10, 0.10, 0.08]
TYPE_SHARE = [0.30, 0.40, 0.20, 0.10]
BASE_COST = {"glass": 500, "body": 3400, "engine": 4500, "total_loss": 20000}
BASE_DAYS = {"glass": 3, "body": 12, "engine": 20, "total_loss": 35}
STEERED = {"glass": 0.75, "body": 0.60, "engine": 0.50, "total_loss": 0.30}
VEHICLE = {"economy": 0.75, "mid": 1.00, "premium": 1.55}
PARTNERS = {"Glass shop": 10, "Garage": 25, "Assessor": 10}
SAME_REGION = 3  # a partner in the region of the claim is three times as likely


@dataclass
class Portfolio:
    claims: pd.DataFrame
    partners: pd.DataFrame
    truth_network: float  # effect in % with these partners
    truth_any: float  # effect in % with partners of average cost


def simulate(seed: int, n: int = 5000, n_partners: int = 45, hidden: float = 0.0, overlap: float = 1.0) -> Portfolio:
    """Draw a network and its claims.

    hidden   an unrecorded factor changes cost by this share per standard deviation and makes steering less likely
    overlap  1 as in the case study, larger values separate steered and other claims more
    """
    rng = np.random.default_rng(seed)
    size = {t: max(round(n_partners * k / 45), 2) for t, k in PARTNERS.items()}
    level = lambda sd: np.clip(rng.normal(1, sd, sum(size.values())), 0.55, 1.45)  # noqa: E731
    p = pd.DataFrame({
        "partner_id": [f"P{i:03d}" for i in range(1, sum(size.values()) + 1)],
        "type": np.repeat(list(size), list(size.values())),
        "region": rng.choice(REGIONS, sum(size.values()), p=REGION_SHARE),
        "true_cost_factor": level(0.18), "true_speed_factor": level(0.20), "true_quality_factor": level(0.15),
    })
    p["name"] = p["type"] + " " + p["partner_id"].str[1:]

    d = pd.DataFrame({
        "claim_id": [f"C{i:06d}" for i in range(1, n + 1)],
        "date": pd.Timestamp("2021-01-01") + pd.to_timedelta(rng.integers(0, 1461, n), unit="D"),
        "claim_type": pd.Categorical(rng.choice(CLAIM_TYPES, n, p=TYPE_SHARE), CLAIM_TYPES),
        "vehicle_class": rng.choice(list(VEHICLE), n, p=[0.40, 0.45, 0.15]),
        "vehicle_age": np.maximum(0, rng.normal(5, 3.5, n)).round(1),
        "region": rng.choice(REGIONS, n, p=REGION_SHARE),
        "severity_score": np.clip(rng.beta(2, 5, n), 0.01, 0.99).round(4),
    })
    ct, sev, u = d["claim_type"].astype(str), d["severity_score"], rng.normal(size=n)
    eta = (logit(ct.map(STEERED)) + 0.5 * overlap * (sev - sev.mean()) / sev.std()
           + np.where(d["region"].isin(REGIONS[:3]), 0.3, -0.1) - 0.5 * (hidden > 0) * u)
    eta = eta.mean() + overlap * (eta - eta.mean())
    steered = rng.random(n) < expit(eta)
    d["steering_flag"] = steered.astype(int)

    # today's rule: any partner of the right type, with a preference for the region of the claim
    fits = ct.map(HANDLES).to_numpy()[:, None] == p["type"].to_numpy()[None, :]
    near = d["region"].to_numpy()[:, None] == p["region"].to_numpy()[None, :]
    prob = fits * np.where(near, SAME_REGION, 1)
    prob = prob / prob.sum(1, keepdims=True)
    chosen = (prob.cumsum(1) < rng.random(n)[:, None]).sum(1).clip(max=len(p) - 1)
    d["partner_id"] = np.where(steered, p["partner_id"].to_numpy()[chosen], None)

    def of_partner(column):
        return np.where(steered, p[column].to_numpy()[chosen], 1.0)

    factor = ct.map(STEERING_FACTOR).to_numpy()
    base = (ct.map(BASE_COST) * d["vehicle_class"].map(VEHICLE) * (1 + 0.6 * sev) * (1 + hidden) ** u).to_numpy()
    base = base * np.exp(rng.normal(0, 0.12, n))
    d["repair_cost"] = (base * np.where(steered, factor, 1) * of_partner("true_cost_factor")).round()
    days = ct.map(BASE_DAYS) * of_partner("true_speed_factor") * (0.8 - 0.2 * steered) * (1 + 0.3 * sev)
    d["duration_days"] = np.maximum(1, days * np.exp(rng.normal(0, 0.18, n))).round()
    d["reopening_flag"] = rng.binomial(1, expit(-3 + 0.8 * sev + 0.3 * (d["vehicle_age"] > 8) - 0.4 * steered))
    csat = (7.5 + 1.5 * steered - 2 * d["reopening_flag"] - 2 * (1 / of_partner("true_quality_factor") - 1)
            + rng.normal(0, 0.8, n))
    d["csat_score"] = np.clip(csat, 1, 10).round(1)

    expected = prob @ p["true_cost_factor"].to_numpy()
    effect = lambda own: 100 * ((base * factor * own).sum() / base.sum() - 1)  # noqa: E731
    return Portfolio(d, p, effect(expected), effect(1.0))
