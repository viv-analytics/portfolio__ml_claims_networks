"""Which partner should get a claim? A linear programme with limits, and its value on later claims."""

import numpy as np
import pandas as pd
from scipy.optimize import linprog, minimize_scalar

from partner_network.data import HANDLES


def region_preference(claims: pd.DataFrame, partners: pd.DataFrame) -> tuple[float, np.ndarray]:
    """Today's rule. A partner of the right type is `weight` times as likely in the region of the claim.

    The weight comes from maximum likelihood. Returns it with the probabilities, claims × partners.
    """
    fits = claims["claim_type"].astype(str).map(HANDLES).to_numpy()[:, None] == partners["type"].to_numpy()
    near = claims["region"].to_numpy()[:, None] == partners["region"].to_numpy()
    chosen = pd.Index(partners["partner_id"]).get_indexer(claims["partner_id"])

    def prob(w):
        m = fits * np.where(near, w, 1.0)
        return m / m.sum(1, keepdims=True)

    loss = lambda log_w: -np.log(prob(np.exp(log_w))[np.arange(len(chosen)), chosen]).sum()  # noqa: E731
    w = float(np.exp(minimize_scalar(loss, bounds=(-2, 5), method="bounded", options={"xatol": 1e-8}).x))
    return w, prob(w)


def assign(cells: pd.DataFrame, partners: pd.DataFrame, current: pd.DataFrame, cost: pd.Series, speed: pd.Series,
           csat: pd.Series, capacity: float = 1.25) -> np.ndarray:
    """Split the claims of each cell (claim type and region) over the partners at the lowest expected cost.

    Limits: a partner gets at most `capacity` times its claims of today. For each claim type, the share handled
    in the own region, the mean log duration and the mean satisfaction must not get worse.
    Returns the share of each cell that goes to each partner.
    """
    home = partners.set_index("partner_id")["region"]
    x = pd.DataFrame([(i, j) for i in range(len(cells)) for j in range(len(partners))
                      if partners["type"].iloc[j] == HANDLES[str(cells["claim_type"].iloc[i])]], columns=["cell", "partner"])
    x["id"] = partners["partner_id"].to_numpy()[x["partner"]]
    x["claim_type"] = cells["claim_type"].astype(str).to_numpy()[x["cell"]]
    near = (cells["region"].to_numpy()[x["cell"]] == home[x["id"]].to_numpy()).astype(float)
    price = cells["base_cost"].to_numpy()[x["cell"]] * np.exp(cost[x["id"]].to_numpy())

    supply = np.equal.outer(np.arange(len(cells)), x["cell"].to_numpy()).astype(float)
    volume = current["partner_id"].value_counts()
    ids = x["id"].unique()
    upper, limit = [np.equal.outer(ids, x["id"].to_numpy()).astype(float)], [capacity * volume.reindex(ids, fill_value=0).to_numpy()]
    now_near = (current["region"].to_numpy() == home[current["partner_id"]].to_numpy()).astype(float)
    for kind in cells["claim_type"].astype(str).unique():
        mine, today = (x["claim_type"] == kind).to_numpy(), (current["claim_type"] == kind).to_numpy()
        who = current.loc[today, "partner_id"]
        upper.append(np.stack([-near * mine, speed[x["id"]].to_numpy() * mine, -csat[x["id"]].to_numpy() * mine]))
        limit.append(np.array([-now_near[today].sum(), speed[who].sum(), -csat[who].sum()]) + 1e-6)
    result = linprog(price, A_ub=np.vstack(upper), b_ub=np.concatenate(limit), A_eq=supply, b_eq=cells["n"], method="highs")
    if not result.success:
        raise ValueError(f"No feasible assignment: {result.message}")
    share = np.zeros((len(cells), len(partners)))
    share[x["cell"], x["partner"]] = result.x
    return share / cells["n"].to_numpy()[:, None]


def policy_value(claims: pd.DataFrame, partners: pd.DataFrame, share, cell, prob, base, effect: pd.Series) -> dict:
    """Doubly robust saving per claim if later claims had followed `share` instead of today's rule.

    The predictions come from earlier claims. Claims that went to a partner of the new rule by chance correct them.
    """
    factor = np.exp(effect.reindex(partners["partner_id"]).to_numpy())
    rows, chosen = np.arange(len(claims)), pd.Index(partners["partner_id"]).get_indexer(claims["partner_id"])
    new, y = share[cell], claims["repair_cost"].to_numpy(float)
    weight = new[rows, chosen] / prob[rows, chosen]
    gain = y - (base * (new @ factor) + weight * (y - base * factor[chosen]))
    return {"saving": gain.mean(), "se": gain.std(ddof=1) / np.sqrt(len(gain)), "max_weight": weight.max()}
