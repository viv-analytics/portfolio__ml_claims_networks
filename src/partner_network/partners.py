"""Fair comparison of partners: one hierarchical model, and ranks with uncertainty."""

from dataclasses import dataclass

import numpy as np
import pandas as pd
import statsmodels.formula.api as smf

FORMULA = "y ~ C(claim_type) * C(vehicle_class) + severity_score"


@dataclass
class PartnerModel:
    """Claim mix as fixed effects, partners as random effects from a common normal distribution (REML)."""

    fit: object
    log_scale: bool

    @property
    def effect(self) -> pd.Series:
        return pd.Series({k: v.iloc[0] for k, v in self.fit.random_effects.items()})

    @property
    def sd(self) -> pd.Series:
        """Posterior standard deviation of each partner effect, variance components taken as known."""
        return pd.Series({k: np.sqrt(np.asarray(v)[0, 0]) for k, v in self.fit.random_effects_cov.items()})

    @property
    def spread(self) -> float:
        return float(np.sqrt(self.fit.cov_re.iloc[0, 0]))

    @property
    def noise(self) -> float:
        return float(np.sqrt(self.fit.scale))

    def average_partner(self, claims: pd.DataFrame) -> np.ndarray:
        """Expected outcome at an average partner. On the log scale without the correction to the mean."""
        return self.fit.predict(_prepared(claims)).to_numpy()


def _prepared(claims: pd.DataFrame) -> pd.DataFrame:
    return claims.assign(claim_type=claims["claim_type"].astype(str))


def fit_partners(steered: pd.DataFrame, outcome: str = "repair_cost", log_scale: bool = True) -> PartnerModel:
    y = steered[outcome].astype(float)
    d = _prepared(steered).assign(y=np.log(y) if log_scale else y)
    return PartnerModel(smf.mixedlm(FORMULA, d, groups=d["partner_id"]).fit(reml=True), log_scale)


def summarise(model: PartnerModel, partners: pd.DataFrame, draws: int = 4000, seed: int = 1) -> pd.DataFrame:
    """Cost relative to the average partner of the same type, rank interval, and chance to be in the cheapest third.

    Partner types handle different claims, so a comparison between types has no basis in the data.
    """
    rng, rows = np.random.default_rng(seed), []
    effect, sd = model.effect, model.sd
    info = partners.set_index("partner_id")
    for kind, ids in info.loc[effect.index].groupby("type").groups.items():
        x = rng.normal(effect[ids], sd[ids], (draws, len(ids)))
        x -= x.mean(1, keepdims=True)
        rank = x.argsort(1).argsort(1) + 1
        rows.append(pd.DataFrame({
            "name": info.loc[ids, "name"], "type": kind, "region": info.loc[ids, "region"],
            "ratio": np.exp(x.mean(0)), "low": np.exp(np.quantile(x, 0.025, 0)), "high": np.exp(np.quantile(x, 0.975, 0)),
            "rank_low": np.quantile(rank, 0.025, 0), "rank_high": np.quantile(rank, 0.975, 0),
            "cheapest_third": (rank <= len(ids) / 3).mean(0),
        }, index=ids))
    return pd.concat(rows).rename_axis("partner_id")
