"""Cost range for a single claim at a given partner (split conformal prediction, package `pyconformal`)."""

import numpy as np
import pandas as pd
from pyconformal import SplitConformalRegressor

from partner_network.partners import PartnerModel, fit_partners


class CostRange:
    """Range that contains the cost of a new claim with probability `level`, within every claim type.

    Part of the claims fits the partner model, the rest measures its errors. The guarantee needs no normal
    distribution, only that new claims resemble the claims used for calibration.
    """

    def __init__(self, level: float = 0.9, calibration: float = 0.3, seed: int = 0):
        self.level, self.calibration, self.seed = level, calibration, seed

    def fit(self, steered: pd.DataFrame):
        held = np.random.default_rng(self.seed).random(len(steered)) < self.calibration
        self.model: PartnerModel = fit_partners(steered[~held])
        cal = steered[held]
        self.conformal = SplitConformalRegressor(alpha=1 - self.level).calibrate(
            y=np.log(cal["repair_cost"]), y_pred=self.log_cost(cal), groups=cal["claim_type"].astype(str).to_numpy())
        return self

    def log_cost(self, claims: pd.DataFrame) -> np.ndarray:
        """An unknown partner counts as an average one."""
        return self.model.average_partner(claims) + claims["partner_id"].map(self.model.effect).fillna(0).to_numpy(float)

    def predict(self, claims: pd.DataFrame) -> pd.DataFrame:
        centre = self.log_cost(claims)
        band = np.asarray(self.conformal.predict_interval(
            y_pred=centre, groups=claims["claim_type"].astype(str).to_numpy()))
        return pd.DataFrame({"typical": np.exp(centre), "low": np.exp(band[:, 0]), "high": np.exp(band[:, 1])}, claims.index)
