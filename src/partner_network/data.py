"""Claims and partners of the case study.

The files in `data/` hold one draw of the process in `simulate.py`. They were drawn by the first version
of this project, which was written in R, and are kept so that results stay comparable.
"""

from pathlib import Path

import pandas as pd

ROOT = Path(__file__).resolve().parents[2]
CLAIM_TYPES = ["glass", "body", "engine", "total_loss"]
HANDLES = {"glass": "Glass shop", "body": "Garage", "engine": "Garage", "total_loss": "Assessor"}
STEERING_FACTOR = {"glass": 0.80, "body": 0.90, "engine": 0.92, "total_loss": 1.00}
CATEGORICAL = ["claim_type", "vehicle_class", "region"]
CONTROLS = [*CATEGORICAL, "severity_score", "vehicle_age"]


def load() -> tuple[pd.DataFrame, pd.DataFrame]:
    claims = pd.read_parquet(ROOT / "data" / "claims.parquet")
    claims["claim_type"] = pd.Categorical(claims["claim_type"], CLAIM_TYPES)
    return claims, pd.read_csv(ROOT / "data" / "partners.csv")


def design(claims: pd.DataFrame, controls=CONTROLS) -> pd.DataFrame:
    """Controls as numbers, one column per category."""
    cats = [c for c in controls if c in CATEGORICAL]
    return pd.get_dummies(claims[list(controls)].astype({c: str for c in cats}), columns=cats, dtype=float)


def years(claims: pd.DataFrame) -> float:
    return (claims["date"].max() - claims["date"].min()).days / 365.25


def built_in(claims: pd.DataFrame, partners: pd.DataFrame) -> pd.DataFrame:
    """True cost factor of each steered claim: steering factor times cost level of its partner."""
    d = claims[claims["steering_flag"] == 1].copy()
    level = d["partner_id"].map(partners.set_index("partner_id")["true_cost_factor"])
    d["factor"] = d["claim_type"].astype(str).map(STEERING_FACTOR) * level
    d["saved"] = d["repair_cost"] / d["factor"] - d["repair_cost"]
    return d


def true_effect(claims: pd.DataFrame, partners: pd.DataFrame) -> pd.Series:
    """Effect in % that the simulation built in, if every claim were steered by today's rule."""
    b = built_in(claims, partners)
    factor = b.groupby("claim_type", observed=False)["factor"].mean()
    own = pd.Series(1.0, claims.index)
    own.loc[b.index] = b["factor"]
    base = (claims["repair_cost"] / own).groupby(claims["claim_type"], observed=False).sum()
    out = 100 * (factor - 1)
    out["all"] = 100 * ((base * factor).sum() / base.sum() - 1)
    return out.rename(index=str)
