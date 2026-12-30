"""Effect of steering on cost: doubly robust, cross-fitted, with two kinds of intervals.

The approach is the same as in the 401(k) project: boosted trees predict cost and steering for claims that
the models have not seen, over several random splits.
"""

from dataclasses import dataclass

import numpy as np
import pandas as pd
import statsmodels.formula.api as smf
from joblib import Parallel, delayed
from scipy.stats import t as student
from sklearn.ensemble import HistGradientBoostingClassifier, HistGradientBoostingRegressor
from sklearn.linear_model import GammaRegressor, LogisticRegression
from sklearn.model_selection import StratifiedKFold
from sklearn.pipeline import make_pipeline
from sklearn.preprocessing import StandardScaler

SEED = 42
Z95 = 1.959964


def learners(name: str):
    """Cost model and steering model. Both cost models use a Gamma loss, because cost is positive and skewed."""
    if name == "GLM":
        return (make_pipeline(StandardScaler(), GammaRegressor(alpha=1e-6, max_iter=1000)),
                make_pipeline(StandardScaler(), LogisticRegression(C=100, max_iter=1000)))
    if name == "Boosted trees":
        kw = dict(learning_rate=0.05, max_leaf_nodes=8, min_samples_leaf=40, random_state=SEED)
        return (HistGradientBoostingRegressor(loss="gamma", max_iter=150, **kw),
                HistGradientBoostingClassifier(max_iter=100, **kw))
    raise ValueError(name)


@dataclass
class Nuisance:
    """Out-of-fold predictions, repetitions × claims."""

    mu0: np.ndarray
    mu1: np.ndarray
    e: np.ndarray

    def __getitem__(self, rows):
        return Nuisance(self.mu0[:, rows], self.mu1[:, rows], self.e[:, rows])


def _one_split(X, y, d, learner, folds, seed, clip):
    cost, steering = learners(learner)
    mu0, mu1, e = (np.zeros(len(y)) for _ in range(3))
    for tr, te in StratifiedKFold(folds, shuffle=True, random_state=seed).split(X, d):
        for arm, out in ((0, mu0), (1, mu1)):
            keep = tr[d[tr] == arm]
            out[te] = cost.fit(X[keep], y[keep]).predict(X[te])
        e[te] = steering.fit(X[tr], d[tr]).predict_proba(X[te])[:, 1]
    return mu0, mu1, np.clip(e, clip, 1 - clip)


def cross_fit(X, y, d, learner="Boosted trees", repeats=5, folds=5, clip=0.01, n_jobs=-1) -> Nuisance:
    X, y, d = np.asarray(X, float), np.asarray(y, float), np.asarray(d, int)
    parts = Parallel(n_jobs=n_jobs)(delayed(_one_split)(X, y, d, learner, folds, SEED + r, clip) for r in range(repeats))
    return Nuisance(*(np.stack(p) for p in zip(*parts)))


def cluster_se(influence, partner) -> tuple[float, int]:
    """Standard error if the partners are the independent units. A claim that was not steered stands alone."""
    influence, steered = np.asarray(influence), pd.notna(partner)
    sums = pd.Series(influence[steered]).groupby(np.asarray(partner)[steered]).sum()
    g = len(sums)
    return np.sqrt(g / (g - 1) * (sums**2).sum() + (influence[~steered] ** 2).sum()) / len(influence), g


def relative_effect(y, d, partner, nu: Nuisance) -> dict:
    """Effect on mean cost in %.

    low, high          95% interval for these partners, claims are independent
    net_low, net_high  95% interval for any network of this kind, partners are independent
    """
    y, d = np.asarray(y, float), np.asarray(d, float)
    phi1 = nu.mu1 + d * (y - nu.mu1) / nu.e
    phi0 = nu.mu0 + (1 - d) * (y - nu.mu0) / (1 - nu.e)
    ratio = phi1.mean(1) / phi0.mean(1)
    influence = 100 * (phi1 - ratio[:, None] * phi0) / phi0.mean(1)[:, None]
    theta = 100 * (ratio - 1)
    value = np.median(theta)
    by_claim = influence.std(1, ddof=1) / np.sqrt(len(y))
    by_partner = [cluster_se(row, partner) for row in influence]
    g = by_partner[0][1]
    # median over the splits, the spread between splits is part of the error
    se = np.sqrt(np.median(by_claim**2 + (theta - value) ** 2))
    net = np.sqrt(np.median(np.array([s for s, _ in by_partner]) ** 2 + (theta - value) ** 2)) * student.ppf(0.975, g - 1)
    return {"value": value, "low": value - Z95 * se, "high": value + Z95 * se,
            "net_low": value - net, "net_high": value + net, "partners": g}


def raw_gap(y, d) -> float:
    y, d = np.asarray(y, float), np.asarray(d, int)
    return 100 * (y[d == 1].mean() / y[d == 0].mean() - 1)


def smd(X: pd.DataFrame, d, weights=None) -> pd.Series:
    """Standardised difference of means on the unweighted scale."""
    d = np.asarray(d, int)
    w = np.ones(len(d)) if weights is None else np.asarray(weights, float)
    mean = lambda arm: X[d == arm].mul(w[d == arm], axis=0).sum() / w[d == arm].sum()  # noqa: E731
    return (mean(1) - mean(0)) / np.sqrt((X[d == 1].var() + X[d == 0].var()) / 2)


def robustness(claims: pd.DataFrame, controls=("claim_type", "vehicle_class", "severity_score", "region")) -> tuple[dict, pd.DataFrame]:
    """How strong must a hidden factor be to explain the effect away? Cinelli and Hazlett (2020), for log cost.

    The benchmarks say how much of the remaining variation each measured variable explains.
    """
    d = claims.assign(log_cost=np.log(claims["repair_cost"]))
    fit = lambda y, terms: smf.ols(f"{y} ~ {' + '.join(terms)}", d).fit()  # noqa: E731
    full = fit("log_cost", ["steering_flag", *controls])
    t = abs(full.tvalues["steering_flag"])

    def value(t):
        f = t / np.sqrt(full.df_resid)
        return (np.sqrt(f**4 + 4 * f**2) - f**2) / 2

    def partial(y, extra, drop):
        return 1 - fit(y, [*extra, *controls]).ssr / fit(y, [*extra, *(c for c in controls if c != drop)]).ssr

    bench = pd.DataFrame({"steering": {c: partial("steering_flag", [], c) for c in controls},
                          "cost": {c: partial("log_cost", ["steering_flag"], c) for c in controls}})
    return {"estimate": full.params["steering_flag"], "se": full.bse["steering_flag"], "df": full.df_resid,
            "rv": value(t), "rv_95": value(max(t - Z95, 0))}, bench
