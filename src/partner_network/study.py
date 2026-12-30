"""Many simulated networks instead of one: bias of the estimate and coverage of its intervals.

    python -m partner_network.study        # about 15 minutes on 4 cores
"""

import argparse

import pandas as pd
from joblib import Parallel, delayed

from partner_network.data import ROOT, design
from partner_network.effect import cross_fit, raw_gap, relative_effect
from partner_network.simulate import simulate

SCENARIOS = {
    "Base case": {},
    "Only 12 partners": {"n_partners": 12},
    "Little overlap": {"overlap": 3},
    "Hidden factor, 5% cost per SD": {"hidden": 0.05},
    "Hidden factor, 10% cost per SD": {"hidden": 0.10},
}


def one_run(scenario: str, learner: str, seed: int) -> dict:
    s = simulate(seed, **SCENARIOS[scenario])
    c = s.claims
    X, y, d = design(c), c["repair_cost"], c["steering_flag"]
    nu = cross_fit(X, y, d, learner, repeats=1, n_jobs=1)
    return {"scenario": scenario, "learner": learner, "seed": seed, "raw": raw_gap(y, d),
            **relative_effect(y, d, c["partner_id"], nu), "truth_network": s.truth_network, "truth_any": s.truth_any}


def summary(runs: pd.DataFrame) -> pd.DataFrame:
    r = runs.assign(
        bias=runs["value"] - runs["truth_network"],
        these=runs["truth_network"].between(runs["low"], runs["high"]),
        any_by_claims=runs["truth_any"].between(runs["low"], runs["high"]),
        any_by_partners=runs["truth_any"].between(runs["net_low"], runs["net_high"]),
    )
    out = r.groupby(["learner", "scenario"], sort=False)[
        ["raw", "truth_network", "value", "bias", "these", "any_by_claims", "any_by_partners"]].mean()
    return out.rename(columns={"truth_network": "truth", "value": "estimate"})


def main():
    p = argparse.ArgumentParser()
    p.add_argument("--runs", type=int, default=500)
    p.add_argument("--learners", nargs="+", default=["GLM", "Boosted trees"])
    a = p.parse_args()
    jobs = [(s, m, seed) for m in a.learners for s in SCENARIOS for seed in range(1, a.runs + 1)]
    runs = pd.DataFrame(Parallel(n_jobs=-1, verbose=1)(delayed(one_run)(*j) for j in jobs))
    out = ROOT / "reports" / "results"
    runs.round(4).to_csv(out / "simulation_runs.csv", index=False)
    summary(runs).to_csv(out / "simulation_study.csv")
    print(summary(runs).round(2).to_string())


if __name__ == "__main__":
    main()
