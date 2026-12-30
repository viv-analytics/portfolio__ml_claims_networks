# Motor Claims Partner Network

Does it save money to send motor claims to partner garages, and which partner should get which claim?

**[Read the full report](https://viv-analytics.github.io/portfolio__ml_claims_networks/)** · all data is simulated

**The short version**

- Steered claims are 44.2% cheaper on average, but only **5.9%** is an effect of steering. The rest is the mix of claims.
- The 95% interval is −7.2% to −4.7% for **these** partners. For a new network of the same kind it is −12.4% to +0.5%, because 45 partners are a small sample.
- 28% of the steered claims go to a partner that costs more than no steering. Choosing the partner by cost adds about **CHF 407'000 a year** if every partner can take 25% more claims, on top of CHF 387'000 from steering. Without spare capacity it adds only CHF 71'000.
- If a hidden factor shifts cost by 10%, the 95% interval contains the truth in 3% of the simulated networks. Only an experiment protects against this.

![Effect of steering by claim type with two intervals. For these partners the saving is clear. For any such network the interval of all claims includes zero.](reports/figures/steering_effect.png)

---

## Question

An insurer can steer a claim to a partner garage. Two decisions depend on data: **whether** to steer, and **which** partner to choose. The raw averages answer neither, because glass claims are steered often and total losses rarely.

## Approach

| Notebook | Method |
|---|---|
| [01 Question and data](notebooks/01_question_and_data.ipynb) | Claim mix, partners, and the truth to be recovered |
| [02 Fair comparison](notebooks/02_fair_comparison.ipynb) | Hierarchical model for claim mix and partner effects, ranks with uncertainty |
| [03 Effect of steering](notebooks/03_effect_of_steering.ipynb) | Doubly robust estimate with boosted trees and cross-fitting, one interval for these partners and one for any network, robustness value, design of an experiment |
| [04 Partner choice](notebooks/04_partner_choice.ipynb) | Linear programme with limits for capacity, region, duration and satisfaction. Learned on 2021 and 2022, tested on 2023 and 2024. Cost range for a single claim with [`pyconformal`](https://github.com/valeman/pyconformal) |
| [05 Simulation study](notebooks/05_simulation_study.ipynb) | Bias and coverage in 500 simulated networks per scenario |

![Pipeline. Simulated claims feed five notebooks: question and data, fair comparison, effect of steering, partner choice and a simulation study.](reports/diagrams/claims-networks-pipeline.png)

Editable source: [`claims-networks-pipeline.drawio`](reports/diagrams/claims-networks-pipeline.drawio)

## Results

### Effect of steering

| Claims | Effect on cost | 95%, these partners | 95%, any such network | Built into the simulation |
|---|---|---|---|---|
| All | −5.9% | −7.2% to −4.7% | −12.4% to +0.5% | −5.0% |
| Glass | −15.7% | −16.8% to −14.7% | −24.6% to −6.9% | −15.2% |
| Body | −8.5% | −9.5% to −7.6% | −14.0% to −3.1% | −7.6% |
| Engine | −5.9% | −7.3% to −4.4% | −11.6% to −0.2% | −5.7% |
| Total loss | −3.5% | −6.1% to −0.9% | −18.4% to +11.4% | −2.1% |

A simple regression model gives −6.0% for all claims. Glass has the largest percentage but saves only CHF 89 per claim. Body claims bring half of the total saving.

### Partner choice

| Claims per partner | Estimated extra saving per year | 95% interval | True value in the simulation |
|---|---|---|---|
| Same as today | CHF 151'000 | 21'000 to 281'000 | 71'000 |
| Up to 25% more | CHF 439'000 | 308'000 to 570'000 | 407'000 |
| Up to 50% more | CHF 546'000 | 407'000 to 685'000 | 567'000 |
| Up to twice as many | CHF 667'000 | 519'000 to 815'000 | 785'000 |

**Capacity at the good partners is worth more than a better model.** With 25% more capacity, 19% of the claims change partner and 7 of the 45 partners get none. A real rule would keep a minimum volume.

### Cost of a single claim

The 90% range covers 88.6% of the later claims, and 86.6% to 90.8% within each claim type. The upper end is about 1.5 times the lower end.

### Can the intervals be trusted?

| Scenario | Bias (points) | 95% interval contains the truth, these partners | A new network, claims as units | A new network, partners as units |
|---|---|---|---|---|
| Base case | −0.1 | 94% | 43% | 92% |
| Only 12 partners | 0.0 | 94% | 28% | 89% |
| Little overlap | +2.8 | 57% | 49% | 69% |
| Hidden factor, 5% | −2.3 | 37% | 37% | 84% |
| Hidden factor, 10% | −4.3 | 3% | 28% | 67% |

Counting claims as independent gives a good interval for the current partners and a far too narrow one for a new network. Where steered and other claims hardly overlap, boosted trees fail: the interval contains the truth in only 57% of the networks, against 91% for a simple regression model, which happens to match the simulated formula. With real claims, overlap has to be checked first.

## Limits

- All data is simulated, with little noise (12% within a partner). Real claims scatter much more, so the intervals would be wider and fewer partners would stand out.
- The simulation has no hidden factors. With real data this is the main risk.
- Partner cost levels do not drift, and a partner that gets more claims stays as cheap as before.
- Severity has to be known before the partner is chosen.
- `pyconformal` is a young package, so its version is pinned.

---

## How to run

Python 3.12 or newer and [uv](https://docs.astral.sh/uv/).

```bash
uv sync
uv run pytest
uv run jupyter lab                              # notebooks 01 to 05, about 1 minute
uv run python -m partner_network.study          # repeat the simulation study, about 20 minutes on 4 cores
uv run --extra app streamlit run streamlit_app.py   # demo: which partner fits this claim?
quarto render                                   # build the report from the stored notebook results
```

| Path | Content |
|---|---|
| `data/` | 10'000 claims and 60 partners |
| `src/partner_network/simulate.py` | Simulation of a network and its claims |
| `src/partner_network/effect.py` | Cross-fitting, effect of steering, both intervals, robustness value |
| `src/partner_network/partners.py` | Hierarchical partner model and ranks |
| `src/partner_network/assignment.py` | Assignment within limits, value on later claims |
| `src/partner_network/single.py` | Cost range for a single claim |
| `src/partner_network/study.py` | Simulation study |
| `tests/` | Checks on simulated networks, and against the results of the R version |

The first version of this project was written in R with `lme4` and `lpSolve`. The Python version keeps its data. With the same models it gives the same results, and the tests check this. The headline moved from 6.0% to 5.9%, because boosted trees with sample splitting replace a single regression model.

## Data

| `claims.parquet` | Description |
|---|---|
| `claim_id`, `date` | Claim, 2021 to 2024 |
| `claim_type` | glass, body, engine, total_loss |
| `vehicle_class`, `vehicle_age`, `region` | Vehicle and place |
| `severity_score` | Severity between 0 and 1, known before steering |
| `steering_flag`, `partner_id` | 1 if steered, and to whom |
| `repair_cost`, `duration_days`, `reopening_flag`, `csat_score` | Cost in CHF, days, reopened, satisfaction from 1 to 10 |

`partners.csv` holds name, type and region of each partner. The columns `true_*` are the truth of the simulation and only serve as a check.

## References

- Chernozhukov et al. (2018). Double/debiased machine learning for treatment and structural parameters. *Econometrics Journal* 21.
- Cinelli, Hazlett (2020). Making sense of sensitivity: extending omitted variable bias. *JRSS B* 82.
- Dudík, Langford, Li (2011). Doubly robust policy evaluation and learning. *ICML*.

---

*All data is synthetic. No real customer, partner or insurer is described.*
