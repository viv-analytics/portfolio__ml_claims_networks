# Motor Claims Partner Network

Does it save money to send motor claims to partner garages, and which partner should get which claim?

**[Read the full report](https://viv-analytics.github.io/portfolio__ml_claims_networks/)** · R, Quarto, lme4, lpSolve, mirai · all data is simulated

**The short version**

- Steered claims are 44.2% cheaper on average, but only **6.0%** is an effect of steering. The rest is the mix of claims.
- That interval is −7.2% to −4.7% for **these** partners. For a new network of the same kind it is −12.8% to +0.9%, because 45 partners are a small sample.
- 28% of the steered claims go to a partner that costs more than no steering. Choosing the partner by cost adds about **CHF 407'000 a year** if every partner can take 25% more claims, on top of CHF 387'000 from steering. Without spare capacity it adds only CHF 71'000.
- If a hidden factor shifts cost by 10%, the 95% interval contains the truth in 2% of the simulated networks. Only an experiment protects against this.

![Pipeline. Simulated claims feed four stages: descriptive KPIs, fair comparison, causal steering and partner choice. A simulation study checks the intervals of the causal stage.](diagrams/claims-networks-pipeline.png)

Editable source: [`claims-networks-pipeline.drawio`](diagrams/claims-networks-pipeline.drawio)

---

## Question

An insurer can steer a claim to a partner garage. Two decisions depend on data: **whether** to steer, and **which** partner to choose. The raw averages answer neither, because glass claims are steered often and total losses rarely.

## Approach

| Stage | Method |
|---|---|
| [1 Descriptive KPIs](analysis/01_descriptive.qmd) | Overview of the network before any adjustment |
| [2 Fair comparison](analysis/02_partner_comparison.qmd) | Hierarchical model for case mix and partner effects, ranks with uncertainty |
| [3 Causal steering](analysis/03_causal_steering.qmd) | Doubly robust estimate (AIPW), one interval for these partners and one for any network, robustness value, design of an experiment |
| [4 Partner choice](analysis/04_partner_choice.qmd) | Linear programme with limits for capacity, region, duration and satisfaction. Learned on 2021 and 2022, tested on 2023 and 2024 |
| [5 Simulation study](analysis/05_simulation_study.qmd) | Bias and coverage in 500 simulated networks per scenario |

## Results

### Effect of steering

| Claims | Effect on cost | 95%, these partners | 95%, any such network | Built into the simulation |
|---|---|---|---|---|
| All | −6.0% | −7.2% to −4.7% | −12.8% to +0.9% | |
| Glass | −15.9% | −17.0% to −14.7% | −24.3% to −7.4% | −15.2% |
| Body | −8.6% | −9.5% to −7.6% | −14.0% to −3.2% | −7.6% |
| Engine | −5.7% | −7.1% to −4.2% | −11.5% to +0.1% | −5.7% |
| Total loss | −3.5% | −6.1% to −0.9% | −19.2% to +12.1% | −2.1% |

Glass has the largest percentage but saves only CHF 89 per claim. Body claims bring half of the total saving.

### Partner choice

| Claims per partner | Estimated extra saving per year | 95% interval | True value in the simulation |
|---|---|---|---|
| Same as today | CHF 151'000 | 21'000 to 281'000 | 71'000 |
| Up to 25% more | CHF 439'000 | 308'000 to 570'000 | 407'000 |
| Up to 50% more | CHF 546'000 | 407'000 to 685'000 | 567'000 |
| Up to twice as many | CHF 667'000 | 519'000 to 815'000 | 785'000 |

**Capacity at the good partners is worth more than a better model.** With 25% more capacity, 19% of the claims change partner and 7 of the 45 partners get none. A real rule would keep a minimum volume.

### Can the intervals be trusted?

| Scenario | Bias (points) | 95% interval contains the truth, these partners | A new network, claims as units | A new network, partners as units |
|---|---|---|---|---|
| Base case | 0.0 | 95% | 39% | 94% |
| Only 12 partners | 0.0 | 96% | 24% | 91% |
| Little overlap | +1.1 | 78% | 73% | 88% |
| Hidden factor, 5% | −2.1 | 37% | 36% | 87% |
| Hidden factor, 10% | −4.2 | 2% | 24% | 71% |

## Limits

- All data is simulated, with little noise (12% within a partner). Real claims scatter much more, so the intervals would be wider and fewer partners would stand out.
- The simulation has no hidden factors. With real data this is the main risk.
- Partner cost levels do not drift, and a partner that gets more claims stays as cheap as before.
- Severity has to be known before the partner is chosen.

---

## How to run

R 4.4 or newer and Quarto.

```r
install.packages(c("tidyverse", "lme4", "lpSolve", "mirai", "gt", "gtExtras", "gtsummary", "plotly", "patchwork",
                   "ggrepel", "sf", "igraph", "tidygraph", "ggraph", "visNetwork", "testthat",
                   "shiny", "bslib", "leaflet"))   # the last three only for the dashboard

source("R/00_simulate_data.R")                 # create the data once
testthat::test_file("tests/test_helpers.R")
quarto::quarto_render()                        # stage 5 takes a few minutes
```

Results are stored in `_freeze/`, so GitHub publishes the report without running R. `dashboard.qmd` is a Shiny dashboard and runs locally only.

| Path | Content |
|---|---|
| `R/00_simulate_data.R` | Simulation of claims, partners and events |
| `R/utils_models.R` | Propensity, AIPW, partner-level intervals, robustness value |
| `R/utils_choice.R` | Partner model, ranks, assignment, evaluation on later claims |
| `R/utils_simstudy.R` | Simulated networks for stage 5 |
| `R/utils_kpi.R`, `R/utils_viz.R` | KPIs and figures |

## References

- Chernozhukov et al. (2018). Double/debiased machine learning for treatment and structural parameters. *Econometrics Journal* 21.
- Cinelli, Hazlett (2020). Making sense of sensitivity: extending omitted variable bias. *JRSS B* 82.
- Dudík, Langford, Li (2011). Doubly robust policy evaluation and learning. *ICML*.

---

## Data Schema

### `partners.rds` (n = 60)
| Column | Type | Description |
|--------|------|-------------|
| partner_id | chr | Unique ID (`P001`–`P060`) |
| name | chr | Fictitious partner name |
| type | fct | Werkstatt / Glaspartner / Abschlepp / Mietwagen / Gutachter |
| region | chr | One of 8 Swiss regions |
| capacity_class | fct | Small / Medium / Large |
| true_cost_factor | dbl | Latent cost multiplier (ground truth, not in analysis) |
| true_speed_factor | dbl | Latent speed multiplier |
| true_quality_factor | dbl | Latent quality multiplier |

### `claims.rds` (n = 10,000)
| Column | Type | Description |
|--------|------|-------------|
| claim_id | chr | Unique claim ID |
| date | date | Claim date (2021–2024) |
| claim_type | fct | glass / body / engine / total_loss |
| vehicle_class | fct | economy / mid / premium |
| vehicle_age | dbl | Vehicle age in years |
| region | chr | Swiss region |
| severity_score | dbl | Continuous complexity measure (0–1) |
| steering_flag | int | 1 = routed to network partner |
| partner_id | chr | Partner ID (NA if not steered) |
| repair_cost | dbl | Final claim cost in CHF |
| duration_days | dbl | Days from report to closure |
| reopening_flag | int | 1 = claim was reopened |
| csat_score | dbl | Customer satisfaction (1–10) |

### `process_events.rds` (n = 60,000)
| Column | Type | Description |
|--------|------|-------------|
| claim_id | chr | Foreign key to claims |
| event_type | chr | FNOL / Inspection / RepairStart / RepairEnd / Payment / Closed |
| timestamp | POSIXct | Event timestamp |

---

*This project is for portfolio and analytical demonstration purposes only.*
*All data is fully synthetic; no real customer or partner information is used.*
