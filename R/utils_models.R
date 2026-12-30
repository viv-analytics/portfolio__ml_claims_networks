# =============================================================================
# utils_models.R
# Modelling helpers: O/E ratios, shrinkage estimates, propensity scores
# =============================================================================

library(tidyverse)
library(lme4)

# -----------------------------------------------------------------------------
# observed_vs_expected()
# Compute O/E cost ratios from a fitted GLM
# model: fitted glm object (cost ~ covariates, no partner)
# claims: data frame with actual costs + partner_id
# Returns: tibble with partner_id, n_claims, observed, expected, oe_ratio,
#          oe_lower, oe_upper (95% Poisson-approx funnel limits)
# -----------------------------------------------------------------------------
observed_vs_expected <- function(model, claims_steered) {
  # Predicted "expected" cost from the case-mix model
  claims_steered <- claims_steered |>
    mutate(expected_cost = predict(model, newdata = claims_steered, type = "response"))

  # Empirical coefficient of variation: accounts for continuous (not count) cost data.
  # Poisson limits (Spiegelhalter 2005) assume count data and produce wrong intervals for
  # CHF costs. CV-based limits use the observed dispersion: SE(O/E) ≈ cv / sqrt(n_claims).
  # The CV is taken around the case-mix expectation, so differences between claim types
  # do not widen the limits.
  cv_cost <- sd(claims_steered$repair_cost / claims_steered$expected_cost)

  # Sum observed and expected per partner
  oe <- claims_steered |>
    group_by(partner_id) |>
    summarise(
      n_claims = n(),
      observed = sum(repair_cost),
      expected = sum(expected_cost),
      .groups  = "drop"
    ) |>
    mutate(
      oe_ratio = observed / expected,
      # CV-based funnel limits: valid for Gamma-distributed continuous costs
      oe_se    = cv_cost / sqrt(n_claims),
      oe_lower = 1 - 1.96 * oe_se,
      oe_upper = 1 + 1.96 * oe_se
    )

  oe
}

# -----------------------------------------------------------------------------
# shrinkage_estimate()
# Partial-pooling (empirical Bayes) shrinkage of partner-level cost ratios
# using lme4 random effects
# Returns: random effects tibble (partner_id, ranef, shrunk_oe)
# -----------------------------------------------------------------------------
shrinkage_estimate <- function(claims_steered) {
  # Fit mixed model: cost ~ case_mix + (1 | partner_id)
  df <- claims_steered |>
    mutate(log_cost = log(repair_cost + 1))

  m <- tryCatch(
    lmer(log_cost ~ claim_type + vehicle_class + severity_score +
           (1 | partner_id),
         data = df, REML = TRUE),
    error = function(e) {
      warning("lmer failed, returning NULL: ", e$message)
      NULL
    }
  )

  if (is.null(m)) return(NULL)

  ranef(m)$partner_id |>
    as_tibble(rownames = "partner_id") |>
    rename(ranef = `(Intercept)`) |>
    mutate(shrunk_oe = exp(ranef))
}

# -----------------------------------------------------------------------------
# fit_propensity()
# Logistic regression propensity model for steering_flag
# Features: claim_type + vehicle_class + severity_score + region + vehicle_age
# Returns: list(model, claims_with_ps) where claims_with_ps has columns
#   ps (propensity score), ipw (inverse probability weight), trim_ipw
# -----------------------------------------------------------------------------
fit_propensity <- function(claims) {
  m <- glm(
    steering_flag ~ claim_type + vehicle_class + severity_score + region + vehicle_age,
    data   = claims,
    family = binomial()
  )

  ps <- predict(m, type = "response")

  claims_ps <- claims |>
    mutate(
      ps       = ps,
      # Stabilised IPW weights
      ipw      = ifelse(steering_flag == 1L,
                        mean(steering_flag) / ps,
                        mean(1 - steering_flag) / (1 - ps)),
      # Trim at 1st/99th percentile to reduce variance
      trim_ipw = pmin(ipw, quantile(ipw, 0.99))
    )

  list(model = m, data = claims_ps)
}

# -----------------------------------------------------------------------------
# aipw_ate()
# Augmented IPW (doubly robust) estimator for ATE of steering on repair cost.
# Outcome model: Gamma GLM with log-link (consistent with Stage 2 O/E model).
# Using OLS on log(cost) would estimate E[log Y] and create Jensen's inequality
# bias when back-transforming. Gamma GLM models E[Y] directly on the CHF scale.
# Covariates that are constant in the data (e.g. claim_type inside a claim-type
# segment) are dropped, because glm() cannot build contrasts for them.
# Returns: list(ate_chf, ate_pct, ate_*_lo/hi, net_*_lo/hi, se_chf, phi1, phi0).
# Intervals are 95% and use the influence function. ate_* counts claims as
# independent and holds for these partners. net_* counts partners as independent
# and also covers which partners happen to be in the network.
# -----------------------------------------------------------------------------
cluster_se <- function(inf, partner_id) {
  steered <- !is.na(partner_id)
  sums <- tapply(inf[steered], as.character(partner_id[steered]), sum)
  g    <- length(sums)
  if (g < 3) return(list(se = NA_real_, t = NA_real_, g = g))
  # every claim that was not steered is its own cluster
  se <- sqrt(g / (g - 1) * sum(sums^2) + sum(inf[!steered]^2)) / length(inf)
  list(se = se, t = qt(0.975, g - 1), g = g)
}

aipw_ate <- function(claims_ps) {
  d <- claims_ps

  covars    <- c("claim_type", "vehicle_class", "severity_score", "region")
  covars    <- covars[vapply(d[covars], n_distinct, integer(1)) > 1]
  m_formula <- reformulate(c(covars, "steering_flag"), response = "repair_cost")

  # Outcome model: E[cost | X, A] — Gamma GLM with log-link
  m_out <- tryCatch(
    glm(m_formula,
        data   = d,
        family = Gamma(link = "log")),
    error = function(e) {
      warning("Gamma GLM failed, falling back to log-Gaussian: ", e$message)
      glm(m_formula,
          data   = d,
          family = gaussian(link = "log"))
    }
  )

  mu1 <- predict(m_out, newdata = mutate(d, steering_flag = 1L), type = "response")
  mu0 <- predict(m_out, newdata = mutate(d, steering_flag = 0L), type = "response")

  # AIPW doubly-robust correction on the original CHF scale
  A    <- d$steering_flag
  Y    <- d$repair_cost
  ps   <- d$ps

  phi1 <- A / ps         * (Y - mu1) + mu1
  phi0 <- (1 - A) / (1 - ps) * (Y - mu0) + mu0

  ate_chf <- mean(phi1) - mean(phi0)
  ratio   <- mean(phi1) / mean(phi0)
  ate_pct <- (ratio - 1) * 100
  se_chf  <- sd(phi1 - phi0) / sqrt(nrow(d))
  inf_pct <- (phi1 - ratio * phi0) / mean(phi0) * 100
  se_pct  <- sd(inf_pct) / sqrt(nrow(d))
  cluster <- cluster_se(inf_pct, d$partner_id)

  list(
    ate_chf = ate_chf,
    ate_pct = ate_pct,
    se_chf  = se_chf,
    ate_pct_lo = ate_pct - 1.96 * se_pct,
    ate_pct_hi = ate_pct + 1.96 * se_pct,
    # the same interval if the partners are a sample of possible partners
    net_pct_lo = ate_pct - cluster$t * cluster$se,
    net_pct_hi = ate_pct + cluster$t * cluster$se,
    n_partners = cluster$g,
    phi1    = phi1,
    phi0    = phi0
  )
}

# -----------------------------------------------------------------------------
# cate_by_segment()
# Conditional ATE by claim_type segment using subgroup outcome models
# Returns: tibble(claim_type, cate_pct, cate_lo, cate_hi, cate_chf, se_chf, n)
# -----------------------------------------------------------------------------
cate_by_segment <- function(claims_ps) {
  types <- levels(claims_ps$claim_type)
  map_dfr(types, function(ct) {
    d <- filter(claims_ps, claim_type == ct)

    if (n_distinct(d$steering_flag) < 2) {
      return(tibble(claim_type = ct, cate_pct = NA_real_, n = nrow(d)))
    }

    res <- aipw_ate(d)
    tibble(claim_type = ct, cate_pct = res$ate_pct, cate_lo = res$ate_pct_lo,
           cate_hi = res$ate_pct_hi, net_lo = res$net_pct_lo, net_hi = res$net_pct_hi,
           n_partners = res$n_partners, cate_chf = res$ate_chf, se_chf = res$se_chf,
           n = nrow(d))
  })
}

# -----------------------------------------------------------------------------
# simulated_effect()
# Effect of steering that the simulation actually built in, per claim type.
# A steered claim's cost is multiplied by the steering factor AND by the cost
# factor of its assigned partner (see 00_simulate_data.R), so the total effect
# differs from the steering factor alone.
# Returns: tibble(claim_type, factor_pct, true_pct)
# -----------------------------------------------------------------------------
simulated_effect <- function(claims, partners) {
  steering_factor <- c(glass = 0.80, body = 0.90, engine = 0.92, total_loss = 1.00)
  claims |>
    filter(steering_flag == 1L) |>
    left_join(partners |> select(partner_id, true_cost_factor), by = "partner_id") |>
    mutate(claim_type = as.character(claim_type)) |>
    summarise(
      factor_pct = (steering_factor[[claim_type[1]]] - 1) * 100,
      true_pct   = (steering_factor[[claim_type[1]]] * mean(true_cost_factor) - 1) * 100,
      .by = claim_type
    )
}

# -----------------------------------------------------------------------------
# robustness_value()
# How strong must a hidden factor be to explain the effect away? Cinelli and
# Hazlett (2020), for the steering coefficient in a linear model of log cost.
# Returns the robustness value and, as benchmarks, how much of the remaining
# variation in steering and in cost the measured variables explain.
# -----------------------------------------------------------------------------
robustness_value <- function(claims, covars = c("claim_type", "vehicle_class", "severity_score", "region")) {
  f <- function(response, terms) lm(reformulate(terms, response), data = claims)
  claims$log_cost <- log(claims$repair_cost)
  full <- f("log_cost", c("steering_flag", covars))
  t    <- summary(full)$coefficients["steering_flag", "t value"]
  rv   <- function(t) { q <- abs(t) / sqrt(full$df.residual); (sqrt(q^4 + 4 * q^2) - q^2) / 2 }
  partial <- function(response, extra, drop) {
    a <- sum(resid(f(response, c(extra, covars)))^2)
    b <- sum(resid(f(response, c(extra, setdiff(covars, drop))))^2)
    (b - a) / b
  }
  list(
    estimate = coef(full)[["steering_flag"]],
    rv       = rv(t),
    rv_95    = rv(max(abs(t) - 1.96, 0)),
    benchmarks = map_dfr(covars, ~ tibble(
      variable = .x, r2_steering = partial("steering_flag", NULL, .x),
      r2_cost  = partial("log_cost", "steering_flag", .x)))
  )
}
