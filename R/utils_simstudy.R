# =============================================================================
# utils_simstudy.R
# Many simulated portfolios instead of one: bias and coverage of the estimators
# =============================================================================

library(tidyverse)

# -----------------------------------------------------------------------------
# simulate_portfolio()
# A fast version of 00_simulate_data.R with a new network in every run.
#   n_partners  partners in the network
#   hidden      effect of an unrecorded factor: cost changes by this share per
#               standard deviation, and the factor makes steering less likely
#   overlap     1 = as in the main data, larger values separate steered and
#               unsteered claims more
# -----------------------------------------------------------------------------
simulate_portfolio <- function(n = 5000, n_partners = 45, hidden = 0, overlap = 1) {
  factor_true <- c(glass = 0.80, body = 0.90, engine = 0.92, total_loss = 1.00)
  base   <- c(glass = 500, body = 3400, engine = 4500, total_loss = 20000)
  p_base <- c(glass = 0.75, body = 0.60, engine = 0.50, total_loss = 0.30)
  regions <- c("Z", "B", "S", "L", "G", "F", "V", "T")

  d <- tibble(
    claim_type     = factor(sample(names(base), n, TRUE, c(.3, .4, .2, .1)), levels = names(base)),
    vehicle_class  = factor(sample(c("economy", "mid", "premium"), n, TRUE, c(.4, .45, .15))),
    region         = sample(regions, n, TRUE, c(.25, .15, .12, .1, .1, .1, .1, .08)),
    severity_score = rbeta(n, 2, 5),
    vehicle_age    = pmax(0, rnorm(n, 5, 3.5)),
    u              = rnorm(n)
  )
  ct  <- as.character(d$claim_type)
  eta <- qlogis(p_base[ct]) + overlap * 0.5 * as.numeric(scale(d$severity_score)) +
    ifelse(d$region %in% c("Z", "B", "S"), 0.3, -0.1) - 0.5 * (hidden > 0) * d$u
  eta <- mean(eta) + overlap * (eta - mean(eta))
  d$steering_flag <- rbinom(n, 1L, plogis(eta))

  # partners per claim type, body and engine share the garages
  pool  <- c(glass = "g", body = "w", engine = "w", total_loss = "e")
  size  <- pmax(round(n_partners * c(g = 10, w = 25, e = 10) / 45), 2)
  level <- map(size, ~ pmax(0.55, pmin(1.45, rnorm(.x, 1, 0.18))))
  k     <- ceiling(runif(n) * size[pool[ct]])
  own   <- map2_dbl(pool[ct], k, ~ level[[.x]][.y])
  d$partner_id <- ifelse(d$steering_flag == 1, paste0(pool[ct], k), NA)

  cost0 <- base[ct] * c(economy = .75, mid = 1, premium = 1.55)[as.character(d$vehicle_class)] *
    (1 + 0.6 * d$severity_score) * (1 + hidden)^d$u * exp(rnorm(n, 0, 0.12))
  ratio <- factor_true[ct] * own
  d$repair_cost <- cost0 * ifelse(d$steering_flag == 1, ratio, 1)

  # expected effect if every claim were steered: with this network, and with
  # partners of average cost, i.e. for a network that is not known yet
  network <- map_dbl(level, mean)[pool[ct]]
  list(data = d,
       truth_network = 100 * (sum(cost0 * factor_true[ct] * network) / sum(cost0) - 1),
       truth_any     = 100 * (sum(cost0 * factor_true[ct]) / sum(cost0) - 1))
}

# -----------------------------------------------------------------------------
# one_run(): raw comparison and AIPW with both intervals on one portfolio
# -----------------------------------------------------------------------------
one_run <- function(...) {
  s <- simulate_portfolio(...)
  d <- s$data
  raw <- 100 * (mean(d$repair_cost[d$steering_flag == 1]) / mean(d$repair_cost[d$steering_flag == 0]) - 1)
  a <- aipw_ate(fit_propensity(d)$data)
  tibble(raw = raw, aipw = a$ate_pct, lo = a$ate_pct_lo, hi = a$ate_pct_hi, net_lo = a$net_pct_lo,
         net_hi = a$net_pct_hi, truth_network = s$truth_network, truth_any = s$truth_any)
}
