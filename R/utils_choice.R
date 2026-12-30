# =============================================================================
# utils_choice.R
# Which partner should get a claim? Partner effects with uncertainty, assignment
# with capacity limits, and evaluation on later claims.
# =============================================================================

library(tidyverse)
library(lme4)

# -----------------------------------------------------------------------------
# partner_model()
# Hierarchical model on the log scale. Partner types handle different claims, so
# partners are only compared within their type, and the type mean is part of the
# claim-type effect.
# -----------------------------------------------------------------------------
partner_model <- function(claims_steered, outcome = "repair_cost", log_scale = TRUE) {
  d <- claims_steered |>
    mutate(y = if (log_scale) log(.data[[outcome]]) else .data[[outcome]])
  lmer(y ~ claim_type * vehicle_class + severity_score + (1 | partner_id), data = d, REML = TRUE)
}

# -----------------------------------------------------------------------------
# partner_draws()
# Draws from the approximate posterior of the partner effects (empirical Bayes:
# conditional mean and variance from lme4, variance components taken as known).
# Returns a matrix: draws x partners
# -----------------------------------------------------------------------------
partner_draws <- function(model, n_draws = 4000, seed = 1) {
  set.seed(seed)
  re <- ranef(model, condVar = TRUE)$partner_id
  m  <- re[["(Intercept)"]]
  s  <- sqrt(attr(re, "postVar")[1, 1, ])
  out <- matrix(rnorm(n_draws * length(m), rep(m, each = n_draws), rep(s, each = n_draws)), n_draws)
  colnames(out) <- rownames(re)
  out
}

# -----------------------------------------------------------------------------
# partner_summary()
# Cost relative to the average partner of the same type, 95% interval, and the
# probability to be in the cheapest third of that type.
# -----------------------------------------------------------------------------
partner_summary <- function(draws, partners) {
  p <- partners |> filter(partner_id %in% colnames(draws))
  map_dfr(split(p$partner_id, droplevels(p$type)), function(ids) {
    d     <- draws[, ids, drop = FALSE]
    d     <- d - rowMeans(d)
    ranks <- t(apply(d, 1, rank))
    tibble(
      partner_id = ids,
      ratio      = exp(colMeans(d)),
      lo         = exp(apply(d, 2, quantile, 0.025)),
      hi         = exp(apply(d, 2, quantile, 0.975)),
      rank_lo    = apply(ranks, 2, quantile, 0.025),
      rank_hi    = apply(ranks, 2, quantile, 0.975),
      p_cheapest_third = colMeans(ranks <= length(ids) / 3),
      n_in_type  = length(ids)
    )
  }) |>
    left_join(partners |> select(partner_id, name, type, region), by = "partner_id")
}

# -----------------------------------------------------------------------------
# region_preference()
# Current assignment: a partner of the right type is chosen with weight `w` if it
# sits in the claim's region and weight 1 otherwise. `w` is estimated by maximum
# likelihood. Returns the matrix of assignment probabilities, claims x partners.
# -----------------------------------------------------------------------------
region_preference <- function(claims, partners, handles) {
  partner_region <- partners$region
  type_ok <- t(sapply(as.character(claims$claim_type), function(ct) as.character(partners$type) == handles[[ct]]))
  same    <- outer(claims$region, partner_region, "==")
  chosen  <- match(claims$partner_id, partners$partner_id)
  prob <- function(w) {
    m <- type_ok * ifelse(same, w, 1)
    m / rowSums(m)
  }
  loglik <- function(logw) sum(log(prob(exp(logw))[cbind(seq_along(chosen), chosen)]))
  w <- exp(optimize(loglik, c(-2, 5), maximum = TRUE)$maximum)
  list(weight = w, prob = prob(w))
}

# -----------------------------------------------------------------------------
# assign_partners()
# Linear programme. Splits the claims of each cell (claim type x region) over the
# partners of the right type so that expected cost is minimal, subject to:
#   - each partner gets at most `capacity` times its current number of claims
#   - for each claim type, the share of claims handled in their own region,
#     the mean log duration and the mean satisfaction do not get worse
# `cost`, `speed` and `csat` are named partner effects from earlier claims.
# Returns the share of each cell that goes to each partner (matrix).
# -----------------------------------------------------------------------------
assign_partners <- function(cells, partners, current, handles, cost, speed, csat, capacity = 1.25) {
  x <- expand_grid(cell = seq_len(nrow(cells)), partner = seq_len(nrow(partners))) |>
    mutate(
      claim_type = as.character(cells$claim_type[cell]),
      ok   = as.character(partners$type[partner]) == handles[claim_type],
      same = as.numeric(cells$region[cell] == partners$region[partner]),
      id   = partners$partner_id[partner]
    ) |>
    filter(ok, id %in% names(cost)) |>
    mutate(obj = cells$base_cost[cell] * exp(cost[id]))
  nv  <- nrow(x)
  add <- function(rows, dir, rhs) list(m = rows, dir = rep(dir, length(rhs)), rhs = rhs)

  supply <- add(t(sapply(seq_len(nrow(cells)), function(i) as.numeric(x$cell == i))), "=", cells$n)
  ids    <- unique(x$id)
  volume <- current |> count(partner_id) |> deframe()
  limit  <- add(t(sapply(ids, function(i) as.numeric(x$id == i))), "<=", capacity * coalesce(volume[ids], 0))

  now <- current |>
    mutate(same = as.numeric(region == partners$region[match(partner_id, partners$partner_id)]),
           sp = speed[partner_id], cs = csat[partner_id]) |>
    summarise(across(c(same, sp, cs), sum), .by = claim_type)
  types <- as.character(now$claim_type)
  per_type <- function(v) t(sapply(types, function(ct) (x$claim_type == ct) * v))
  near <- add(per_type(x$same), ">=", now$same - 1e-6)
  fast <- add(per_type(speed[x$id]), "<=", now$sp + 1e-6)
  sat  <- add(per_type(csat[x$id]), ">=", now$cs - 1e-6)

  parts <- list(supply, limit, near, fast, sat)
  sol <- lpSolve::lp("min", x$obj, do.call(rbind, map(parts, "m")), unlist(map(parts, "dir")), unlist(map(parts, "rhs")))
  if (sol$status != 0) stop("No feasible assignment. Raise the capacity.")

  share <- matrix(0, nrow(cells), nrow(partners), dimnames = list(NULL, partners$partner_id))
  share[cbind(x$cell, x$partner)] <- sol$solution
  share / cells$n
}

# -----------------------------------------------------------------------------
# policy_value()
# Doubly robust estimate of the mean cost if later claims followed `share`.
# mu_base: predicted cost of each claim at an average partner (model from
# earlier claims), effect: partner effects from earlier claims, prob: current
# assignment probabilities. Returns the saving against today's assignment.
# -----------------------------------------------------------------------------
policy_value <- function(claims, partners, share, cell, prob, mu_base, effect) {
  factor <- exp(coalesce(effect[partners$partner_id], 0))
  new    <- share[cell, , drop = FALSE]
  chosen <- cbind(seq_len(nrow(claims)), match(claims$partner_id, partners$partner_id))
  mu_obs <- mu_base * factor[chosen[, 2]]
  value  <- mu_base * as.vector(new %*% factor) +
    new[chosen] / prob[chosen] * (claims$repair_cost - mu_obs)
  gain <- claims$repair_cost - value
  c(saving = mean(gain), se = sd(gain) / sqrt(length(gain)), max_weight = max(new[chosen] / prob[chosen]))
}
