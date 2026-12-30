# Checks of the helper functions on simulated portfolios.
# Run from the project root: Rscript -e 'testthat::test_file("tests/test_helpers.R", chdir = FALSE)'

library(testthat)
root <- if (file.exists("R/utils_models.R")) "." else ".."
for (f in c("utils_models.R", "utils_choice.R", "utils_simstudy.R")) source(file.path(root, "R", f))

test_that("cluster standard error matches the claim-level error if every partner has one claim", {
  set.seed(1)
  inf <- rnorm(400)
  inf <- inf - mean(inf)
  one_each <- cluster_se(inf, paste0("P", seq_along(inf)))
  expect_equal(one_each$se, sd(inf) / sqrt(length(inf)), tolerance = 1e-8)
})

test_that("claims of one partner that move together widen the interval", {
  set.seed(2)
  partner <- rep(paste0("P", 1:20), each = 50)
  inf <- rnorm(20)[as.integer(factor(partner))] + rnorm(1000, sd = 0.2)
  inf <- inf - mean(inf)
  expect_gt(cluster_se(inf, partner)$se, 3 * sd(inf) / sqrt(1000))
})

test_that("partner effects are recovered and ranked", {
  set.seed(3)
  truth <- setNames(seq(-0.3, 0.3, length.out = 12), sprintf("P%02d", 1:12))
  d <- tibble(
    partner_id = rep(names(truth), each = 60),
    claim_type = sample(c("glass", "body"), 720, TRUE),
    vehicle_class = sample(c("economy", "premium"), 720, TRUE),
    severity_score = runif(720)
  ) |> mutate(repair_cost = exp(6 + (claim_type == "body") + severity_score + truth[partner_id] + rnorm(720, sd = 0.1)))
  partners <- tibble(partner_id = names(truth), name = names(truth), type = factor("Garage"), region = "Bern")
  s <- partner_summary(partner_draws(partner_model(d)), partners) |> arrange(partner_id)
  expect_equal(unname(log(s$ratio)), unname(truth), tolerance = 0.1)
  expect_gt(s$p_cheapest_third[1], 0.95)
  expect_lt(s$p_cheapest_third[12], 0.05)
})

test_that("robustness value reproduces the closed form of Cinelli and Hazlett", {
  set.seed(4)
  d <- tibble(claim_type = sample(letters[1:2], 500, TRUE), vehicle_class = sample(letters[1:2], 500, TRUE),
              severity_score = runif(500), region = sample(letters[1:3], 500, TRUE),
              steering_flag = rbinom(500, 1, 0.5)) |>
    mutate(repair_cost = exp(5 - 0.1 * steering_flag + severity_score + rnorm(500, sd = 0.3)))
  r <- robustness_value(d)
  # a factor that explains exactly RV of both residuals removes the estimate
  fit <- lm(log(repair_cost) ~ steering_flag + claim_type + vehicle_class + severity_score + region, d)
  se <- summary(fit)$coefficients["steering_flag", "Std. Error"]
  bias <- se * sqrt(fit$df.residual) * sqrt(r$rv * r$rv / (1 - r$rv))
  expect_equal(bias, abs(r$estimate), tolerance = 1e-6)
})
