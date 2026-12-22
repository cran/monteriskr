## ----setup, include = FALSE---------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>", fig.width = 6, fig.height = 3.6)
library(monteriskr)

## ----data---------------------------------------------------------------------
head(example_events)
check_data(example_events, outcome = "attendance",
           covariates = c("day_type", "marketing"), capacity = 250)

## ----fit----------------------------------------------------------------------
# fit <- fit_demand(example_events, outcome = "attendance",
#                   covariates = c("day_type", "marketing"), capacity = 250,
#                   chains = 2, iter = 1000, seed = 1)
fit <- readRDS(system.file("extdata", "example_fit.rds", package = "monteriskr"))
round(summary(fit$brmsfit)$fixed[, 1:4], 3)

## ----diagnostics--------------------------------------------------------------
np <- brms::nuts_params(fit$brmsfit)
c(divergences = sum(np$Value[np$Parameter == "divergent__"]),   # want 0
  max_rhat    = round(max(brms::rhat(fit$brmsfit), na.rm = TRUE), 3))  # want < 1.01

## ----plan---------------------------------------------------------------------
plan <- data.frame(
  day_type  = factor(c("weekday", "weekend", "weekend"),
                     levels = c("weekday", "weekend")),
  marketing = c(0, 1, 2)
)
risk <- simulate_risk(fit, plan, n_sims = 4000, price = 40,
                      variable_cost = 5, fixed_cost = 3000, seed = 2)
risk

## ----hist---------------------------------------------------------------------
hist(risk$total_profit, breaks = 40, main = "Total profit across the 3 events",
     xlab = "Profit", col = "grey85", border = "white")
abline(v = mean(risk$total_profit), lwd = 2)

## ----summary------------------------------------------------------------------
risk_summary(risk, level = 0.95)

## ----compare------------------------------------------------------------------
weekend <- data.frame(day_type = factor("weekend", levels = c("weekday", "weekend")),
                      marketing = 1)
cheap  <- simulate_risk(fit, weekend, n_sims = 4000, price = 30,
                        variable_cost = 5, fixed_cost = 3000, seed = 3)
pricey <- simulate_risk(fit, weekend, n_sims = 4000, price = 50,
                        variable_cost = 5, fixed_cost = 3000, seed = 3)
compare_scenarios(price_30 = cheap, price_50 = pricey)

## ----validation---------------------------------------------------------------
val <- readRDS(system.file("extdata", "validation_results.rds", package = "monteriskr"))
s <- val$summary
s <- s[s$scenario == "heavy_censoring" & s$parameter != "Intercept",
       c("model", "parameter", "truth", "bias", "coverage90")]
s$bias <- round(s$bias, 3); s$coverage90 <- round(s$coverage90, 2)
knitr::kable(s, row.names = FALSE,
             caption = "About 25% of events sold out. Bias = mean(estimate - truth); coverage90 = share of 90% intervals containing the truth.")

