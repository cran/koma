## ----include=FALSE------------------------------------------------------------
knitr::opts_chunk$set(fig.width = 8, fig.height = 4.5, dpi = 144, out.width = "100%")
options(scipen = 10)

## -----------------------------------------------------------------------------
equations <- "consumption ~ gdp + consumption.L(1),
investment ~ investment.L(1),
exports ~ world_gdp + exports.L(1),
imports ~ domestic_demand + imports.L(1),
prices ~ exchange_rate + oil_price + prices.L(1),
interest_rate ~ prices + interest_rate_germany + prices.L(1),
gdp == 0.9*domestic_demand + 0.5*exports - 0.4*imports,
domestic_demand == 0.6*consumption + 0.4*investment"

exogenous_variables <- c("world_gdp", "interest_rate_germany", "exchange_rate", "oil_price")

## ----collapse=TRUE------------------------------------------------------------
library(koma)

sys_eq <- system_of_equations(
  equations = equations,
  exogenous_variables = exogenous_variables
)

print(sys_eq)

## -----------------------------------------------------------------------------
dates <- list(
  estimation = list(start = c(1996, 1), end = c(2019, 4)),
  forecast = list(start = c(2023, 1), end = c(2023, 4))
)

## -----------------------------------------------------------------------------
?small_open_economy

## -----------------------------------------------------------------------------
series <- names(small_open_economy)
series <- series[!series %in% c("interest_rate", "interest_rate_germany")]

ts_data <- lapply(series, function(x) {
  as_ets(small_open_economy[[x]],
    series_type = "level", method = "diff_log"
  )
})
names(ts_data) <- series

ts_data$interest_rate <- as_ets(small_open_economy$interest_rate,
  series_type = "rate", method = "none"
)
ts_data$interest_rate_germany <- as_ets(small_open_economy$interest_rate_germany,
  series_type = "rate", method = "none"
)

## -----------------------------------------------------------------------------
ts_data[sys_eq$endogenous_variables] <-
  lapply(sys_eq$endogenous_variables, function(x) {
    stats::window(ts_data[[x]], end = c(2019, 4))
  })

## ----collapse=TRUE------------------------------------------------------------
set.seed(1)
estimates <- estimate(
  sys_eq,
  ts_data = ts_data,
  dates = dates
)
print(estimates)

## ----collapse=TRUE------------------------------------------------------------
summary(estimates)

## ----collapse=TRUE------------------------------------------------------------
summary(estimates, variables = "investment")

## -----------------------------------------------------------------------------
if (requireNamespace("ggplot2", quietly = TRUE)) {
  trace_plot(estimates, variables = c("consumption", "investment"))
}

## -----------------------------------------------------------------------------
if (requireNamespace("ggplot2", quietly = TRUE)) {
  running_mean_plot(estimates, variables = c("consumption", "investment"))
}

## -----------------------------------------------------------------------------
if (requireNamespace("ggplot2", quietly = TRUE)) {
  acf_plot(estimates, variables = c("consumption", "investment"))
}

## ----collapse=TRUE------------------------------------------------------------
forecasts <- forecast(
  estimates,
  dates = dates
)
print(forecasts)

## ----collapse=TRUE------------------------------------------------------------
rate(forecasts$mean$gdp)
level(forecasts$mean$gdp)

## ----eval=FALSE---------------------------------------------------------------
# fig <- plot(forecasts, variables = "prices")
# fig
# 
# restrictions <- list(prices = list(value = 0.5, horizon = 1))
# 
# forecasts <- forecast(estimates,
#   dates = dates,
#   restrictions = restrictions
# )
# plot(forecasts, fig = fig, variables = "prices")
# forecasts$mean$prices

## ----eval=FALSE---------------------------------------------------------------
# restrictions <- list(prices = ts(0.5, start = c(2023, 1), frequency = 4))
# restrictions <- list(prices = list(value = 0.5, date = c(2023, 1)))

## ----collapse=TRUE------------------------------------------------------------
equations_nominal <- "consumption ~ gdp + consumption.L(1),
investment ~ investment.L(1),
exports ~ world_gdp + exports.L(1),
imports ~ domestic_demand + imports.L(1),
prices ~ exchange_rate + oil_price + prices.L(1),
interest_rate ~ prices + interest_rate_germany + prices.L(1),
gdp == 0.9*domestic_demand + 0.5*exports - 0.4*imports,
(nominal_domestic_demand)*domestic_demand ==
  (nominal_consumption)*consumption + (nominal_investment)*investment"

sys_eq_nominal <- system_of_equations(equations_nominal, exogenous_variables)
sys_eq_nominal$identities$domestic_demand$weights

## -----------------------------------------------------------------------------
dates_nominal <- list(
  estimation = list(start = c(1996, 1), end = c(2024, 4)),
  forecast = list(start = c(2025, 1), end = c(2026, 2))
)

ts_data_nominal <- lapply(series, function(x) {
  as_ets(small_open_economy[[x]], series_type = "level", method = "diff_log")
})
names(ts_data_nominal) <- series
ts_data_nominal$interest_rate <- as_ets(small_open_economy$interest_rate,
  series_type = "rate", method = "none"
)
ts_data_nominal$interest_rate_germany <- as_ets(
  small_open_economy$interest_rate_germany,
  series_type = "rate", method = "none"
)

until_2024 <- c(
  sys_eq_nominal$endogenous_variables, sys_eq_nominal$weight_variables
)
ts_data_nominal[until_2024] <- lapply(ts_data_nominal[until_2024],
  stats::window,
  end = c(2024, 4)
)

estimates_nominal <- estimate(
  sys_eq_nominal,
  ts_data = ts_data_nominal,
  dates = dates_nominal,
  options = list(gibbs = list(ndraws = 500)) # fewer draws for speed
)

## ----collapse=TRUE------------------------------------------------------------
forecasts_last <- forecast(estimates_nominal,
  dates = dates_nominal,
  options = list(approximate = TRUE, weights = "last")
)
forecasts_chain <- forecast(estimates_nominal,
  dates = dates_nominal,
  options = list(approximate = TRUE, weights = "chain_linked")
)

## ----collapse=TRUE------------------------------------------------------------
forecasts_chain$weights$mean$domestic_demand

## -----------------------------------------------------------------------------
share <- stats::window(
  small_open_economy$nominal_investment /
    small_open_economy$nominal_domestic_demand,
  start = c(2019, 1), end = c(2024, 4)
)
chain_linked <- forecasts_chain$weights$mean$domestic_demand[, "investment"]
# "last": the share of the annual averages of 2024
mean_2024 <- function(x) mean(stats::window(x, start = c(2024, 1), end = c(2024, 4)))
last <- mean_2024(small_open_economy$nominal_investment) /
  mean_2024(small_open_economy$nominal_domestic_demand)

plot(share,
  xlim = c(2019, 2026.5), ylim = range(share, chain_linked, last),
  xlab = "", ylab = "weight of investment"
)
lines(chain_linked, col = "steelblue", lwd = 2, type = "o", pch = 16)
segments(2025, last, 2026.5, last, col = "firebrick", lwd = 2, lty = 2)
abline(v = 2025, col = "grey60", lty = 3)
legend("topleft",
  c("nominal share", "\"chain_linked\"", "\"last\""),
  col = c("black", "steelblue", "firebrick"), lty = c(1, 1, 2), lwd = c(1, 2, 2),
  bty = "n"
)

## ----collapse=TRUE------------------------------------------------------------
level_last <- level(forecasts_last$mean$domestic_demand)
level_chain <- level(forecasts_chain$mean$domestic_demand)
cbind(
  last = level_last,
  chain_linked = level_chain,
  difference_percent = round(100 * (level_chain / level_last - 1), 4)
)

