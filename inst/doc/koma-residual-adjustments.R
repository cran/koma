## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(collapse = TRUE, comment = "#>")

## -----------------------------------------------------------------------------
library(koma)

equations <- "consumption ~ gdp + consumption.L(1),
investment ~ investment.L(1),
exports ~ world_gdp + exports.L(1),
imports ~ domestic_demand + imports.L(1),
prices ~ exchange_rate + oil_price + prices.L(1),
interest_rate ~ prices + interest_rate_germany + prices.L(1),
gdp == 0.9*domestic_demand + 0.5*exports - 0.4*imports,
domestic_demand == 0.6*consumption + 0.4*investment"

exogenous_variables <- c("world_gdp", "interest_rate_germany", "exchange_rate", "oil_price")

sys_eq <- system_of_equations(equations, exogenous_variables)

dates <- list(
  estimation = list(start = c(1996, 1), end = c(2023, 4)),
  forecast = list(start = c(2024, 1), end = c(2024, 4))
)

series <- names(small_open_economy)
series <- series[!series %in% c("interest_rate", "interest_rate_germany")]
ts_data <- lapply(series, function(x) {
  as_ets(small_open_economy[[x]], series_type = "level", method = "diff_log")
})
names(ts_data) <- series
ts_data$interest_rate <- as_ets(small_open_economy$interest_rate,
  series_type = "rate", method = "none"
)
ts_data$interest_rate_germany <- as_ets(small_open_economy$interest_rate_germany,
  series_type = "rate", method = "none"
)

# endogenous data up to the quarter before the forecast
ts_data[sys_eq$endogenous_variables] <- lapply(
  sys_eq$endogenous_variables,
  function(x) stats::window(ts_data[[x]], end = c(2023, 4))
)

## ----results = "hide", message = FALSE----------------------------------------
set.seed(1)
estimates <- estimate(sys_eq, ts_data = ts_data, dates = dates)

## -----------------------------------------------------------------------------
res <- residuals(estimates)
utils::tail(res$imports, 4)

## ----results = "hide", message = FALSE----------------------------------------
adjustments <- list(
  exports = ts(c(0.5, 0.3), start = c(2024, 1), frequency = 4)
)
adjusted <- forecast(estimates, dates = dates, adjustments = adjustments)

## -----------------------------------------------------------------------------
compare <- function(forecasts, variable) {
  stats::ts(
    cbind(
      unadjusted = as.numeric(forecasts$unadjusted$mean[[variable]]),
      adjusted = as.numeric(forecasts$mean[[variable]])
    ),
    start = c(2024, 1), frequency = 4
  )
}
compare(adjusted, "exports")
compare(adjusted, "gdp")

## -----------------------------------------------------------------------------
adjusted$adjustments

## ----results = "hide", message = FALSE----------------------------------------
adjustments <- list(
  investment = list(value = 0.8, decay = 0.5, date = c(2024, 2))
)
adjusted <- forecast(estimates, dates = dates, adjustments = adjustments)

## -----------------------------------------------------------------------------
adjusted$adjustments$investment

## ----results = "hide", message = FALSE----------------------------------------
adjustments <- list(imports = list(init = "last", decay = 0.6))
adjusted <- forecast(estimates, dates = dates, adjustments = adjustments)

## -----------------------------------------------------------------------------
adjusted$adjustments$imports
compare(adjusted, "imports")

