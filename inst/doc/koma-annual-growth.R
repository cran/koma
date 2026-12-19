## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(
    collapse = TRUE,
    comment = "#>"
)

## -----------------------------------------------------------------------------
library(koma)
set.seed(1)

## -----------------------------------------------------------------------------
equations <- "inflation ~ inflation.L(1),
n_wages ~ inflation_yoy + n_wages.L(1),
inflation_yoy == inflation + inflation.L(1:3)"

sys_eq <- system_of_equations(equations)
print(sys_eq)

## -----------------------------------------------------------------------------
deflator <- klein$n_consumption / klein$consumption * 100

ts_data <- list(
    inflation = as_ets(deflator, series_type = "level", method = "diff_log"),
    n_wages = as_ets(klein$n_wages, series_type = "level", method = "diff_log"),
    inflation_yoy = as_ets(100 * diff(log(deflator), lag = 4),
        series_type = "rate", method = "none"
    )
)

## -----------------------------------------------------------------------------
dates <- list(
    estimation = list(start = c(1972, 1), end = c(2019, 4)),
    forecast = list(start = c(2024, 1), end = c(2025, 4))
)

estimates <- estimate(ts_data, sys_eq, dates)
summary(estimates, variables = "n_wages")

## -----------------------------------------------------------------------------
estimates$ts_data[sys_eq$endogenous_variables] <-
    lapply(sys_eq$endogenous_variables, function(x) {
        stats::window(estimates$ts_data[[x]], end = c(2023, 4))
    })

forecasts <- forecast(estimates, dates)
print(forecasts)

## -----------------------------------------------------------------------------
inflation <- stats::ts(
    c(
        stats::window(rate(ts_data$inflation), end = c(2023, 4)),
        rate(forecasts$mean$inflation)
    ),
    end = c(2025, 4), frequency = 4
)
cbind(
    inflation_yoy = forecasts$mean$inflation_yoy,
    sum_of_quarters = stats::window(
        stats::filter(inflation, rep(1, 4), sides = 1),
        start = c(2024, 1)
    )
)

