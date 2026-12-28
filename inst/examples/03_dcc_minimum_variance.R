library(PortfolioTesteR)
library(rugarch)
library(rmgarch)
data("sample_prices_daily")
prices <- as.data.frame(sample_prices_daily)[1:210, c("Date", "SIM01", "SIM02", "SIM03")]

# Model specification remains explicit and uses rmgarch's own interface.
marginal_model <- ugarchspec(
  mean.model = list(armaOrder = c(0, 0), include.mean = FALSE),
  variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
  distribution.model = "norm"
)
covariance_model <- dccspec(
  uspec = multispec(replicate(3, marginal_model)),
  dccOrder = c(1, 1), distribution = "mvnorm"
)

covariance_forecasts <- forecast_covariance(
  prices, model = covariance_model, lookback_periods = 126,
  refit_every = "monthly", forecast_every = "weekly"
)
momentum <- calc_momentum(prices, lookback = 60)
selected_assets <- filter_top_n(momentum, n = 3)
portfolio_weights <- weight_by_minimum_variance(
  selected_assets, covariance = covariance_forecasts
)
portfolio <- run_backtest(
  prices, portfolio_weights,
  rebalance = "monthly", trade_delay = 1,
  commission_bps = 5, slippage_bps = 2,
  name = "DCC / minimum variance"
)
print(portfolio)
plot(portfolio, type = "performance")
