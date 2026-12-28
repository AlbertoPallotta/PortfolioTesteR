library(PortfolioTesteR)
library(rmgarch)
data("sample_prices_daily")
prices <- as.data.frame(sample_prices_daily)[1:210, c("Date", "SIM01", "SIM02", "SIM03")]

covariance_model <- gogarchspec(
  mean.model = list(model = "constant"),
  variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
  distribution.model = "mvnorm", ica = "fastica"
)
set.seed(20261211)
covariance_forecasts <- forecast_covariance(
  prices, model = covariance_model, lookback_periods = 126,
  refit_every = "monthly", forecast_every = "weekly",
  fit_control = list(stabilization = TRUE)
)
momentum <- calc_momentum(prices, lookback = 60)
selected_assets <- filter_top_n(momentum, n = 3)
portfolio_weights <- weight_by_maximum_diversification(
  selected_assets, covariance = covariance_forecasts, max_per_symbol = 0.6
)
portfolio <- run_backtest(
  prices, portfolio_weights,
  rebalance = "monthly", trade_delay = 1,
  commission_bps = 5, slippage_bps = 2,
  name = "GO-GARCH / maximum diversification"
)
print(portfolio)
plot(portfolio, type = "performance")
